(ns co.fwoar.moldable.shared-room
  "The one place that is always there for a list kept in several
  (co.fwoar.moldable.shared-list): it holds a copy, brings the others level, and grants
  what must be exclusive — who has claimed an item.

  A pure function of what it holds and what is asked, so whatever runs it (a Durable
  Object, a server) need only ask one thing at a time, and keep what it answers with.

  What it holds, as JSON holds it:

    {\"list\" <a shared list>
     \"claims\" {\"<item>\" {\"holder\" a secret the claimer's browser made}}}

  What is asked is {\"op\" …}, by a `role` the asker's link has:

    role     sync                        claim, release
    edit     merges its copy, and is     no such request
             given what it lacks
    claim    is given the list           grants, gives back its own

  **Nobody is told of another peer**: not who they are, nor that there is one. What an
  editor sends is kept as the room's own (`shared/accept`), so every copy hears of the
  room alone; of a claim, who may claim is told that there is one and whether it is
  theirs, never whose.

  **A claim says nothing of who a person is**: no name is asked for, and one sent is not
  kept. That it is theirs, a browser shows by a secret it made at random.

  **Who may edit is never told of claims**: that they are there is what the list's owner
  is not to know, so nothing answered to that role says so — not that an item removed
  had one."
  (:require [co.fwoar.moldable.shared-list :as shared]))

(def ^:private me "The room's name in the stamps it makes: every room's the same." "room")

(def empty-room {"list" shared/empty-list "claims" {}})

;; -------------------------------------------------------- what may come in

(def most-items "Items a list may hold, the removed included." 2000)
(def ^:private longest 4000)
(def ^:private most-fields 20)
(def ^:private furthest-ahead
  "How far past the room's count a copy's may be: one sent to run it out is refused."
  1000000)

(defn- name? [x] (and (string? x) (<= 1 (count x) 100)))

(defn- stamp? [x most]
  (and (vector? x) (= 2 (count x)) (integer? (first x)) (<= 0 (first x) most) (name? (second x))))

(defn- value? [x] (or (nil? x) (boolean? x) (number? x) (and (string? x) (<= (count x) longest))))

(defn- item? [x most]
  (and (map? x)
       (if (contains? x "removed")
         (and (= #{"removed"} (set (keys x))) (stamp? (get x "removed") most))
         (let [fields (get x "fields")]
           (and (= #{"fields"} (set (keys x))) (map? fields) (<= 1 (count fields) most-fields)
                (every? (fn [[k v]] (and (name? k) (vector? v) (= 2 (count v)) (value? (first v)) (stamp? (second v) most)))
                        fields))))))

(defn- a-list? [x held]
  (let [most (+ furthest-ahead (get held "clock" 0))]
    (and (map? x) (integer? (get x "clock")) (<= 0 (get x "clock") most)
         (map? (get x "items")) (<= (count (get x "items")) most-items)
         (every? (fn [[id item]] (and (name? id) (item? item most))) (get x "items")))))

;; ----------------------------------------------------------------- answers

(defn- claims-seen
  "The claims as one who may claim sees them: that an item has one, and whether it
  is theirs."
  [room holder]
  (into {} (for [[id claim] (get room "claims")]
             [id {"mine" (boolean (and holder (= holder (get claim "holder"))))}])))

(defn- told [room role copy holder]
  (cond-> {"status" 200 "role" role
           "list" (or (shared/since (get room "list") copy) {"clock" (get-in room ["list" "clock"]) "items" {}})}
    (= role "claim") (assoc "claims" (claims-seen room holder))))

(defn- refused [status why] {"status" status "error" why})

(defn- there? [room id]
  (let [item (get-in room ["list" "items" id])] (and item (not (get item "removed")))))

(defn ask
  "What `room` answers `request`, asked by a `role` -> [the room after it, the answer].
  `holder` is the asker's own name for themselves: a secret their browser made, by
  which a claim is theirs and nobody else's."
  [room role {:strs [op list item holder]}]
  (let [held (get room "list")
        copy (if (nil? list) shared/empty-list list)]
    (cond
      (not (#{"edit" "claim"} role)) [room (refused 404 "not found")]
      (not (a-list? copy held)) [room (refused 400 "not a list")]

      (= op "sync")
      (if (= role "edit")
        (let [merged (shared/accept held me copy)]
          (if (> (count (get merged "items")) most-items)
            [room (refused 413 "the list is full")]
            (let [room (assoc room "list" merged)] [room (told room role copy nil)])))
        [room (told room role copy holder)])

      ;; (who may edit is answered as of a request there never was: that there are
      ;; links that claim is not theirs to know)
      (not (and (= role "claim") (#{"claim" "release"} op))) [room (refused 400 "no such request")]
      (not (and (name? holder) (name? item))) [room (refused 400 "whose claim, and of what?")]

      (= op "claim")
      (let [claim (get-in room ["claims" item])]
        (cond
          (not (there? room item)) [room (assoc (told room role copy holder) "status" 404 "error" "it is no longer on the list")]
          (and claim (not= holder (get claim "holder")))
          [room (assoc (told room role copy holder) "status" 409 "error" "someone has claimed it")]
          :else (let [room (assoc-in room ["claims" item] {"holder" holder})]
                  [room (told room role copy holder)])))

      :else
      (if (= holder (get-in room ["claims" item "holder"]))
        (let [room (update room "claims" dissoc item)] [room (told room role copy holder)])
        [room (assoc (told room role copy holder) "status" 409 "error" "that claim is not yours")]))))

;; ------------------------------------------------------------------ the record

(defn- values-of [item] (update-vals (get item "fields") first))

(defn changes
  "What was done to a room, from what it held `before` and `after`: a vector of
  {\"did\" \"set\"|\"remove\"|\"claim\"|\"release\", \"item\" id, \"was\" …, \"to\" …}, in the items'
  order. What was there is said with what is, so that the record tells what was lost.
  Of a claim it says only that it was made or given back, and of which item. Empty only where nothing the room holds of an item or a
  claim differs."
  [before after]
  (let [differ (fn [path]
                 (let [was (get-in before path) now (get-in after path)]
                   (for [id (sort (distinct (concat (keys was) (keys now))))
                         :when (not= (get was id) (get now id))]
                     [id (get was id) (get now id)])))]
    (into (vec (for [[id was now] (differ ["list" "items"])]
                 (if (get now "removed")
                   {"did" "remove" "item" id "was" (values-of was)}
                   (let [set (into {} (remove (fn [[k v]] (= v (get-in was ["fields" k])))) (get now "fields"))]
                     {"did" "set" "item" id
                      "was" (select-keys (values-of was) (keys set))
                      "to"  (update-vals set first)}))))
          (for [[id was now] (differ ["claims"])]
            {"did" (cond (nil? now) "release" (nil? was) "claim" :else "reclaim") "item" id}))))

(defn of-a-claim?
  "Is this change one the list's owner is not to be told of unasked?"
  [change]
  (contains? #{"claim" "release" "reclaim"} (get change "did")))
