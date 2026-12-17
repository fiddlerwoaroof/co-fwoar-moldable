(ns co.fwoar.moldable.shared-room-test
  "One place grants claims, and whoever may edit the list is never told of them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [co.fwoar.moldable.shared-list :as sl]
            [co.fwoar.moldable.shared-room :as room]))

(def ^:private home
  (-> sl/empty-list (sl/add "home" "a" {"title" "Kettle"}) (sl/add "home" "b" {"title" "Lamp"})))

(def ^:private held (first (room/ask room/empty-room "edit" {"op" "sync" "list" home})))

(defn- claim [r item who] (room/ask r "claim" {"op" "claim" "item" item "by" (str who "'s name") "holder" who}))

(deftest a-claim-is-one-persons
  (let [[r one]  (claim held "a" "ann-secret")
        [r2 two] (claim r "a" "bob-secret")]
    (is (= 200 (get one "status")))
    (is (= 409 (get two "status")))
    (is (= r r2))
    (is (= {"by" "ann-secret's name" "mine" true} (get-in one ["claims" "a"])))
    (is (= {"mine" false} (get-in two ["claims" "a"])) "not whose it is")
    (is (= 200 (get (second (claim r "a" "ann-secret")) "status")) "asked again, it is still theirs")
    (is (= 409 (get (second (room/ask r "claim" {"op" "release" "item" "a" "holder" "bob-secret"})) "status")))
    (let [[r _] (room/ask r "claim" {"op" "release" "item" "a" "holder" "ann-secret"})]
      (is (= 200 (get (second (claim r "a" "bob-secret")) "status")) "given back, another's"))))

(deftest nobody-is-told-anothers-secret
  (let [[r answer] (claim held "a" "ann-secret")]
    (is (not (str/includes? (pr-str (second (room/ask r "claim" {"op" "sync" "holder" "bob-secret"}))) "ann")))
    (is (= {"mine" false} (get-in (second (room/ask r "claim" {"op" "sync"})) ["claims" "a"])) "nor one who does not say who they are")
    (is (= true (get-in answer ["claims" "a" "mine"])))))

(deftest the-owner-is-not-told
  (let [[r _]   (claim held "a" "ann-secret")
        ask     (fn [r l] (room/ask r "edit" {"op" "sync" "list" l}))
        gone    (sl/remove-item home "home" "a")]
    (is (= (second (ask held home)) (second (ask r home))))
    (is (= (second (ask held gone)) (second (ask r gone))) "nor when what they remove was claimed")
    (is (= (second (room/ask r "edit" {"op" "nonsense"}))
           (second (room/ask r "edit" {"op" "claim" "item" "a" "holder" "x"})))
        "nor that there is such a thing as claiming")))

(deftest who-may-claim-does-not-edit
  (let [[r answer] (room/ask held "claim" {"op" "sync" "list" (sl/add home "x" "c" {"title" "Rug"})})]
    (is (= held r))
    (is (= 200 (get answer "status")))))

(deftest what-was-removed-is-not-claimed
  (let [[r _] (room/ask held "edit" {"op" "sync" "list" (sl/remove-item home "home" "a")})]
    (is (= 404 (get (second (claim r "a" "ann")) "status")))
    (is (= 404 (get (second (claim r "never" "ann")) "status")))))

(deftest what-is-not-a-list-changes-nothing
  (doseq [l [[] "x" {"clock" -1 "items" {}} {"clock" 1 "items" {"a" {"fields" {"title" ["t" [1e12 "x"]]}}}}
             {"clock" 99999999999 "items" {}}
             {"clock" 1 "items" {"a" {"fields" {"title" [{"nested" 1} [1 "x"]]}}}}
             {"clock" 1 "items" {"a" {"fields" {"title" ["t" [99999999999 "x"]]}}}}]]
    (let [[r answer] (room/ask held "edit" {"op" "sync" "list" l})]
      (is (= [400 held] [(get answer "status") r]) (pr-str l))))
  (is (= 404 (get (second (room/ask held nil {"op" "sync"})) "status"))))

(deftest nobody-is-told-of-another-editor
  (let [[r _]  (room/ask held "edit" {"op" "sync" "list" (sl/change home "ann-phone" "a" {"title" "Red kettle"})})
        told   (fn [role] (second (room/ask r role {"op" "sync"})))]
    (doseq [role ["edit" "claim"] who ["home" "ann-phone"]]
      (is (not (str/includes? (pr-str (told role)) who))))))

(defn- sync! [[r copies] who]
  (let [[r answer] (room/ask r "edit" {"op" "sync" "list" (copies who)})]
    [r (update copies who sl/merge-lists (get answer "list"))]))

(deftest editors-converge-through-the-room
  (doseq [seed (range 300)]
    (let [rnd  (java.util.Random. seed)
          pick (fn [xs] (nth (vec xs) (.nextInt rnd (count xs))))
          who  ["zoe" "room-like" "amy"]
          act  (fn [[r copies :as world] n]
                 (let [w (pick who), l (copies w), ids (sort (keys (get l "items"))), id (when (seq ids) (pick ids))]
                   (case (.nextInt rnd 4)
                     0 [r (assoc copies w (sl/add l w (str w n) {"title" (str n)}))]
                     1 [r (if id (update copies w sl/remove-item w id) copies)]
                     2 [r (if id (update copies w sl/change w id {"title" (str "c" n)}) copies)]
                     3 (sync! world w))))
          world (reduce act [room/empty-room (zipmap who (repeat sl/empty-list))] (range 40))
          [r copies] (reduce sync! (reduce sync! world who) who)
          [again _]  (reduce sync! [r copies] who)]
      (is (apply = (get-in r ["list" "items"]) (map #(get % "items") (vals copies))) (str "seed " seed))
      (is (= r again) "asked again with nothing new, nothing changes"))))

(deftest a-change-made-knowing-another-is-the-one-kept
  (let [[r copies] (reduce sync! [room/empty-room {"a" home "z" sl/empty-list}] ["a" "z"])
        copies     (update copies "z" sl/change "z" "a" {"title" "Blue kettle"})
        [r _]      (sync! [r copies] "z")]
    (is (= ["Blue kettle" "Lamp"] (map #(get % "title") (sl/items (get r "list")))))))

(deftest what-was-done-is-told-with-what-was-there
  (let [step (fn [r role request] (let [[after _] (room/ask r role request)] [after (room/changes r after)]))
        [r one]   (step room/empty-room "edit" {"op" "sync" "list" (sl/add sl/empty-list "p" "x" {"title" "Kettle"})})
        [r two]   (step r "edit" {"op" "sync" "list" (sl/change (get r "list") "p" "x" {"title" "Red kettle"})})
        [r three] (step r "claim" {"op" "claim" "item" "x" "by" "Ann" "holder" "ann-secret"})
        [r none]  (step r "claim" {"op" "claim" "item" "x" "by" "Bob" "holder" "bob-secret"})
        [r four]  (step r "claim" {"op" "release" "item" "x" "holder" "ann-secret"})
        [_ five]  (step r "edit" {"op" "sync" "list" (sl/remove-item (get r "list") "p" "x")})]
    (is (= ["set" "x" "Kettle"] [(get-in one [0 "did"]) (get-in one [0 "item"]) (get-in one [0 "to" "title"])]))
    (is (= [{"did" "set" "item" "x" "was" {"title" "Kettle"} "to" {"title" "Red kettle"}}] two))
    (is (= [{"did" "claim" "item" "x" "to" "Ann"}] three) "and not the secret it is held by")
    (is (= [] none) "what was refused changed nothing")
    (is (= [{"did" "release" "item" "x" "was" "Ann"}] four))
    (is (= ["remove" "Red kettle"] [(get-in five [0 "did"]) (get-in five [0 "was" "title"])]))
    (is (= [false true] (map (comp boolean room/of-a-claim? first) [two three])))))
