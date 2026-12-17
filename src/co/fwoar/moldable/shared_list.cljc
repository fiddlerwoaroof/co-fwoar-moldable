(ns co.fwoar.moldable.shared-list
  "A list kept in several places at once — a browser, a server that is always there,
  the store at home — each of which may add to it, change it and remove from it while
  it cannot reach the others. Any two copies that have seen the same changes are the
  same list, in whatever order, however often and by whatever way the changes came.

  A list is data, as JSON holds it:

    {\"clock\" 7
     \"items\" {\"<id>\" {\"fields\"  {\"title\" [\"A kettle\" [3 \"home\"]]}
                        \"removed\" [7 \"phone\"]}}}

  - **A stamp** `[n replica]` says when a change was made: `n` is later than any the
    replica had seen, and the replica's name settles two made at once. It is a count,
    never a clock on a wall.
  - **A field** holds the value with the latest stamp.
  - **An item's id is made when it is added and never used again** (the caller gives one
    no other replica can make). So an item removed stays removed, whatever was changed
    in it meanwhile, and one added again is another item: an add is never undone by a
    removal elsewhere that had not seen it.
  - A removed item keeps its stamp and loses its fields.

  What must be exclusive — who has claimed an item — is not here: copies that are apart
  cannot agree on it. One place grants it, and is asked.")

(def empty-list {"clock" 0 "items" {}})

(defn- later?
  "Is stamp `a` later than `b` (nil: before every stamp)?"
  [[an ar :as a] [bn br :as b]]
  (cond (nil? a) false
        (nil? b) true
        (not= an bn) (> an bn)
        :else (pos? (compare ar br))))

(defn- latest [a b] (if (later? b a) b a))

(defn- tick [l replica]
  (let [n (inc (get l "clock" 0))]
    [(assoc l "clock" n) [n replica]]))

;; ------------------------------------------------------------------ changes

(defn change
  "The list with `fields` ({name value}) of item `id` set by `replica`; an item it does
  not have is added. An item that was removed stays so."
  [l replica id fields]
  (if (or (empty? fields) (get-in l ["items" id "removed"]))
    l
    (let [[l stamp] (tick l replica)]
      (update-in l ["items" id "fields"] merge
                 (into {} (for [[k v] fields] [k [v stamp]]))))))

(defn add
  "The list with a new item, by `replica`, under an `id` nothing else has had."
  [l replica id fields]
  (when (get-in l ["items" id])
    (throw (ex-info (str "there is already an item " id) {:id id})))
  (change l replica id (assoc fields "added" (inc (get l "clock" 0)))))

(defn remove-item
  "The list without item `id`; one it does not have, or no longer has, changes nothing."
  [l replica id]
  (if (or (nil? (get-in l ["items" id])) (get-in l ["items" id "removed"]))
    l
    (let [[l stamp] (tick l replica)]
      (assoc-in l ["items" id] {"removed" stamp}))))

;; ------------------------------------------------------------------- merging

(defn- merge-items [a b]
  (if-let [removed (latest (get a "removed") (get b "removed"))]
    {"removed" removed}
    {"fields" (merge-with (fn [x y] (if (later? (second y) (second x)) y x))
                          (get a "fields") (get b "fields"))}))

(defn merge-lists
  "Two copies as one. Their order does not matter, nor does merging one twice."
  [a b]
  {"clock" (max (get a "clock" 0) (get b "clock" 0))
   "items" (merge-with merge-items (get a "items" {}) (get b "items" {}))})

(defn since
  "What copy `a` has that `b` has not, as a list to merge into `b` -> nil for nothing:
  the items that would be different there, whole."
  [a b]
  (let [merged (get (merge-lists b a) "items")
        news   (into {} (remove (fn [[id item]] (= item (get-in b ["items" id]))) merged))]
    (when (seq news) {"clock" (get a "clock" 0) "items" news})))

(defn accept
  "The list `held` by `replica` with what `copy` brings that is later, each thing taken
  stamped as `replica`'s own, later than all in either. So who is told of `held` is told
  of one replica and no other, and a copy that sent something takes it back as said here."
  [held replica copy]
  (let [both  (merge-lists held copy)
        stamp [(inc (get both "clock")) replica]
        taken (fn [[id item]]
                (let [had (get-in held ["items" id])]
                  (cond
                    (= item had) [id item]
                    (get item "removed") [id {"removed" stamp}]
                    :else [id {"fields" (into {} (for [[k [v _ :as field]] (get item "fields")]
                                                   [k (if (= field (get-in had ["fields" k])) field [v stamp])]))}])))
        items (into {} (map taken) (get both "items"))]
    (if (= items (get held "items"))
      held
      {"clock" (first stamp) "items" items})))

;; ------------------------------------------------------------------- reading

(defn items
  "The items there are -> [{\"id\" … field value …} …], in the order they were
  added (the field `added`, set by `add`: the list's count then), then by id."
  [l]
  (->> (get l "items")
       (remove (fn [[_ item]] (get item "removed")))
       (sort-by (fn [[id item]]
                  [(get-in item ["fields" "added"] [0 nil]) id])
                (fn [[[x _] i] [[y _] j]] (compare [x i] [y j])))
       (mapv (fn [[id item]]
               (assoc (into {} (map (fn [[k [v _]]] [k v])) (get item "fields")) "id" id)))))
