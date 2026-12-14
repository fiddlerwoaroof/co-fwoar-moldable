(ns co.fwoar.moldable.kept
  "What a view drawn apart from its UI is kept under, and the keeping.

  An inspector comes with only the view it shows worked out; another is drawn when
  its tab is chosen, from its data (POST <api>/ui-view; co.fwoar.moldable.cut). The
  UI is drawn again often — a slot set, a command run — and most drawings leave
  what such a view read as it was. So the view's drawing is kept, under what it was
  drawn of: the UI (its name, a designer's working copy), the state, the object, the
  view, a plain value's type, and **the basis** — what the store's drawing of the UI
  says it was made over (co.fwoar.moldable.store: the graph's snapshot, the document,
  the library, the reader's authority). A drawing of the UI with the same basis
  finds it here and asks nothing; another graph, another object or another state is
  another key, and is asked for.

  Nothing is kept without a basis: where a drawing said none (a designer's working
  copy draws itself) the caller gives what changes with each drawing instead, so
  that nothing kept outlives the drawing it belongs to.

  Portable (the browser's client keeps; the JVM tests the keying).")

(def limit "How many views' drawings are kept at most: the oldest goes first." 32)

(def none "Nothing kept." {:order [] :by {}})

(defn- sorted
  "`x` with every map in it sorted by key, so that it prints the same whatever order
  its maps were built in."
  [x]
  (cond
    (map? x)        (into (sorted-map-by #(compare (str %1) (str %2)))
                          (for [[k v] x] [k (sorted v)]))
    (sequential? x) (mapv sorted x)
    :else           x))

(defn view-key
  "What a view's drawing is kept under -> text, or nil where there is no basis.
  `asked`: {:basis :name :source :state :object :view :type}. A state's slot left
  empty (nil) is the slot not set."
  [{:keys [basis name source state object view type]}]
  (when (some? basis)
    (pr-str [(str basis) (str name) (str (or source "")) (str object) (str view) (str (or type ""))
             (sorted (into {} (remove (comp nil? val)) state))])))

(defn recall
  "What is kept under `k` in `kept`, or nil."
  [kept k]
  (get (:by kept) k))

(defn remember
  "`kept` with `v` kept under `k` — the newest — and the oldest let go of beyond
  `limit`."
  [kept k v]
  (let [order (conj (filterv #(not= k %) (:order kept)) k)
        gone  (take (max 0 (- (count order) limit)) order)]
    {:order (vec (drop (count gone) order))
     :by    (assoc (apply dissoc (:by kept) gone) k v)}))

(defn forget
  "`kept` without what is under `k` — only if that is still `v` (a later one kept
  under the same key stays)."
  [kept k v]
  (if (= v (recall kept k))
    {:order (filterv #(not= k %) (:order kept)) :by (dissoc (:by kept) k)}
    kept))
