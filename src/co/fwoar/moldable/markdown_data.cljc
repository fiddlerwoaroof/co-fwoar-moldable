(ns co.fwoar.moldable.markdown-data
  "A parsed Markdown tree (co.fwoar.markdown's) as plain data, for a drawing that is not HTML (a native port): the
  same tree, with nothing keyword-, set- or order-dependent left in it, so it
  crosses to JSON as it is.

  A node is `[tag attrs & children]` as the engine makes it; as data it is
  `[\"tag\" {\"attr\" value} child ...]` — the tag's name, its attributes with
  string keys (always a map, maybe empty), then its children, text as strings.
  The document node keeps what its dialect's `:finish` constructs need (a
  footnote's blocks under \"footnotes\", their \"order\").

  `opts`: `:node` (fn [node]) -> data to put in a node's place, or nil to convert
  it as it is. An application resolves there what only it can (a link's
  target, a block whose content is computed), before it is turned into data.
  Every node of the tree is offered to it, the document node too."
  (:refer-clojure :exclude [name]))

(defn- name [k]
  (if (keyword? k)
    (if-let [ns (namespace k)] (str ns "/" (clojure.core/name k)) (clojure.core/name k))
    (str k)))

(defn- node?
  "A node: a tag and its attributes (the engine always gives a node both), so a
  vector of keywords (a document's `:finish`) is not one."
  [x]
  (and (vector? x) (keyword? (first x)) (map? (second x))))

(defn data
  "A parsed tree (or any node of one) as plain data (see the namespace)."
  ([tree] (data tree nil))
  ([tree {resolve :node}]
   (letfn [(value [x]
             (cond
               (node? x)    (or (when resolve (resolve x))
                                (let [[tag attrs & children] x]
                                  (into [(name tag) (value attrs)] (map value) children)))
               (map? x)     (into (sorted-map) (map (fn [[k v]] [(name k) (value v)])) x)
               (keyword? x) (name x)
               (set? x)     (vec (sort (map value x)))
               (sequential? x) (mapv value x)
               :else x))]
     (value tree))))
