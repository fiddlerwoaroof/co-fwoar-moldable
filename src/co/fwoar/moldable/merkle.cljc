(ns co.fwoar.moldable.merkle
  "A graph's facts by name, chunked by key into a Merkle Search Tree: what two copies of a
  graph compare to find where they differ, without either's entity numbers, and what a copy
  is brought to another's by (co.fwoar.moldable.sync).

  **A fact by name.** Every entity is named by an identity attribute (one the schema makes
  `:db.unique/identity`): the application's own (`:ident` of co.fwoar.moldable.graph/host)
  where it has one, else the first of the others by name. A fact is that name, the
  attribute and the value — a reference by the name of what it refers to — so the set of
  a graph's facts is the same whatever store or engine holds it, and a reference stays a
  name inside a fact: the graph's cycles never enter the hashing. The name's own fact (an
  entity's identity) is one of its facts, so an entity with nothing else is still said. An
  entity with no identity, and a fact that refers to one, are left out.

  **Written canonically.** A fact is the JSON array `[[identity, value], attribute, value]`
  (an attribute without its colon; a keyword value as `{\"k\": \"ns/name\"}`; a reference as
  `[identity, value]` of its target), written by co.fwoar.moldable.json — the same bytes on
  the JVM and in JavaScript — and hashed as that text (SHA-256, the first 32 hex digits).

  **Chunked by key.** The facts are sorted by entity and then by text; a leaf is a run of
  whole entities (an entity's facts never split), cut after an entity whose name's hash
  begins with a 0 (one in sixteen: k = 16). An entity whose hash begins with two ends a
  node one level up too, and so on: a node at depth d is a run of nodes at depth d - 1,
  cut after one whose last entity's hash begins with more than d zeros. So the tree is
  decided by the set alone — two copies holding the same facts have the same root,
  however they came by them — and a change touches only the path down to where it is.
  A leaf's hash is over `0` and its facts' texts, a line each; a node's over its depth and
  its children's hashes (measured: wiki page graph-store, \"Measured\";
  ticket:6a22da5d).

  A tree is {:root hash :nodes {hash node} :facts n}; a node is {:depth 0 :facts [text …]}
  or {:depth d :children [hash …]}. Portable: the server and the native core make it with
  this same code."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.graph :as mg]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.platform :as platform]))

(def chunking
  "The name of this way of naming and chunking: two sides compare trees only where they
  say the same."
  "mst16-1")

;; ------------------------------------------------------------------------ names

(defn- attr-text [a] (subs (str a) 1))

(defn identities
  "The schema's identity attributes, in the order an entity's name is looked for."
  [db]
  (let [ident (:ident @mg/host)]
    (vec (sort-by (fn [a] [(if (= a ident) 0 1) (attr-text a)])
                  (for [[a m] (:schema db) :when (= :db.unique/identity (:db/unique m))] a)))))

(defn- ref-attr? [db a] (= :db.type/ref (get-in (:schema db) [a :db/valueType])))

(defn- written-value
  "A plain value as a fact writes it: a keyword as {\"k\" its text}."
  [v]
  (if (keyword? v) {"k" (attr-text v)} v))

(defn- read-value [x]
  (if (map? x) (keyword (get x "k")) x))

(defn namer
  "eid -> the entity's name [identity-text written-value], or nil where it has no identity.
  Remembers what it has named."
  [db]
  (let [ids  (identities db)
        seen (volatile! {})]
    (fn [e]
      (if (contains? @seen e)
        (get @seen e)
        (let [n (some (fn [a] (when-let [dt (first (d/datoms db :eavt e a))]
                                [(attr-text a) (written-value (:v dt))]))
                      ids)]
          (vswap! seen assoc e n)
          n)))))

(defn entity-text "An entity's name as text." [n] (json/write n))

(defn- fact-text [etext a v]
  (str "[" etext "," (json/write a) "," (json/write v) "]"))

(defn entities
  "The graph's facts by name, an entity at a time, in order:
  [{:key entity-text :facts [fact-text …]} …]."
  [db]
  (let [named (namer db)
        ref?  (memoize #(ref-attr? db %))]
    (->> (d/datoms db :eavt)
         (partition-by :e)
         (keep (fn [dts]
                 (when-let [n (named (:e (first dts)))]
                   (let [etext (entity-text n)]
                     {:key   etext
                      :facts (vec (sort (keep (fn [{:keys [a v]}]
                                                (let [v (if (ref? a) (named v) (written-value v))]
                                                  (when (some? v) (fact-text etext (attr-text a) v))))
                                              dts)))}))))
         (sort-by :key)
         vec)))

;; ------------------------------------------------------------------------ hashing

(defn digest "A text's hash: the first 32 hex digits of its SHA-256." [text]
  (subs (platform/sha256-hex text) 0 32))

(defn- level
  "How many levels an entity ends: the 0s its name's hash begins with (at most 8)."
  [etext]
  (let [h (platform/sha256-hex etext)]
    (loop [i 0] (if (and (< i 8) (= \0 (nth h i))) (recur (inc i)) i))))

(defn leaf-hash [facts] (digest (str "0\n" (str/join "\n" facts))))
(defn node-hash [depth children] (digest (str depth "\n" (str/join "\n" children))))

(defn- runs
  "Items cut after each whose :lv is more than `depth`."
  [items depth]
  (loop [acc [] cur [] xs (seq items)]
    (if-not xs
      (cond-> acc (seq cur) (conj cur))
      (let [i (first xs) cur (conj cur i)]
        (if (> (:lv i) depth) (recur (conj acc cur) [] (next xs)) (recur acc cur (next xs)))))))

(defn tree
  "The tree of a graph's facts (see the namespace's doc). `like`, a tree made before: a
  leaf it has is taken from it, so trees made one after another share what is the same."
  ([db] (tree db nil))
  ([db like]
   (let [ents   (entities db)
         shared (:nodes like)
         leaf   (fn [grp]
                  (let [facts (into [] (mapcat :facts) grp)
                        h     (leaf-hash facts)]
                    {:hash h :lv (:lv (peek grp)) :node (or (get shared h) {:depth 0 :facts facts})}))
         leaves (mapv leaf (runs (map #(assoc % :lv (level (:key %))) ents) 0))]
     (loop [items  (if (seq leaves) leaves [{:hash (leaf-hash []) :lv 0 :node {:depth 0 :facts []}}])
            depth  1
            nodes  (into {} (map (juxt :hash :node)) leaves)]
       (let [nodes (into nodes (map (juxt :hash :node)) items)]
         (if (<= (count items) 1)
           {:root (:hash (first items)) :nodes nodes :facts (reduce + (map (comp count :facts) ents))}
           (recur (mapv (fn [grp]
                          (let [children (mapv :hash grp)]
                            {:hash (node-hash depth children) :lv (:lv (peek grp))
                             :node {:depth depth :children children}}))
                        (runs items depth))
                  (inc depth)
                  nodes)))))))

;; ------------------------------------------------------------------- what differs

(defn leaves
  "The hashes of the leaves under `root`, each node looked up in `nodes`: nil where one
  is not there."
  [nodes root]
  (loop [todo [root] out []]
    (if (empty? todo)
      out
      (let [h (peek todo) n (get nodes h)]
        (cond (nil? n) nil
              (zero? (:depth n)) (recur (pop todo) (conj out h))
              :else (recur (into (pop todo) (rseq (:children n))) out))))))

(defn- facts-of [nodes hashes] (into #{} (mapcat #(:facts (get nodes %))) hashes))

(defn difference
  "What takes the facts of tree `from` to those under `root` (its nodes in `nodes`, which
  may hold `from`'s too): {:retract [text …] :assert [text …]}, each sorted. Only the leaves
  that are not in both are read."
  [from nodes root]
  (let [was (set (leaves (:nodes from) (:root from)))
        now (set (leaves nodes root))
        gone (facts-of (:nodes from) (remove now was))
        came (facts-of nodes (remove was now))]
    {:retract (vec (sort (remove came gone)))
     :assert  (vec (sort (remove gone came)))}))

(defn wanted
  "What a copy holding tree `mine` still needs, to have every node under `root`: the hashes
  of those it has neither made nor been given (`got`, {hash node}). A node it has made is
  one it holds the whole of."
  [mine got root]
  (loop [todo [root] out []]
    (if (empty? todo)
      (vec (distinct out))
      (let [h (peek todo)]
        (cond (contains? (:nodes mine) h) (recur (pop todo) out)
              (contains? got h) (let [n (get got h)]
                                  (recur (into (pop todo) (when (pos? (:depth n)) (:children n))) out))
              :else (recur (pop todo) (conj out h)))))))

;; ------------------------------------------------------------------- as it travels

(defn node-data
  "A node as it is sent: {\"depth\" d \"children\" [hash …]} or {\"depth\" 0 \"facts\"
  [fact …]}, each fact as data. (A server writing many may splice the texts instead:
  `node-json`.)"
  [{:keys [depth children facts]}]
  (if (pos? depth)
    {"depth" depth "children" children}
    {"depth" 0 "facts" (mapv platform/read-json facts)}))

(defn node-json
  "A node as JSON text, its facts' texts as they are."
  [{:keys [depth children facts]}]
  (if (pos? depth)
    (json/write {"depth" depth "children" children})
    (str "{\"depth\":0,\"facts\":[" (str/join "," facts) "]}")))

(defn received
  "A node as it was sent (data: `node-data`'s, keys strings) -> the node, or nil where it
  is not what `hash` says it is."
  [hash sent]
  (let [depth (get sent "depth")]
    (if (and (number? depth) (pos? depth))
      (let [children (vec (get sent "children"))]
        (when (= hash (node-hash depth children)) {:depth depth :children children}))
      (let [facts (mapv json/write (get sent "facts"))]
        (when (= hash (leaf-hash facts)) {:depth 0 :facts facts})))))

;; ------------------------------------------------------------- a copy brought on

(defn- entity-ref
  "A name as written (data) -> a lookup ref."
  [[a v]]
  [(keyword a) (read-value v)])

(defn- fact-of
  "A fact's text or data -> [lookup-ref attribute value], the value a lookup ref for a
  reference."
  [db f]
  (let [[n a v] (if (string? f) (platform/read-json f) f)
        a       (keyword a)]
    [(entity-ref n) a (if (ref-attr? db a) (entity-ref v) (read-value v))]))

(defn patch
  "`db` with what a difference says ({:retract [fact …] :assert [fact …]}, each a text or
  data) taken out and put in, under `schema` (the datascript schema the facts are of; the
  database's own where nil). A fact retracted that the database does not hold, or of an
  entity it does not have, is passed over."
  ([db diff] (patch db diff nil))
  ([db {:keys [retract assert]} schema]
   (let [db      (if (and schema (not= schema (:schema db))) (d/from-datoms (d/datoms db :eavt) schema) db)
         gone    (map #(fact-of db %) retract)
         ident?  (fn [[[ia] a]] (= ia a))
         held?   (fn [lookup] (some? (d/entid db lookup)))
         plain   (for [[e a v :as f] gone
                       :when (and (not (ident? f)) (held? e) (or (not (vector? v)) (held? v)))]
                   [:db/retract e a v])
         whole   (for [[e :as f] gone :when (and (ident? f) (held? e))] [:db.fn/retractEntity e])
         db      (cond-> db (seq plain) (d/db-with plain))
         db      (cond-> db (seq whole) (d/db-with whole))
         came    (map #(fact-of db %) assert)
         tid     (fn [[a v]] (str "e " (attr-text a) " " (json/write (written-value v))))
         named   (distinct (concat (map first came) (keep (fn [[_ _ v]] (when (vector? v) v)) came)))
         tx      (concat (for [[a v :as n] named] {:db/id (tid n) a v})
                         (for [[e a v :as f] came :when (not (ident? f))]
                           [:db/add (tid e) a (if (vector? v) (tid v) v)]))]
     (cond-> db (seq came) (d/db-with (vec tx))))))
