(ns co.fwoar.moldable.sync
  "A copy of the graph brought to the server's by difference (ticket:6a22da5d): what the
  server answers a copy, and what the copy does with the answer. Both halves are here, so
  the server and the native core speak it with the same code (co.fwoar.moldable.merkle
  makes the trees).

  **A copy says what it is of** by its mark, a JSON text kept as the copy's version:
  {\"chunking\" \"root\" \"meta\" \"commit\"} — the root of the tree of the facts it holds,
  the hash of the schemas it holds them under, and the commit it was made from (which the
  server's answer says; the root, not the commit, decides).

  **The server answers** `GET /api/sync?root=&meta=&commit=&chunking=` by one of:

  - `same`: the copy is the server's (its root is the server's root);
  - `difference`: the server made the tree the copy names lately (it keeps the trees of the
    last snapshots it served, a list for each cut of the graph a token reads) — the facts
    to retract and to assert, by name: the fast path, one answer;
  - `walk`: it did not, or the copy's chunking is another — the root node of its tree, and
    the copy asks for the nodes it does not hold (`POST /api/sync-nodes {root want}`, one
    level a round) down to the leaves that differ, whose facts it is sent;
  - `whole`: the copy holds nothing, asked for it, or the difference would be larger than
    half the facts — the snapshot, as GET /graph.json writes it, the mark in a header.

  Every answer but the whole one says the server's root, commit, built and stats, and its
  schemas where the copy's `meta` is not theirs; and the mark the copy is then of.

  **The copy** patches its database by the difference (co.fwoar.moldable.merkle/patch): a
  node it is sent is checked against its hash, so a walk ends with exactly the server's
  facts or not at all; a copy that cannot follow asks for the whole."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.merkle :as merkle]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.trace :as trace]))

;; ------------------------------------------------------------- what is said whole

(defn- attr-text [k] (subs (str k) 1))

(defn schema-data
  "A datascript schema as it travels: {\"node/ref\" {\"db/unique\" \"db.unique/identity\"}}."
  [schema]
  (into (sorted-map)
        (for [[a m] schema]
          [(attr-text a) (into (sorted-map) (for [[k v] m] [(attr-text k) (if (keyword? v) (attr-text v) v)]))])))

(defn read-schema
  "`schema-data`'s, read: a value of datascript's own vocabulary (\"db.type/ref\") a keyword."
  [data]
  (into {} (for [[a m] data]
             [(keyword a) (into {} (for [[k v] m]
                                     [(keyword k) (if (and (string? v) (str/starts-with? v "db.")) (keyword v) v)]))])))

(defn meta-data
  "What a copy holds whole beside its facts and is sent when it changed: the graph's
  schema as the snapshot says it, and the database's."
  [{:keys [db schema]}]
  {"schema" (or schema {}) "db_schema" (schema-data (:schema db))})

(defn meta-hash [meta] (merkle/digest (json/write meta)))

(defn mark
  "The mark of a copy of the tree `root`, its schemas hashed `meta`, made from `commit`."
  [root meta commit]
  (json/write (array-map "chunking" merkle/chunking "root" root "meta" meta "commit" commit)))

(defn read-mark
  "A copy's version -> {:root :meta :commit :chunking}, or nil where it is not a mark (a
  copy taken whole before, versioned by its ETag)."
  [text]
  (let [m (when (and (string? text) (str/starts-with? text "{"))
            (try (platform/read-json text) (catch #?(:clj Exception :cljs :default) _ nil)))]
    (when (and (map? m) (string? (get m "root")))
      {:root (get m "root") :meta (get m "meta") :commit (get m "commit") :chunking (get m "chunking")})))

;; --------------------------------------------------------------- the server's half

(defn- splice
  "A JSON object of `fields` (written) and `texts` ([[key x] …]: what is JSON already, put
  in as it is — `x` one text, or texts made an array)."
  [fields texts]
  (str "{" (str/join "," (concat (for [[k v] fields] (str (json/write (str k)) ":" (json/write v)))
                                 (for [[k x] texts]
                                   (str (json/write (str k)) ":" (if (string? x) x (str "[" (str/join "," x) "]"))))))
       "}"))

(def ^:private most
  "The share of the facts above which the whole is sent in place of a difference."
  0.5)

(defn answer
  "The server's answer to a copy that asks `asked` ({:root :meta :chunking :whole}): `now`
  the server's ({:tree :meta :meta-hash :commit :built :stats}), `earlier` the trees it
  made before for the same cut, newest first. -> {:sync kind :mark text :body json-text}
  — no body where it is `whole`: the server writes the snapshot."
  [{:keys [tree meta meta-hash commit built stats]} earlier {:keys [root chunking whole] :as asked}]
  (let [m      (mark (:root tree) meta-hash commit)
        fields (fn [kind]
                 (cond-> (array-map "sync" kind "chunking" merkle/chunking "root" (:root tree)
                                    "commit" commit "built" built "stats" (or stats {})
                                    "meta_hash" meta-hash "mark" m)
                   (not= (:meta asked) meta-hash) (assoc "meta" meta)))
        basis  (when (and root (= chunking merkle/chunking))
                 (some #(when (= root (:root %)) %) (cons tree earlier)))]
    (cond
      (or whole (nil? root) (not= chunking merkle/chunking)) {:sync "whole" :mark m}
      (and (= root (:root tree)) (= (:meta asked) meta-hash)) {:sync "same" :mark m :body (splice (fields "same") nil)}
      basis
      (let [{:keys [retract assert]} (merkle/difference basis (:nodes tree) (:root tree))]
        (if (> (+ (count retract) (count assert)) (* most (max 1 (:facts tree))))
          {:sync "whole" :mark m}
          {:sync "difference" :mark m
           :body (splice (assoc (fields "difference") "from" root) [["retract" retract] ["assert" assert]])}))
      :else
      {:sync "walk" :mark m
       :body (splice (fields "walk")
                     [["nodes" (str "{" (json/write (:root tree)) ":" (merkle/node-json ((:nodes tree) (:root tree))) "}")]])})))

(def most-wanted "The nodes one request may ask for." 4096)

(defn nodes
  "The server's answer to `POST /api/sync-nodes` ({root want}) from the tree whose root
  that is (`tree`; nil where it made none such for this cut): {:status :body}. Only a node
  of that tree is sent."
  [tree {:strs [root want]}]
  (cond
    (nil? tree) {:status 409 :body (json/write {"error" (str "no tree " root " here now: ask /api/sync again")})}
    (or (not (sequential? want)) (> (count want) most-wanted))
    {:status 400 :body (json/write {"error" (str "want: at most " most-wanted " hashes")})}
    :else
    {:status 200
     :body (str "{\"root\":" (json/write (:root tree)) ",\"nodes\":{"
                (str/join "," (for [h (distinct want) :let [n (get (:nodes tree) (str h))] :when n]
                                (str (json/write (str h)) ":" (merkle/node-json n))))
                "}}")}))

;; ----------------------------------------------------------------- the copy's half

(defn asking
  "What a copy whose version is `version` asks first: {\"path\" \"query\"}."
  [version]
  (let [{:keys [root meta commit chunking]} (read-mark version)]
    ;; (spec/sync, CatchUp: the copy says what it holds)
    (trace/emit! {:act "Hello" :root (when (= chunking merkle/chunking) root) :meta meta})
    {"path" "/api/sync"
     "query" (cond-> {"chunking" merkle/chunking}
               (and root (= chunking merkle/chunking)) (assoc "root" root)
               meta (assoc "meta" meta)
               commit (assoc "commit" commit))}))

(defn- reachable
  "The nodes under `root`, of `nodes`."
  [nodes root]
  (loop [todo [root] out {}]
    (if (empty? todo)
      out
      (let [h (peek todo) n (get nodes h)]
        (recur (into (pop todo) (when (pos? (:depth n 0)) (:children n))) (assoc out h n))))))

(defn- brought
  "The snapshot ({:db :built :stats :schema}) the answer brings `snapshot` to, its database
  patched by `diff` -> {:snapshot :mark}."
  [snapshot answer diff]
  (let [meta (get answer "meta")
        db   (merkle/patch (:db snapshot) diff (some-> (get meta "db_schema") read-schema))]
    {:snapshot (cond-> (assoc snapshot :db db :built (get answer "built") :stats (get answer "stats"))
                 meta (assoc :schema (get meta "schema")))
     :mark (get answer "mark")}))

(defn- step
  "Where a walk stands: the nodes still wanted, asked for; or none, and the copy brought."
  [{:keys [snapshot mine got answer] :as walking}]
  (let [root (get answer "root")
        want (merkle/wanted mine got root)]
    (if (seq want)
      {:walking walking
       :ask {"method" "POST" "path" "/api/sync-nodes" "body" {"root" root "want" (vec (take most-wanted want))}}}
      (let [nodes (merge (:nodes mine) got)
            done  (brought snapshot answer (merkle/difference mine nodes root))]
        (assoc done :tree {:root root :nodes (reachable nodes root)})))))

(defn- took!
  "Say which step of CatchUp (spec/sync) taking `answer` was, for the trace: the answer's
  kind, the root and schema it names (a walk's nodes: those walked to), and what it came
  to (`out`, take-answer's) — the copy brought, more nodes asked for, or neither."
  [walking answer out]
  (let [kind   (get answer "sync")
        nodes? (and walking (contains? answer "nodes"))
        of     (if nodes? (:answer walking) answer)]
    (trace/emit! (cond-> {:act   (cond nodes? "RecvNodes" (= "same" kind) "RecvSame" (= "difference" kind) "RecvDiff"
                                       (= "walk" kind) "RecvWalk" :else "Recv")
                          :root  (get of "root") :meta (get of "meta_hash")
                          :taken (some? (:snapshot out)) :more (some? (:ask out))}
                   (and (not nodes?) (= "difference" kind)) (assoc :from (get answer "from"))
                   (:whole out) (assoc :why (:whole out))))
    out))

(defn- taking
  "What `take-answer` answers."
  [{:keys [snapshot mine walking version]} answer]
  (let [kind (get answer "sync")
        from (:root (read-mark version))]
    (cond
      (and walking (contains? answer "nodes"))
      (let [got (reduce-kv (fn [got h sent]
                             (if-let [n (merkle/received (str h) sent)]
                               (assoc got (str h) n)
                               (reduced nil)))
                           (:got walking) (get answer "nodes"))]
        (if got
          (let [before (count (:got walking))]
            (if (= before (count got))
              {:whole "the server sent none of the nodes asked for"}
              (step (assoc walking :got got))))
          {:whole "a node was not what its hash says"}))
      (not= merkle/chunking (get answer "chunking")) {:whole "the server chunks another way"}
      (= "same" kind) {:same true :mark (get answer "mark")}
      ;; (a difference is laid only over the copy it is from: spec/sync, CatchUp.tla)
      (and (= "difference" kind) version (not= from (get answer "from")))
      {:whole "the difference is from another copy than this"}
      (= "difference" kind) (brought snapshot answer {:retract (get answer "retract") :assert (get answer "assert")})
      (= "walk" kind)
      (let [root (get answer "root")
            sent (get-in answer ["nodes" root])
            n    (when sent (merkle/received root sent))]
        (if-not n
          {:whole "the root was not what its hash says"}
          (step {:snapshot snapshot :answer answer :got {root n}
                 :mine (or mine (merkle/tree (:db snapshot)))})))
      :else {:whole (str "an answer of no kind known: " kind)})))

(defn take-answer
  "A copy takes an answer of the server's (data): `walking` where it is walking down a
  tree (what the last step left), `snapshot` what it holds, `version` the mark it holds it
  at (a difference from another is not taken), `mine` its tree where it has made one (else
  it is made here, only for a walk). -> one of
  {:same true :mark}; {:snapshot :mark :tree?} the copy brought; {:ask request :walking};
  {:whole why} — the copy cannot follow it and asks for the whole."
  [copy answer]
  (took! (:walking copy) answer (taking copy answer)))

(defn snapshot-data
  "A snapshot as GET /graph.json writes it (data, for a JSON writer)."
  [{:keys [db built stats schema]}]
  {"built" built "schema" schema "stats" stats "db" (d/serializable db)})
