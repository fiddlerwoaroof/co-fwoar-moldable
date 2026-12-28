(ns co.fwoar.moldable.db.datahike
  "Datahike behind co.fwoar.moldable.db. `connect` makes a connection to a store; with
  `use-memory!` every database the process makes or loads from a snapshot is Datahike's, in
  memory, which is how the tests are run on it.

  Nothing requires this namespace, and the library does not depend on Datahike: who loads it
  names org.replikativ/datahike (the alias :datahike). What a query may call is held down by
  co.fwoar.moldable.db.datahike-limits, loaded with it.

  The same transactions give the same entity and transaction ids as in datascript, so that an
  export of either is the same snapshot. Datahike numbers as datascript does, but keeps the
  schema as entities; these are therefore written with the first transaction rather than in one
  of their own, under ids above the transactions', which the numbering of entities passes over.
  They, and the time Datahike gives each transaction, are the engine's own and left out of
  `datoms`."
  (:require [co.fwoar.moldable.db :as db]
            [co.fwoar.moldable.db.datahike-limits :as limits]
            [co.fwoar.moldable.db.schema :as schema]
            [datahike.api :as dh]
            [datahike.db.utils :as dbu]
            [datahike.query.index-ordered-aggregate :as ordered]))

;; Datahike (0.8.2027) answers an aggregate over a join of two entities by walking its
;; indexes where it can. While it looks whether it can, it takes the third element of every
;; clause: a pattern that names no value (`[?e ?a]`, `[?e :thing/name]`) throws
;; IndexOutOfBoundsException, though the query is good and the ordinary way answers it.
;; `*enabled*` is Datahike's own switch for this; it is off for the whole process, so that a
;; query run around this adapter is answered too (the test
;; `an-aggregate-over-a-join-may-leave-a-value-out`).
(alter-var-root #'ordered/*enabled* (constantly false))

;; (A value stays as it is while others are made from it — the test `a-value-stays-as-it-is`:
;; since 0.8 Datahike's sorted set no longer writes into nodes an older value still has.)
(def ^:private schema-id "The first of the schema's entity ids." 2000000000)

(defn- own?
  "Is this datom one Datahike keeps for itself?"
  [dt]
  (or (>= (:e dt) schema-id) (= :db/txInstant (:a dt))))

(defn- schema-tx [schema]
  (vec (map-indexed (fn [i [a spec]]
                      (merge {:db/id (+ schema-id i) :db/ident a :db/cardinality :db.cardinality/one} spec))
                    (sort-by key schema))))

(defn- to-install
  "The schema's transaction data, while `value` does not have it yet."
  [value schema]
  (if (or (empty? schema) (contains? (:schema value) (ffirst schema))) [] (schema-tx schema)))

;; What a transaction changes. Datahike writes a single-valued attribute's value again when
;; it is asserted again, under the new transaction, and reports no retraction of one that is
;; replaced: the graph would say of a fact repeated that it was first asserted then. A
;; transaction is therefore worked out first (`dh/with`, which writes nothing), and only the
;; difference it makes is written, as datascript would have it.

(defn- changes
  "The operations that take `value` to what `datoms` (a transaction's, as Datahike worked
  them out) leave it at: no value that is there already, and a replaced one retracted."
  [value schema tx datoms]
  (let [many? (fn [a] (= :db.cardinality/many (get-in schema [a :db/cardinality])))
        ref?  (fn [a] (= :db.type/ref (get-in schema [a :db/valueType])))
        ;; the transaction is written in another of the same number: it is named, not numbered
        id    (fn [e] (if (= tx e) :db/current-tx e))
        op    (fn [op e a v] [op (id e) a (if (ref? a) (id v) v)])]
    (first
     (reduce (fn [[ops held] dt]
               (let [{:keys [e a v added]} dt
                     now  (or (get held [e a]) (set (map :v (dh/datoms value :eavt e a))))
                     ;; (by =, not as a set: a set of false finds nothing)
                     gone (cond (not added) (filter #(= v %) now)
                                (many? a)   nil
                                :else       (remove #(= v %) now))
                     new? (and added (not (contains? now v)))]
                 [(cond-> (into ops (map #(op :db/retract e a %)) gone)
                    new? (conj (op :db/add e a v)))
                  (assoc held [e a] (cond-> (reduce disj now gone) new? (conj v)))]))
             [[] {}]
             datoms))))

(defn- worked-out
  "Transaction data -> what is to be written over `value` for it. (`own`: the schema's
  entities to write with it, where they are not the ones `schema` would install.)"
  ([value schema tx-data] (worked-out value schema tx-data (to-install value schema)))
  ([value schema tx-data own]
   (let [report (dh/with value (into own tx-data))]
     (into own (changes (:db-before report) schema (:max-tx (:db-after report)) (remove own? (:tx-data report)))))))

(def ^:private removed
  "What an attribute's entity says (its :db/doc) when the schema no longer has it."
  "co.fwoar.moldable: no longer in the schema")

(defn- gone? [entry] (= removed (:db/doc entry)))

(defn- replaced
  "The operations on the schema's entities in `value` that make its schema `schema`. An
  attribute gone is marked so (`removed`), its entity kept: Datahike (0.8) will not drop the
  entry of an attribute that has data, or had, and under :schema-flexibility :read an entry
  says only how values are typed — what was written by it stays either way. One back as it
  was has the mark retracted. One changed has its entity's facts retracted and an entity of
  its own, numbered after the last, as one new has. (Datahike refuses to change the type
  of an attribute that holds, or held, data: that is not done to a store here.)"
  [value schema]
  (let [has    (into {} (filter #(>= (val %) schema-id)) (:ident-ref-map value))
        now    (:schema value)
        redo   (set (for [[a _] has :when (and (contains? schema a)
                                               (not= (schema/kept (get schema a)) (schema/kept (get now a))))]
                      a))
        drop   (sort (for [[a _] has :when (and (not (contains? schema a)) (not (gone? (get now a))))] a))
        back   (sort (for [[a _] has :when (and (contains? schema a) (not (redo a)) (gone? (get now a)))] a))
        new    (sort-by first (for [[a spec] schema :when (or (redo a) (not (contains? has a)))] [a spec]))
        next   (inc (reduce max (dec schema-id) (vals has)))]
    (vec (concat
          (for [a (sort redo), [k v] (sort-by key (get now a))]
            [:db/retract (has a) k v])
          (for [a drop] [:db/add (has a) :db/doc removed])
          (for [a back] [:db/retract (has a) :db/doc removed])
          (map-indexed (fn [i [a spec]] (merge {:db/id (+ next i) :db/ident a :db/cardinality :db.cardinality/one} spec))
                       new)))))

;; A value of the past (as-of, since, the history): read only. Its datoms are the engine's
;; less what Datahike keeps for itself; a history's carry :added.
(deftype Past [value schema]
  clojure.lang.ILookup
  (valAt [this k] (.valAt this k nil))
  (valAt [_ k not-found] (if (= :schema k) schema (get value k not-found)))
  db/Database
  (-q [_ query inputs] (limits/limited (apply dh/q query (map #(if (instance? Past %) (.-value ^Past %) %) inputs))))
  (-pull [_ pattern eid] (dh/pull value pattern eid))
  (-entity [_ eid] (dh/entity value eid))
  (-entid [_ eid] (dbu/entid value eid))
  (-with [_ _] (throw (ex-info "a value of the past is read, never written over" {})))
  (-datoms [_ index components] (remove own? (apply dh/datoms value index components)))
  db/Temporal
  (-history? [_] true)
  ;; (a window: what was asserted after one transaction, as it was after another)
  (-as-of [_ t] (Past. (dh/as-of value t) schema))
  (-since [_ t] (Past. (dh/since value t) schema))
  (-history [_] (throw (ex-info "the history is of the present value" {}))))

(defn- kept? [stored] (true? (:keep-history? (:config stored))))

(defn- dated
  "Transaction data -> [it without the time it gives its own transaction, that time]. A
  transaction may say when it happened (`{:db/id \"datomic.tx\" :db/txInstant t}`), as one
  replayed from a history does: the time is the engine's, given as Datahike takes it."
  [tx-data]
  (let [tx? #(and (map? %) (contains? #{"datomic.tx" :db/current-tx} (:db/id %)) (contains? % :db/txInstant))
        at  (some #(when (tx? %) (:db/txInstant %)) tx-data)]
    (if at
      [(into [] (keep #(if (tx? %) (let [m (dissoc % :db/txInstant)] (when (next m) m)) %)) tx-data) at]
      [tx-data nil])))

;; `value` is what is read; `stored` what is written over. They differ only while the store
;; is empty, when the schema is laid over the one and not yet in the other.
(defn- seen
  "`stored` read through `pred` (a filter, co.fwoar.moldable.db/filtered), or as it is."
  [stored pred]
  (if pred (dh/filter stored (fn [_ dt] (pred dt))) stored))

;; `pred`, where it is not nil, is the filter the value is read through: kept by what is laid
;; over it.
(deftype Value [value stored schema pred]
  clojure.lang.ILookup
  (valAt [this k] (.valAt this k nil))
  (valAt [_ k not-found] (if (= :schema k) schema (get stored k not-found)))
  db/Database
  (-q [_ query inputs] (limits/limited (apply dh/q query (map #(if (instance? Value %) (.-value ^Value %) %) inputs))))
  (-pull [_ pattern eid] (dh/pull value pattern eid))
  (-entity [_ eid] (dh/entity value eid))
  (-entid [_ eid] (dbu/entid value eid))
  (-with [_ tx-data] (let [after (dh/db-with stored (worked-out stored schema (first (dated tx-data))))] (Value. (seen after pred) after schema pred)))
  (-datoms [_ index components] (remove own? (apply dh/datoms value index components)))
  db/Worked
  (-with-worked [_ tx-data]
    (let [ops   (worked-out stored schema (first (dated tx-data)))
          after (dh/db-with stored ops)]
      [(Value. (seen after pred) after schema pred) ops]))
  db/Filterable
  (-filtered [_ p]
    (let [both (if pred (fn [dt] (and (pred dt) (p dt))) p)]
      (Value. (seen value p) stored schema both)))
  schema/LaidOver
  (-with-schema [_ new tx-data]
    ;; (as the connection's -transact-schema! below, written nowhere)
    (let [own   (if (seq (to-install stored schema)) (to-install stored new) (replaced stored new))
          after (dh/db-with stored (worked-out stored new tx-data own))]
      (Value. (seen after pred) after new pred)))
  db/Temporal
  (-history? [_] (kept? stored))
  (-as-of [_ t] (Past. (dh/as-of value t) schema))
  (-since [_ t] (Past. (dh/since value t) schema))
  (-history [_] (Past. (dh/history value) schema)))

(defn value-of
  "A stored Datahike database (a connection's, a commit's) as a value of
  co.fwoar.moldable.db, under `schema` (datascript's form)."
  [stored schema]
  (let [own (to-install stored schema)]
    (Value. (if (seq own) (dh/db-with stored own) stored) stored schema nil)))

(deftype Conn [conn schema]
  clojure.lang.IDeref
  (deref [_] (value-of @conn @schema))
  db/Connection
  (-transact! [_ tx-data]
    ;; (one writer at a time through this connection: what is written was worked out from
    ;; the value before it)
    (locking conn
      (let [[tx-data at] (dated tx-data)
            ops          (worked-out @conn @schema tx-data)]
        (update (dh/transact conn (cond-> {:tx-data ops} at (assoc :tx-meta {:db/txInstant at})))
                :tx-data #(remove own? %)))))
  schema/SchemaChange
  (-transact-schema! [_ new tx-data]
    (locking conn
      (let [value @conn
            [tx-data at] (dated tx-data)
            ;; (a store still without its schema is given this one)
            own   (if (seq (to-install value @schema)) (to-install value new) (replaced value new))
            out   (dh/transact conn (cond-> {:tx-data (worked-out value new tx-data own)}
                                      at (assoc :tx-meta {:db/txInstant at})))]
        (reset! schema new)
        (update out :tx-data #(remove own? %))))))

(defn stored
  "The schema a store holds (a stored Datahike database's), in datascript's form: empty
  while none was written to it."
  [value]
  (into {} (for [[a e] (:ident-ref-map value) :when (and (>= e schema-id) (not (gone? (get (:schema value) a))))]
             [a (schema/kept (get (:schema value) a))])))

(defn connect
  "A connection to the store of this configuration (datahike.api's), which is made if there
  is none. A store keeps the schema it was made with: one that is not this schema is refused.
  With no schema (nil) it is opened with its own, to be changed by
  co.fwoar.moldable.db.schema/transact!."
  [config schema]
  ;; (:allow-index-backfill?: since 0.8 Datahike refuses a schema change that makes an
  ;; attribute in use unique or indexed unless it may index what is there already, which
  ;; a migration of the graph's schema does — co.fwoar.moldable.db.schema)
  (let [config (merge {:schema-flexibility :read :allow-index-backfill? true} config)]
    (when-not (dh/database-exists? config) (dh/create-database config))
    (let [conn (dh/connect config)
          has  (:schema @conn)
          kept (fn [spec] (merge {:db/cardinality :db.cardinality/one} (select-keys spec [:db/valueType :db/cardinality :db/unique])))]
      (when (and (seq schema) (contains? has (ffirst schema)))
        (when-let [other (seq (for [[a spec] schema :when (not= (kept spec) (kept (get has a)))] a))]
          (dh/release conn)
          (throw (ex-info (str "the store was made with another schema (" (first other)
                               (when (next other) (str " and " (dec (count other)) " more")) "): make it again, or open it with "
                               "its own (a schema of nil) and change that (co.fwoar.moldable.db.schema)")
                          {:attributes (vec other)}))))
      (Conn. conn (atom (if (some? schema) schema (stored @conn)))))))

(defn release
  "Let go of a connection; the store stays."
  [^Conn conn]
  (dh/release (.-conn conn)))

(defn connect-memory
  "A connection to a new store in memory, without history (or with it: `history?`)."
  ([schema] (connect-memory schema false))
  ([schema history?]
   (connect {:store {:backend :memory :id (random-uuid)} :keep-history? (boolean history?)} schema)))

(defn from-snapshot
  "A datascript database -> the same in a new store in memory: its transactions again, in
  their order and under their numbers."
  [snapshot]
  (let [schema (:schema snapshot)
        ref?   (fn [a] (= :db.type/ref (get-in schema [a :db/valueType])))
        by-tx  (group-by :tx (db/datoms snapshot :eavt))
        conn   (connect-memory schema)]
    (doseq [tx (range (inc (:max-tx @conn)) (inc (:max-tx snapshot)))
            :let [id #(if (= tx %) :db/current-tx %)]]
      (db/transact! conn (mapv (fn [{:keys [e a v]}] [:db/add (id e) a (if (ref? a) (id v) v)]) (by-tx tx))))
    @conn))

(defn use-memory!
  "From here on every database made or loaded in this process is Datahike's, in memory."
  []
  (alter-var-root #'db/*connect* (constantly connect-memory))
  (alter-var-root #'db/*open* (constantly from-snapshot)))
