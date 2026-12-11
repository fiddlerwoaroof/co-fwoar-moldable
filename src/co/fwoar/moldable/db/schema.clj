(ns co.fwoar.moldable.db.schema
  "A store's schema changed while it holds data, as co.fwoar.moldable.db reaches a database
  whatever the engine: `transact!` writes a transaction under which the schema becomes
  another. What the data must become first (a value too many for an attribute that holds one
  now, a value moved to another attribute) is the caller's to write, before: this changes
  only what the engine is told of the attributes.

  What an engine allows of a change is not asked: an attribute's type or uniqueness that its
  data would not satisfy is the caller's to refuse. On datascript the indexes are made again
  under the new schema; on Datahike the attributes' own entities are replaced, in the same
  transaction, so that both engines number what follows alike."
  (:require [co.fwoar.moldable.db :as db]))

(defprotocol SchemaChange
  "A connection of an engine that is not datascript whose schema can change."
  (-transact-schema! [conn schema tx-data] "-> {:tx-data datoms …}"))

(defn kept
  "What of an attribute's spec an engine is told, as datascript has it: its type, how many
  values it has, whether it is unique (one value is the default, and not said)."
  [spec]
  (let [spec (select-keys spec [:db/valueType :db/cardinality :db/unique])]
    (cond-> spec (= :db.cardinality/one (:db/cardinality spec)) (dissoc :db/cardinality))))

(defn same?
  "Do two schemas (datascript's form) say the same to an engine?"
  [a b]
  (= (update-vals (or a {}) kept) (update-vals (or b {}) kept)))

(defprotocol LaidOver
  "A database value of an engine that is not datascript, over which a transaction can be
  laid under another schema."
  (-with-schema [db schema tx-data] "-> the value; nothing is written"))

(defn- under
  "A datascript value under another schema, numbered on from where it was."
  [db schema]
  (if (same? schema (:schema db))
    db
    (assoc (db/from-datoms (db/datoms db :eavt) schema) :max-tx (:max-tx db) :max-eid (:max-eid db))))

(defn with
  "The value `db` with `tx-data` laid over it, its schema being `schema` (datascript's form)
  from this transaction on: what `transact!` would write, written nowhere."
  [db schema tx-data]
  (if (satisfies? LaidOver db)
    (-with-schema db schema tx-data)
    (db/db-with (under db schema) tx-data)))

(defn transact!
  "Transact `tx-data` through `conn`, the database's schema being `schema` (datascript's
  form) from this transaction on. -> {:tx-data datoms …}."
  [conn schema tx-data]
  (if (satisfies? SchemaChange conn)
    (-transact-schema! conn schema tx-data)
    (let [was @conn]
      (when-not (same? schema (:schema was))
        ;; (the numbering goes on from where it was, not from the last datom still held:
        ;; a transaction that only retracted is a number all the same)
        (reset! conn (assoc (db/from-datoms (db/datoms was :eavt) schema)
                            :max-tx (:max-tx was) :max-eid (:max-eid was))))
      ;; (failing, the database is what it was, its schema included)
      (try (db/transact! conn tx-data)
           (catch Throwable e (reset! conn was) (throw e))))))
