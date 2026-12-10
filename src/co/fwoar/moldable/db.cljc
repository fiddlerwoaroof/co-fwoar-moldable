(ns co.fwoar.moldable.db
  "The one way to the graph's database: what the rest of the code asks of it, by the
  names datascript gives them (q, pull, entity, entid, datoms, transact! …), whatever
  engine is behind it.

  Datascript is the engine unless another is given. Another is something that makes a
  connection (`*connect*`) and a value out of a snapshot (`*open*`), whose connections are
  `Connection`s and whose values are `Database`s; a call finds the engine from the value it
  is handed, so code that reads a graph says nothing of which it is. Only where a database
  is made is one chosen. (Datahike: co.fwoar.moldable.db.datahike.)

  Every value answers `(:schema db)` with the schema in datascript's form ({attr
  {:db/valueType …}}), and a datom `:e`, `:a`, `:v` and `:tx`.

  What leaves the JVM is always datascript's: the browser, node, the edge Worker and the
  native core load a snapshot (`serializable`), which another engine's value is exported
  to. In ClojureScript these names are therefore datascript's own.

  **What a query may call is the engine's to hold down**: datascript's is in
  co.fwoar.moldable.graph, and another engine must be held to the same list before a
  database of it is given query text from outside."
  (:require [datascript.core :as d]))

#?(:clj
   (defprotocol Database
     "A database value of an engine that is not datascript."
     (-q [db query inputs] "Run `query` over `inputs`, of which `db` is the first Database.")
     (-pull [db pattern eid])
     (-entity [db eid])
     (-entid [db eid])
     (-with [db tx-data] "The value with a transaction laid over it; nothing is written.")
     (-datoms [db index components] "As datascript's, without any the engine keeps for itself.")))

#?(:clj
   (defprotocol Connection
     "A connection of an engine that is not datascript: deref'd, it is its present Database."
     (-transact! [conn tx-data] "-> {:tx-data datoms …}")))

#?(:clj
   (def ^:dynamic *connect*
     "What makes a connection to an empty database: (fn [schema]), the schema in
     datascript's form."
     d/create-conn))

#?(:clj
   (def ^:dynamic *open*
     "What a snapshot that has been read becomes: (fn [datascript-db]) -> the value to use."
     identity))

#?(:clj (defn- other? [x] (instance? co.fwoar.moldable.db.Database x)))

;; ------------------------------------------------------------------------ making one

#?(:clj  (defn create-conn "A connection to an empty database with this schema." [schema] (*connect* schema))
   :cljs (def create-conn d/create-conn))

#?(:clj  (defn empty-db "An empty database value." ([] (empty-db {})) ([schema] @(create-conn schema)))
   :cljs (def empty-db d/empty-db))

(defn from-datoms
  "A database in memory (datascript's) holding `datoms`, whichever engine they are from."
  [datoms schema]
  (d/init-db #?(:clj  (map (fn [dt] (if (d/datom? dt) dt (d/datom (:e dt) (:a dt) (:v dt) (:tx dt)))) datoms)
                :cljs datoms)
             schema))

#?(:clj  (defn transact! "Transact through a connection -> {:tx-data datoms …}." [conn tx-data]
           (if (instance? co.fwoar.moldable.db.Connection conn)
             (-transact! conn tx-data)
             (d/transact! conn tx-data)))
   :cljs (def transact! d/transact!))

#?(:clj  (defn db-with "The value with a transaction laid over it; nothing is written." [db tx-data]
           (if (other? db) (-with db tx-data) (d/db-with db tx-data)))
   :cljs (def db-with d/db-with))

;; --------------------------------------------------------------------------- reading

#?(:clj  (defn q "Run a query over its inputs." [query & inputs]
           (if-let [db (first (filter other? inputs))]
             (-q db query inputs)
             (apply d/q query inputs)))
   :cljs (def q d/q))

#?(:clj  (defn pull "An entity's attributes, as `pattern` asks." [db pattern eid]
           (if (other? db) (-pull db pattern eid) (d/pull db pattern eid)))
   :cljs (def pull d/pull))

#?(:clj  (defn entity "An entity as a map that reads its attributes when asked." [db eid]
           (if (other? db) (-entity db eid) (d/entity db eid)))
   :cljs (def entity d/entity))

#?(:clj  (defn entid "The id a lookup ref names, or nil." [db eid]
           (if (other? db) (-entid db eid) (d/entid db eid)))
   :cljs (def entid d/entid))

#?(:clj  (defn datoms "The datoms of an index that begin with `components`, in its order." [db index & components]
           (if (other? db) (-datoms db index components) (apply d/datoms db index components)))
   :cljs (def datoms d/datoms))

;; ------------------------------------------------------------------------- snapshots

(defn serializable
  "The present state of a database as data to be written as JSON: datascript's form,
  which every other side reads."
  [db]
  (d/serializable #?(:clj  (if (other? db) (from-datoms (datoms db :eavt) (:schema db)) db)
                     :cljs db)))

#?(:clj  (defn from-serializable "The database that `serializable` wrote." [data]
           (*open* (d/from-serializable data)))
   :cljs (def from-serializable d/from-serializable))
