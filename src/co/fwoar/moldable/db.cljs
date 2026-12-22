(ns co.fwoar.moldable.db
  "The one way to the graph's database, where there is no engine but datascript (the
  browser, node, the edge Worker, the native core): datascript's own functions, under
  the names db.clj, beside this, gives them on the JVM and describes there.

  What is not here only the JVM has: another engine, and a past (`as-of`, `since`,
  `history`)."
  (:require [datascript.core :as d]))

;; ------------------------------------------------------------------------ making one

(def create-conn d/create-conn)
(def empty-db d/empty-db)
(def transact! d/transact!)
(def db-with d/db-with)

(defn from-datoms
  "A database holding `datoms` under `schema`."
  [datoms schema]
  (d/init-db (map (fn [dt] (if (d/datom? dt) dt (d/datom (:e dt) (:a dt) (:v dt) (:tx dt)))) datoms) schema))

;; --------------------------------------------------------------------------- reading

(defn answering
  "A database value that answers queries by `f` — (fn [query inputs]) — in place of
  running them (see db.clj; co.fwoar.moldable.cut)."
  [db f]
  (vary-meta db assoc ::answers f))

(defn- answers-of [x] (when (satisfies? IMeta x) (::answers (meta x))))

(defn answering? "Is this a database value that answers queries from what it was given (`answering`)?" [x]
  (some? (answers-of x)))

(defn q "Run a query over its inputs." [query & inputs]
  (if-let [f (some answers-of inputs)]
    (f query inputs)
    (apply d/q query inputs)))

(def pull d/pull)
(def entity d/entity)
(def entid d/entid)
(def datoms d/datoms)

;; ------------------------------------------------------------------------- snapshots

(def serializable d/serializable)
(def from-serializable d/from-serializable)

;; ---------------------------------------------------------- what a query may call

(defn hold-queries!
  "Nothing to hold here: ClojureScript's datascript resolves no symbol beyond its own
  table, and a query runs in the reader's own process over data they already hold. (An
  application that answers others from ClojureScript cuts datascript's table itself.)"
  [_query-fns _query-aggregates _granted]
  nil)
