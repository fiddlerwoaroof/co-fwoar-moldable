(ns co.fwoar.moldable.db.datahike-versions
  "A Datahike store on disk with its branches and commits, behind co.fwoar.moldable.db: what
  the adapter (co.fwoar.moldable.db.datahike) does for one connection, for a store that holds
  several lines of history.

  **One store, many branches.** A store is a directory and an id. Its branches are root
  pointers over shared index nodes, so a new one copies nothing. The store's first branch
  (Datahike's `:db`) is left empty here: it is what a history begins from. Every other
  branch is cut from a commit or from another branch.

  **A commit** is the state one transaction left, named by a uuid for good; it can be read
  as a database value while it is kept (`at`). A branch's commits are kept until the garbage
  is collected with a date (`gc!`): those older are then gone, though the head still answers
  for the past (`as-of`). A value read `as-of` is read only: nothing can be laid over it.

  **The id** is the store's identity (konserve refuses to connect under another): a store
  made again is another store, and what was learnt from the old one — commit ids, entity and
  transaction numbers — says nothing of it. Numbers are a branch's own besides: two branches
  cut from one commit give the same number to different things.

  Loaded only where Datahike is (the alias :datahike), as the adapter is."
  (:require [clojure.core.async :as async]
            [co.fwoar.moldable.db.datahike :as a]
            [datahike.api :as dh]
            [datahike.experimental.versioning :as dv]
            [datahike.gc :as gc]
            [konserve.core :as k])
  (:import (co.fwoar.moldable.db.datahike Conn Value)
           (java.util Date)))

(def ^:private root "The branch a store is made with, which stays empty." :db)

(defn- config [path id branch]
  {:store {:backend :file :path (str path) :id id} :keep-history? true :schema-flexibility :read :branch branch})

(defn exists? [path id] (dh/database-exists? (config path id root)))

(defn open
  "The store in the directory `path` under `id` (a uuid), with `schema` in datascript's form;
  made if there is none and `create?`. -> a handle for the functions below, or nil where there
  is no store. Close it (`close`) when done."
  [{:keys [path id schema create?]}]
  (let [cfg (config path id root)]
    (when (and create? (not (dh/database-exists? cfg))) (dh/create-database cfg))
    (when (dh/database-exists? cfg)
      {:path path :id id :schema schema :raw (dh/connect cfg) :conns (atom {})})))

(defn- kv [store] (:store @(:raw store)))

(defn branches
  "The store's branches (keywords), without the empty one it was made with."
  [store]
  (disj (set (k/get (kv store) :branches nil {:sync? true})) root))

(defn connect
  "A connection (co.fwoar.moldable.db's) to a branch of the store, or nil where it has no such
  branch. One is kept for each branch, and let go of when the store is closed."
  [store branch]
  (or (get @(:conns store) branch)
      (when (contains? (branches store) branch)
        (let [conn (Conn. (dh/connect (config (:path store) (:id store) branch)) (:schema store))]
          (swap! (:conns store) assoc branch conn)
          conn))))

(defn- forget! [store branch]
  (when-let [conn (get @(:conns store) branch)]
    (a/release conn)
    (swap! (:conns store) dissoc branch)))

(defn close
  "Let go of the store's connections; the store stays."
  [store]
  (run! #(forget! store %) (keys @(:conns store)))
  (dh/release (:raw store)))

(defn- stored [x]
  (cond (instance? Conn x)  @(.-conn ^Conn x)
        (instance? Value x) (.-stored ^Value x)
        :else               x))

(defn commit-id
  "The commit a connection is at, or that a value was read from (a value with more laid over
  it still names the commit it was laid over)."
  [x]
  (dv/commit-id (stored x)))

(defn branch!
  "A new branch `branch` beginning at `from`: a commit id, another branch, or nil for an empty
  one. Nothing is copied."
  [store from branch]
  (dv/branch! (:raw store) (or from root) branch)
  branch)

(defn delete-branch!
  "Take a branch away. Its commits are in the store until the garbage is collected, and
  cannot be reached by its name from now on."
  [store branch]
  (forget! store branch)
  (dv/delete-branch! (:raw store) branch))

(defn at
  "The store as of the commit `id`: a value, or nil when the commit is not (or no longer) kept."
  [store id]
  (when-let [db (dv/commit-as-db (kv store) id)]
    (a/value-of db (:schema store))))

(defn as-of
  "`value` as it was after transaction `tx`, from the history it holds. Read only: `db-with`
  over it fails."
  [^Value value tx]
  (let [past (dh/as-of (.-stored value) tx)]
    (Value. past past (.-schema value))))

(defn commit-of-tx
  "The commit, in the history of commit `from`, that transaction `tx` left: its id, or nil
  when the history does not have it (it is another line's, or collected). Walks back from
  `from`, a commit a step, so `from` is to be near."
  [store from tx]
  (loop [todo [from], seen #{}]
    (when-let [id (first todo)]
      (let [db (when-not (seen id) (dv/commit-as-db (kv store) id))
            at (some-> db :max-tx)]
        (cond
          (nil? db)  (recur (subvec todo 1) (conj seen id))
          (= at tx)  id
          (< at tx)  (recur (subvec todo 1) (conj seen id))
          :else      (recur (into (subvec todo 1) (filter uuid?) (dv/parent-commit-ids db)) (conj seen id)))))))

(defn gc!
  "Collect the store's garbage: what no branch reaches, and every commit made before `before`
  (a Date) but the branches' heads. -> how many stored values were removed. No connection of
  another process should be writing meanwhile."
  [store ^Date before]
  (count (async/<!! (gc/gc-storage! @(:raw store) before))))
