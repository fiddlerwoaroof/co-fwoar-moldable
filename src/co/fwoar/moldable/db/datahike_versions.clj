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
            [co.fwoar.moldable.db :as db]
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
      {:path path :id id :schema schema :raw (atom (dh/connect cfg)) :conns (atom {})})))

(defn- raw [store] @(:raw store))
(defn- kv [store] (:store @(raw store)))

(defn branches
  "The store's branches (keywords), without the empty one it was made with."
  [store]
  (disj (set (k/get (kv store) :branches nil {:sync? true})) root))

(defn- conn-of
  "The adapter's connection to a branch, made when first asked for and again after the store
  was read again; nil where the store has no such branch."
  ^Conn [store branch]
  (or (get @(:conns store) branch)
      (when (contains? (branches store) branch)
        (let [conn (Conn. (dh/connect (config (:path store) (:id store) branch)) (:schema store))]
          (swap! (:conns store) assoc branch conn)
          conn))))

(defn- gone! [branch]
  (throw (ex-info (str "the store no longer has the branch " (subs (str branch) 1)) {:branch branch})))

;; What is handed out for a branch: it finds the branch's connection when it is used, so it
;; stays good when the store is read again (`refresh!`).
(deftype Branch [store branch]
  clojure.lang.IDeref
  (deref [_] @(or (conn-of store branch) (gone! branch)))
  db/Connection
  (-transact! [_ tx-data] (db/transact! (or (conn-of store branch) (gone! branch)) tx-data)))

(defn connect
  "A connection (co.fwoar.moldable.db's) to a branch of the store, or nil where it has no such
  branch. It reads the branch as the store last read it from the disk (`refresh!`)."
  [store branch]
  (when (conn-of store branch) (Branch. store branch)))

(defn- forget! [store branch]
  (when-let [conn (get @(:conns store) branch)]
    (a/release conn)
    (swap! (:conns store) dissoc branch)))

(defn close
  "Let go of the store's connections; the store stays."
  [store]
  (run! #(forget! store %) (keys @(:conns store)))
  (dh/release (raw store)))

(defn refresh!
  "Read the store again from the disk: a connection keeps its branch's head in memory, and
  another process may have written since. What `connect` handed out goes on from what is
  read. Not while a thread of this process is writing."
  [store]
  (close store)
  (reset! (:raw store) (dh/connect (config (:path store) (:id store) root)))
  store)

(defn- stored [x]
  (cond (instance? Branch x) (.-stored ^Value @x)
        (instance? Conn x)  @(.-conn ^Conn x)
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
  (dv/branch! (raw store) (or from root) branch)
  branch)

(defn delete-branch!
  "Take a branch away. Its commits are in the store until the garbage is collected, and
  cannot be reached by its name from now on."
  [store branch]
  (forget! store branch)
  (dv/delete-branch! (raw store) branch))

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
  another process may be writing meanwhile: what a writer has stored and not yet made its
  branch's head would be taken for garbage. An error of the collection is thrown. `before`
  must not be earlier than a collection before it used: Datahike follows a commit newer
  than the date to its parents, and fails on one that is gone."
  [store ^Date before]
  (let [swept (async/<!! (gc/gc-storage! @(raw store) before))]
    (when (instance? Throwable swept) (throw swept))
    (count swept)))
