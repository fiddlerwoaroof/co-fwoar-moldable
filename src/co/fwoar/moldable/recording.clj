(ns co.fwoar.moldable.recording
  "Keeping what one drawing read, where the graph is: the recording half of
  co.fwoar.moldable.cut, which says what is kept and why, and whose `replay` makes the
  drawing again from it on any side.

    (let [rec (recording snapshot given)]
      … draw over (:snapshot rec) and (:given rec) …
      (data rec))"
  (:require [clojure.edn :as edn]
            [co.fwoar.moldable.cut :as cut]
            [co.fwoar.moldable.db :as d]))

(defn- datom-of [dt] [(:e dt) (:a dt) (:v dt) (:tx dt)])

(deftype Recording [inner log]
  clojure.lang.ILookup
  (valAt [this k] (.valAt this k nil))
  (valAt [_ k not-found] (get inner k not-found))
  d/Database
  (-q [this query inputs]
    (let [k   (cut/answer-key query inputs #(identical? this %))
          res (try (apply d/q query (map #(if (identical? this %) inner %) inputs))
                   (catch Exception e
                     ;; a query that fails is drawn as why: that is its answer
                     (swap! log assoc-in [:answers k] {cut/threw (or (ex-message e) (str e))})
                     (throw e)))]
      (swap! log assoc-in [:answers k] res)
      res))
  (-pull [_ pattern eid]
    (when-let [e (d/entid inner eid)]
      (swap! log update :datoms into (map datom-of) (d/datoms inner :eavt e)))
    (d/pull inner pattern eid))
  (-entity [_ eid]
    (when-let [e (d/entid inner eid)]
      (swap! log update :datoms into (map datom-of) (d/datoms inner :eavt e)))
    (d/entity inner eid))
  (-entid [_ eid]
    (let [e (d/entid inner eid)]
      ;; found by a lookup ref: the datom that names it is what was read
      (when (and e (sequential? eid))
        (swap! log update :datoms into (map datom-of) (d/datoms inner :eavt e (first eid))))
      e))
  (-with [_ _] (throw (ex-info "a graph being recorded is read, not changed" {})))
  (-datoms [_ index components]
    (let [found (vec (apply d/datoms inner index components))]
      (swap! log update :datoms into (map datom-of) found)
      found)))

(defn recording
  "A graph snapshot and capabilities (`given`: {name (fn …)}) that answer as these
  do and keep what they were asked -> {:snapshot :given :log}; `data` reads the
  log once the drawing is made."
  [snapshot given]
  (let [log (atom {:answers {} :datoms #{} :calls {}})]
    {:log      log
     :snapshot (assoc snapshot :db (Recording. (:db snapshot) log))
     :given    (into {}
                     (for [[k f] given]
                       [k (if (fn? f)
                            (fn [& args]
                              (let [v (apply f args)]
                                (swap! log assoc-in [:calls [k (vec args)]] v)
                                v))
                            f)]))}))

(defn- written
  "Data as EDN text, or nil where it would not read back as what it is (a function,
  an object of the JVM): such a drawing cannot be carried as data."
  [x]
  (let [text (binding [*print-length* nil *print-level* nil *print-namespace-maps* false
                       *print-meta* false *print-readably* true]
               (pr-str x))]
    (when (try (= x (edn/read-string text)) (catch Exception _ false))
      text)))

(defn- plain-answer
  "A query's result as Clojure data: datascript answers a relation with a Java set."
  [res]
  (cond
    (instance? java.util.Set res)  (into #{} (map plain-answer) res)
    (instance? java.util.List res) (mapv plain-answer res)
    (and (some? res) (.isArray (class res))) (mapv plain-answer res)
    :else res))

(defn data
  "What a recording kept (`recording`'s result, once the drawing is made) ->
  {\"snapshot\" \"answers\" \"calls\" \"given\"} (co.fwoar.moldable.cut), or {\"problem\"
  text} where something read is not data."
  [{:keys [log snapshot given]}]
  (let [{:keys [answers datoms calls]} @log
        inner   (.-inner ^Recording (:db snapshot))
        answers (written (into {} (for [[k v] answers] [k (plain-answer v)])))
        calls   (written calls)]
    (cond
      (nil? answers) {"problem" "a query here was given, or gave, what is not data"}
      (nil? calls)   {"problem" "a capability here was asked with, or answered, what is not data"}
      :else
      {"snapshot" {"db"    (d/serializable
                            (d/from-datoms (for [[e a v tx] datoms] {:e e :a a :v v :tx tx})
                                           (:schema inner)))
                   "built" (:built snapshot)}
       "answers"  answers
       "calls"    calls
       "given"    (vec (sort (for [[k f] given :when (fn? f)] (subs (str k) 1))))})))
