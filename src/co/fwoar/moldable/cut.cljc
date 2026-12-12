(ns co.fwoar.moldable.cut
  "What one drawing read, as data: the part of a graph a drawing was made from, so
  that the same drawing can be made again somewhere the graph is not.

  A drawing is a pure function of a document, a library, a state, a graph and what
  its capabilities answer (co.fwoar.moldable.ui). Of the graph it asks three kinds
  of thing — a query, an entity, a stretch of an index — and of a capability one:
  a call. `recording` gives a graph and capabilities that answer as the real ones do
  and keep what was asked; `data` is what they kept:

    \"snapshot\"  the datoms that were read, as a snapshot is written ({\"db\" …
                \"built\"}: datascript's serializable form) — an entity asked for has
                all its own attributes, an index what was read of it. (What a
                snapshot holds besides its graph — its schema — is not read through
                the engine and is not here: whoever carries the data carries it.)
    \"answers\"   every query that was run, with what it gave (EDN text:
                {[query inputs] result}, the graph among the inputs written `$`)
    \"calls\"     every capability called, with what it answered (EDN text:
                {[capability arguments] answer})
    \"given\"     the capabilities there were to call, by name

  `replay` makes of that a snapshot and capabilities that answer from it: a query
  is answered by what the whole graph gave (never run over the part), an entity
  and an index from the datoms, a call from what was answered. A drawing made over
  them is the drawing that was recorded — the same code, the same answers — and
  **asks nothing that was not asked then**: a query or a call that is not in the
  data is an error, said where its answer would be, never a different answer.

  What is kept is what the engine was asked through co.fwoar.moldable.db. A read
  that goes around it is not kept: an entity reached by walking from another (the
  attribute of an entity an attribute points at) is only there if it was asked for
  itself. Nothing in the framework reads that way.

  Recording is the JVM's (the server has the graph); replaying is portable."
  (:require [clojure.edn :as edn]
            [co.fwoar.moldable.db :as d]))

(def ^:private graph-mark "What stands for the graph among a query's inputs." '$graph)

(def ^:private threw "Under this, in place of an answer: what a query that failed said." :co.fwoar.moldable.cut/threw)

(defn- answer-key
  "What a query's answer is kept under: the query and its inputs, the graph among
  them named and not held."
  [query inputs graph?]
  [query (mapv #(if (graph? %) graph-mark %) inputs)])

#?(:clj
   (defn- datom-of [dt] [(:e dt) (:a dt) (:v dt) (:tx dt)]))

#?(:clj
   (deftype Recording [inner log]
     clojure.lang.ILookup
     (valAt [this k] (.valAt this k nil))
     (valAt [_ k not-found] (get inner k not-found))
     d/Database
     (-q [this query inputs]
       (let [k   (answer-key query inputs #(identical? this %))
             res (try (apply d/q query (map #(if (identical? this %) inner %) inputs))
                      (catch Exception e
                        ;; a query that fails is drawn as why: that is its answer
                        (swap! log assoc-in [:answers k] {threw (or (ex-message e) (str e))})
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
         found))))

#?(:clj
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
                               f)]))})))

#?(:clj
   (defn- written
     "Data as EDN text, or nil where it would not read back as what it is (a function,
     an object of the JVM): such a drawing cannot be carried as data."
     [x]
     (let [text (binding [*print-length* nil *print-level* nil *print-namespace-maps* false
                          *print-meta* false *print-readably* true]
                  (pr-str x))]
       (when (try (= x (edn/read-string text)) (catch Exception _ false))
         text))))

#?(:clj
   (defn- plain-answer
     "A query's result as Clojure data: datascript answers a relation with a Java set."
     [res]
     (cond
       (instance? java.util.Set res)  (into #{} (map plain-answer) res)
       (instance? java.util.List res) (mapv plain-answer res)
       (and (some? res) (.isArray (class res))) (mapv plain-answer res)
       :else res)))

#?(:clj
   (defn data
     "What a recording kept (`recording`'s result, once the drawing is made) ->
     {\"snapshot\" \"answers\" \"calls\" \"given\"} (see the namespace), or {\"problem\"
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
          "given"    (vec (sort (for [[k f] given :when (fn? f)] (subs (str k) 1))))}))))

(defn- absent [what]
  (throw (ex-info (str "this view's data has no answer to " what) {:co.fwoar.moldable/absent true})))

(defn replay
  "From `data`'s parts as read — `db` a database value (the snapshot's, loaded),
  `answers` and `calls` EDN text, `given` the capabilities' names -> {:db (the value,
  answering queries from the answers) :given {name (fn …)}}: what the drawing that
  was recorded is made over again."
  [{:keys [db answers calls given]}]
  (let [answers (edn/read-string answers)
        calls   (edn/read-string calls)
        db      (d/answering db (fn [query inputs]
                                  (let [k (answer-key query inputs d/answering?)]
                                    (if (contains? answers k)
                                      (let [res (get answers k)]
                                        (if (and (map? res) (contains? res threw))
                                          (throw (ex-info (get res threw) {}))
                                          res))
                                      (absent "a query")))))]
    {:db    db
     :given (into {}
                  (for [n given :let [k (keyword n)]]
                    [k (fn [& args]
                         (let [call [k (vec args)]]
                           (if (contains? calls call)
                             (get calls call)
                             (absent (str "the capability " n)))))]))}))
