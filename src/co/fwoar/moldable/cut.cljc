(ns co.fwoar.moldable.cut
  "What one drawing read, as data: the part of a graph a drawing was made from, so
  that the same drawing can be made again somewhere the graph is not.

  A drawing is a pure function of a document, a library, a state, a graph and what
  its capabilities answer (co.fwoar.moldable.ui). Of the graph it asks three kinds
  of thing — a query, an entity, a stretch of an index — and of a capability one:
  a call. `recording` (co.fwoar.moldable.recording) gives a graph and capabilities that
  answer as the real ones do and keep what was asked; its `data` is what they kept:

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

  Recording is the JVM's, which has the graph (co.fwoar.moldable.recording); here is
  what the two share, and the replaying, which is portable."
  (:require [clojure.edn :as edn]
            [co.fwoar.moldable.db :as d]))

(def ^:private graph-mark "What stands for the graph among a query's inputs." '$graph)

(def threw "Under this, in place of an answer: what a query that failed said." :co.fwoar.moldable.cut/threw)

(defn answer-key
  "What a query's answer is kept under: the query and its inputs, the graph among
  them named and not held."
  [query inputs graph?]
  [query (mapv #(if (graph? %) graph-mark %) inputs)])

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
