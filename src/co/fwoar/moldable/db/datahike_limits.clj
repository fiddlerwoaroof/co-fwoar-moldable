(ns co.fwoar.moldable.db.datahike-limits
  "The limits on what a query may call (co.fwoar.moldable.graph: query-fns,
  query-aggregates, *granted*), held on Datahike's query engine as they are on
  datascript's. Loading this namespace applies them to the whole process; whatever
  hands a Datahike db to query text requires it first. The library does not depend
  on Datahike: this namespace loads only where Datahike is on the classpath."
  (:require [co.fwoar.moldable.graph :as graph]
            [datahike.query :as dq]
            [taoensso.timbre :as log]))

;; Embedded Datahike decides what a clause may call in five vars, where datascript
;; has three. Left alone, a :where can call any public function of clojure.core but
;; eval, any var named with its namespace, and any Java method of a bound value:
;;
;;   datahike.query/built-ins            its table of functions -> exactly query-fns
;;   datahike.query/clj-core-built-ins   all of clojure.core    -> nothing
;;   datahike.query/built-in-aggregates  its aggregates         -> cut to query-aggregates
;;   datahike.query/resolve-sym          any var by name        -> only *granted*
;;   datahike.query/resolve-method       (.method ?x) by reflection -> nothing
;;
;; Datahike's table lacks some of the listed functions, which it reached through
;; clojure.core or by name (get, keyword, re-pattern, clojure.string/includes? …);
;; those are put into the table from their vars, so a listed name means the same on
;; either engine. Its own entry is kept where it has one (its comparisons order
;; values of different types), except three that are not what they are named for:
;; empty? is bound to `empty`, and max and min to the aggregates, which take a collection.
;;
;; As in co.fwoar.moldable.graph it fails closed: if an upgrade renames one of the
;; vars or links the calls directly, the probes below throw and this namespace
;; does not load.

(defn- function-of
  "The function a listed name stands for: Datahike's own, or the var's."
  [own sym]
  (or (when-not ('#{empty? max min} sym) (get own sym))
      (some-> (if (namespace sym) (resolve sym) (ns-resolve 'clojure.core sym)) deref)
      (throw (ex-info (str "no function for " sym " in a Datahike query (see co.fwoar.moldable.db.datahike-limits)") {}))))

(defn- advise!
  "Replaces the root of the var named, which must exist."
  [sym f]
  (if-let [v (resolve sym)]
    (alter-var-root v f)
    (throw (ex-info (str "datahike no longer has " sym " (see co.fwoar.moldable.db.datahike-limits)") {}))))

;; Datahike logs an error for every clause it refuses; the probes' refusals are the
;; expected outcome, so they run with its logging raised above errors.
(let [calls? (fn [q & inputs]
               (try (some? (log/with-min-level :fatal (apply dq/q q inputs)))
                    (catch Exception _ false)))]
  (advise! 'datahike.query/built-ins
           (fn [own] (into {} (map (juxt identity #(function-of own %))) graph/query-fns)))
  (advise! 'datahike.query/clj-core-built-ins (constantly {}))
  (advise! 'datahike.query/built-in-aggregates
           (fn [own]
             (when-let [gone (seq (remove (set (keys own)) graph/query-aggregates))]
               (throw (ex-info (str "datahike no longer provides " (vec gone) " (see co.fwoar.moldable.db.datahike-limits)") {})))
             (select-keys own graph/query-aggregates)))
  (advise! 'datahike.query/resolve-sym (constantly (fn [sym] (get graph/*granted* sym))))
  (advise! 'datahike.query/resolve-method (constantly (fn [_] nil)))
  (when (or (calls? '[:find ?x . :in [?a ...] :where [(clojure.core/identity ?a) ?x]] [1]) ; any var
            (calls? '[:find ?x . :in [?a ...] :where [(vec ?a) ?x]] [[1]])                 ; clojure.core, unnamed
            (calls? '[:find ?x . :in [?a ...] :where [(rand-int ?a) ?x]] [5])              ; a built-in left out
            (calls? '[:find ?x . :in [?a ...] :where [(.toString ?a) ?x]] [1])             ; a method
            (calls? '[:find ?x . :in [?a ...] :where [(.equals ?a 1)]] [1])                ; a method as a predicate
            (calls? '[:find (sample 1 ?a) . :in [?a ...]] [1])                             ; an aggregate left out
            (calls? '[:find (clojure.core/vector ?a) . :in [?a ...]] [1])                  ; a var as an aggregate
            (not (calls? '[:find ?x . :in [?a ...] :where [(inc ?a) ?x]] [1]))             ; a listed one works
            (not (calls? '[:find ?x . :in [?a ...] :where [(clojure.string/includes? ?a "b") ?x]] ["abc"]))
            (not (calls? '[:find (sum ?a) . :in [?a ...]] [1 2]))
            (not (binding [graph/*granted* {'app/twice #(* 2 %)}]                          ; a granted one works
                   (calls? '[:find ?x . :in [?a ...] :where [(app/twice ?a) ?x]] [2]))))
    (throw (ex-info (str "the limits on what a Datahike query may call did not take effect; "
                         "refusing to load (see co.fwoar.moldable.db.datahike-limits)")
                    {}))))
