(ns co.fwoar.moldable.db.datahike-limits
  "The limits on what a query may call (co.fwoar.moldable.graph: query-fns,
  query-aggregates, *granted*), held on Datahike's query engine as they are on
  datascript's. Loading this namespace applies them to the whole process; whatever
  hands a Datahike db to query text requires it first, and runs its queries in
  `limited`. The library does not depend on Datahike: this namespace loads only where
  Datahike is on the classpath."
  (:require [co.fwoar.moldable.graph :as graph]
            [datahike.query :as dq]
            [datahike.query.resolve :as qr]
            [taoensso.telemere :as tel]))

;; Datahike (0.8) decides what a clause may call in two places:
;;
;;   datahike.query/built-ins            its table of functions, asked first -> exactly query-fns
;;   datahike.query/built-in-aggregates  its aggregates, asked first         -> cut to query-aggregates
;;   datahike.query.resolve/*symbol-resolver*
;;                                       everything else: by default any var by name, all of
;;                                       clojure.core but eval, and any Java method by
;;                                       reflection                          -> only *granted*
;;
;; The resolver is Datahike's own hook for this, and is bound, not patched: every query
;; the adapter runs is `limited`, under a resolver made for the grant in force
;; (`resolver`). Datahike keys its cached plans and results by the resolver, so a grant
;; never meets a plan made under another — a function granted to one reader is never
;; called for another. Its root is that of a resolver that reads *granted* as it is,
;; so a query run around the adapter is limited too. The two tables are asked before any
;; resolver, so they are still cut to what datascript's are (there is no hook for them).
;;
;; Datahike's table lacks some of the listed functions, which it reached through
;; clojure.core or by name (get, keyword, re-pattern, clojure.string/includes? …);
;; those are put into the table from their vars, so a listed name means the same on
;; either engine. Its own entry is kept where it has one (its comparisons order
;; values of different types), except three that are not what they are named for:
;; empty? is bound to `empty`, and max and min to the aggregates, which take a collection.
;;
;; As in co.fwoar.moldable.graph it fails closed: if an upgrade renames one of the
;; vars or calls past them, the probes below throw and this namespace does not load.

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

;; The resolvers of the grants in force lately, a grant (as a value: the same functions
;; under the same names are the same grant) to its resolver. Bounded: a grant not
;; among them is given a new one, which only costs Datahike's caches a miss.
(def ^:private resolvers
  (java.util.Collections/synchronizedMap
   (proxy [java.util.LinkedHashMap] [16 (float 0.75) true]
     (removeEldestEntry [_] (> (.size ^java.util.Map this) 64)))))

(defn resolver
  "The resolver for the grant in force (graph/*granted*): a symbol is a function only
  where the grant names it."
  []
  (let [grant (or graph/*granted* {})]
    (or (.get ^java.util.Map resolvers grant)
        (let [r (fn [sym] (get grant sym))]
          (.put ^java.util.Map resolvers grant r)
          r))))

(defmacro limited
  "Run `body` (a query) under the resolver for the grant in force."
  [& body]
  `(binding [qr/*symbol-resolver* (resolver)] ~@body))

;; Datahike logs an error for every clause it refuses; the probes' refusals are the
;; expected outcome, so they run with its logging raised above errors.
(let [calls? (fn [q & inputs]
               (try (some? (tel/with-min-level :fatal (limited (apply dq/q q inputs))))
                    (catch Exception _ false)))
      bare?  (fn [q & inputs] ; around the adapter: the resolver's root
               (try (some? (tel/with-min-level :fatal (apply dq/q q inputs)))
                    (catch Exception _ false)))]
  (advise! 'datahike.query/built-ins
           (fn [own] (into {} (map (juxt identity #(function-of own %))) graph/query-fns)))
  (advise! 'datahike.query/built-in-aggregates
           (fn [own]
             (when-let [gone (seq (remove (set (keys own)) graph/query-aggregates))]
               (throw (ex-info (str "datahike no longer provides " (vec gone) " (see co.fwoar.moldable.db.datahike-limits)") {})))
             (select-keys own graph/query-aggregates)))
  (advise! 'datahike.query.resolve/*symbol-resolver* (constantly (fn [sym] (get graph/*granted* sym))))
  (when (or (calls? '[:find ?x . :in [?a ...] :where [(clojure.core/identity ?a) ?x]] [1]) ; any var
            (calls? '[:find ?x . :in [?a ...] :where [(vec ?a) ?x]] [[1]])                 ; clojure.core, unnamed
            (calls? '[:find ?x . :in [?a ...] :where [(rand-int ?a) ?x]] [5])              ; a built-in left out
            (calls? '[:find ?x . :in [?a ...] :where [(.toString ?a) ?x]] [1])             ; a method
            (calls? '[:find ?x . :in [?a ...] :where [(.equals ?a 1)]] [1])                ; a method as a predicate
            (calls? '[:find (sample 1 ?a) . :in [?a ...]] [1])                             ; an aggregate left out
            (calls? '[:find (clojure.core/vector ?a) . :in [?a ...]] [1])                  ; a var as an aggregate
            (bare?  '[:find ?x . :in [?a ...] :where [(clojure.core/identity ?a) ?x]] [1]) ; …and around the adapter
            (bare?  '[:find ?x . :in [?a ...] :where [(.toString ?a) ?x]] [1])
            (not (calls? '[:find ?x . :in [?a ...] :where [(inc ?a) ?x]] [1]))             ; a listed one works
            (not (calls? '[:find ?x . :in [?a ...] :where [(clojure.string/includes? ?a "b") ?x]] ["abc"]))
            (not (calls? '[:find (sum ?a) . :in [?a ...]] [1 2]))
            (not (binding [graph/*granted* {'app/twice #(* 2 %)}]                          ; a granted one works
                   (calls? '[:find ?x . :in [?a ...] :where [(app/twice ?a) ?x]] [2])))
            (calls? '[:find ?x . :in [?a ...] :where [(app/twice ?a) ?x]] [2]))            ; …and only under its grant
    (throw (ex-info (str "the limits on what a Datahike query may call did not take effect; "
                         "refusing to load (see co.fwoar.moldable.db.datahike-limits)")
                    {}))))
