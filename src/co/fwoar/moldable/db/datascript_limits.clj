(ns co.fwoar.moldable.db.datascript-limits
  "The limits on what a query may call (co.fwoar.moldable.graph: query-fns,
  query-aggregates, *granted*), held on datascript's query engine on the JVM: `hold!`,
  which co.fwoar.moldable.graph has run as it loads (through co.fwoar.moldable.db).
  (Datahike's are held by co.fwoar.moldable.db.datahike-limits.)"
  (:require [datascript.built-ins]
            [datascript.core :as datascript]
            [datascript.query]))

;; Datascript decides what a clause may call in three vars, and each is advised
;; (alter-var-root) from here:
;;
;;   datascript.built-ins/query-fns    its table of functions  -> cut to the list
;;   datascript.built-ins/aggregates   its table of aggregates -> cut to the list
;;   datascript.query/resolve-sym      the lookup of any other var -> only what the
;;                                     caller granted for this call

(defn- restrict! [v allowed]
  (when-let [gone (seq (remove (set (keys @v)) allowed))]
    (throw (ex-info (str "datascript no longer provides " (vec gone) " (see co.fwoar.moldable.graph)") {})))
  (alter-var-root v select-keys allowed))

(defn- calls? [q]
  (try (some? (datascript/q q (datascript/empty-db))) (catch Exception _ false)))

(defn hold!
  "Hold datascript's engine, for the whole process, to these functions and aggregates
  and to what `granted` — (fn [sym]) -> a function or nil — gives for a symbol. Throws
  where the limits do not take effect."
  [query-fns query-aggregates granted]
  (restrict! #'datascript.built-ins/query-fns query-fns)
  (restrict! #'datascript.built-ins/aggregates query-aggregates)
  (alter-var-root #'datascript.query/resolve-sym (constantly granted))
  (when (or (calls? '[:find ?x . :in $ :where [(clojure.core/identity 1) ?x]]) ; any var
            (calls? '[:find ?x . :in $ :where [(rand-int 5) ?x]])              ; a built-in left out
            (not (calls? '[:find ?x . :in $ :where [(inc 1) ?x]])))            ; a listed one still works
    (throw (ex-info (str "the limits on what a query may call did not take effect; "
                         "refusing to load (see co.fwoar.moldable.graph)")
                    {}))))
