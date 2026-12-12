;; (the graph functions of what was wiki.graph.api)
(ns co.fwoar.moldable.api
  "The graph functions a client asks for by name (GET <api>/graph?fn=NAME&args=[...])
  over a snapshot {:db :schema …}: running a query, shaping its result, drawing
  it in a view, describing entities. Portable: a server answers with it, and so
  can anything else that holds a snapshot.

  Results are JSON-ready: a namespaced keyword is \":ns/name\" wherever it
  appears, a plain keyword used as a map key is its name, sets and seqs are
  vectors."
  (:require [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.views :as views]
            [co.fwoar.moldable.db :as d]))

(defn ->json
  "Clojure data -> JSON-ready data, spelled as wiki.graph.interop/->js spells it."
  [x]
  (cond
    (keyword? x) (str x)
    (symbol? x)  (str x)
    (map? x)     (into {} (for [[k v] x]
                            [(if (and (keyword? k) (nil? (namespace k))) (name k) (str k))
                             (->json v)]))
    (coll? x)    (mapv ->json x)
    :else        x))

(defn- info->json [info]
  (when info
    {"shape"   (name (:shape info))
     "keys"    (->json (:keys info))
     "columns" (mapv (fn [c] {"name"      (:name c)
                              "entity"    (:entity c)
                              "maybe"     (:maybe c)
                              "maybeAttr" (->json (:maybe-attr c))
                              "pull"      (->json (:pull c))})
                     (:columns info))}))

(defn graph-call
  "Run one of the graph functions -> a JSON-ready result.
    q src & inputs       the raw query result
    execute src inputs   {info rows} (a shaped result)
    cells src inputs     {columns rows}: the result as data for a port, an entity
                         as its presentation (co.fwoar.moldable.views/data-cells)
    pull eid             every attribute of an entity
    describe [eid ...]   {eid {eid ref title ns exists}}
    queryInputs src      the :in clause as strings
    render src inputs view opts
                         {html status rows}: the result drawn in a view
                         (co.fwoar.moldable.views/render; opts: sort desc types
                         height focus (a ref) labels distance, page (a ref:
                         binds `$ ?page` and focuses it)); also the inputs used
                         and the explorer address
    options src inputs opts
                         what a field that completes to the query's result
                         offers for what is typed in it (opts: text, limit) ->
                         {options [{value text} ...] total}: those that fit
                         (co.fwoar.moldable.interact/matching-options), at most
                         `limit` of them, and how many fit. With opts' resolve,
                         also {value}: the one option the text names — by its
                         value, else by what exactly one is called — among
                         all of them, or null
  `grant` is what a query may call beyond datascript's built-ins
  (co.fwoar.moldable.graph/*granted*). `more` is the application's own
  functions: {name (fn [snapshot args])}, asked first. An unknown function
  throws ex-info with :status 400."
  ([snapshot fname args grant] (graph-call snapshot fname args grant nil))
  ([{:keys [db schema] :as snapshot} fname args grant more]
   (binding [g/*granted* (merge g/*granted* grant)]
     (if-let [f (get more fname)]
       (f snapshot args)
       (case fname
         "q"           (->json (apply g/run-query db (first args) (rest args)))
         "execute"     (let [{:keys [info rows]} (g/execute db (first args) (or (second args) []))]
                         {"info" (info->json info) "rows" (->json rows)})
         "cells"       (let [{:keys [columns rows]} (views/data-cells snapshot (first args) (or (second args) []))]
                         {"columns" columns "rows" rows})
         "pull"        (let [sensitive (into (set (when db (d/q '[:find [?a ...] :where [?s :attr/sensitive true] [?s :attr/ident ?a]] db)))
                                             (for [[a spec] schema :when (true? (get spec ":graph/sensitive"))] (g/kw a)))]
                         (->json (when-let [m (d/pull db '[*] (first args))]
                                   (apply dissoc m sensitive))))
         "describe"    (into {} (for [eid (distinct (first args)) :when (integer? eid)]
                                  [(str eid) (->json (g/describe db eid))]))
         "options"     (let [[src inputs opts] args
                             all   (views/options snapshot src (or inputs []))
                             text  (str (get opts "text" ""))
                             found (interact/matching-options all text)
                             limit (let [n (get opts "limit")]
                                     (if (and (number? n) (pos? n)) (min (long n) 500) interact/completion-limit))]
                         (cond-> {"options" (vec (take limit found)) "total" (count found)}
                           (get opts "resolve") (assoc "value" (interact/resolve-option all text))))
         "queryInputs" (g/query-inputs (first args))
         "render"      (let [[src inputs view opts] args
                             ;; a page's block: `$ ?page` bound to it, the page in focus
                             page   (get opts "page")
                             inputs (if (seq inputs) inputs (views/page-inputs src page))
                             focus  (some->> (or (get opts "focus") page) (g/entid db))
                             {:keys [html status rows]}
                             (views/render snapshot src inputs view
                                           {:sort     (get opts "sort")
                                            :types    (get opts "types")
                                            :desc     (get opts "desc")
                                            ;; the next rows of a long table, as it is scrolled
                                            :offset   (get opts "offset")
                                            :headings (get opts "headings")
                                            :height   (get opts "height")
                                            :focus    focus
                                            :labels   (get opts "labels")
                                            :distance (get opts "distance")})]
                         {"html" html "status" status "rows" rows "inputs" inputs
                          "explorer" (views/explorer-href src inputs (or (some #{view} views/views) "table"))})
         (throw (ex-info (str "unknown graph function: " fname) {:status 400})))))))
