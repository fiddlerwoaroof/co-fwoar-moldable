(ns co.fwoar.moldable.meta
  "The moldable UI as part of the graph it is drawn over: its documents, its
  views, its components, its commands and what a component may need are
  entities, so that what there is to build with — and what is built of what —
  can be asked for as anything else is.

    :moldable/ident      what names it: document:browse, view:object-facts,
                         component:table, command:open, capability:page
    :moldable/kind       document | view | component | command | capability
    :moldable/name       its name, as a document or a tag has it
    :moldable/title      a document's or a view's title
    :moldable/doc        what it is for
    :moldable/component-kind  of a component: container, view, text, control, island, behaviour
    :moldable/presents   of a view: the type whose objects it shows
    :moldable/builtin    true of a document or view the application comes with
    :moldable/internal   true of a UI document that is an internal template rather than a destination
    :moldable/uses       of a document or view: the components its layout is made of
    :moldable/needs      of a component: the capabilities it is granted

  `schema` is those attributes, for an application to add to its own; and
  `transaction` what there is, read from the store and the registries, for it
  to build its graph with. What else each entity is written with — so that it is
  one of the application's objects, with a type and a title — is the
  application's (`extra`)."
  (:require [clojure.java.io :as io]
            [co.fwoar.moldable.store :as store]
            [co.fwoar.moldable.ui :as ui]))

(defn schema
  "The attributes, JSON-shaped, in the layer the application builds them in."
  [layer]
  (let [a (fn [doc & {:as more}] (merge {":graph/layer" layer ":graph/doc" doc} more))]
    (array-map
     ":moldable/ident" (a "What names a part of the moldable UI: document:<name>, view:<tag>, component:<tag>, command:<name>, capability:<name>."
                          ":db/unique" ":db.unique/identity")
     ":moldable/kind"  (a "What a part of the moldable UI is: document, view, component, command or capability.")
     ":moldable/name"  (a "Its name: a document's, or a tag.")
     ":moldable/title" (a "A UI document's or a view's title.")
     ":moldable/doc"   (a "What it is for.")
     ":moldable/component-kind" (a "Of a component: container, view, text, control, island or behaviour.")
     ":moldable/presents" (a "Of a view: the type whose objects it shows.")
     ":moldable/builtin"  (a "true of a document or a view the application comes with, where it has not made its own.")
     ":moldable/internal" (a "true of a UI document that is an internal template or view host rather than a standalone destination.")
     ":moldable/uses"  (a "Of a document or a view: the components its layout is made of."
                          ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many")
     ":moldable/needs" (a "Of a component: the capabilities it is granted."
                          ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many"))))

(def kinds "The kinds of thing described." ["document" "view" "component" "command" "capability"])

(defn- tags-in
  "The component tags a layout is made of (a node is [tag props? child ...])."
  [layout]
  (distinct (for [node (tree-seq sequential? seq layout)
                  :when (and (vector? node) (keyword? (first node)) (not (#{:prop :children :state} (first node))))]
              (first node))))

(defn transaction
  "What the moldable UI is made of, as transaction data (JSON-shaped: string
  keys, in a stable order; entities first, then what refers to them, since a
  reference resolves only to an entity already there). `extra` is (fn [ident
  kind title]) -> [[attr value] ...], what the application adds to each."
  ([] (transaction (constantly nil)))
  ([extra]
   (let [{:keys [components]} (store/library)
         ident   (fn [kind n] (str kind ":" n))
         entity  (fn [kind n title & kvs]
                   (apply array-map ":moldable/ident" (ident kind n) ":moldable/kind" kind ":moldable/name" n
                          (concat (mapcat identity (extra (ident kind n) kind (or title n)))
                                  (mapcat (fn [[k v]] (when (and (some? v) (not= "" v)) [k v])) (partition 2 kvs)))))
         code    (sort-by key @ui/registry)
         views   (sort-by key components)
         known   (into (set (map key code)) (map key views))
         of-tag  (fn [tag] (ident (if (contains? components tag) "view" "component") (name tag)))
         uses    (fn [layout] (vec (for [t (tags-in layout) :when (known t)] [":moldable/ident" (of-tag t)])))
         docs    (for [n (store/names)
                       :let [d (try (ui/parse (store/source n)) (catch Exception _ nil))]
                       :when (map? d)]
                   [n d])
         builtin (set (map #(get % "name") (filter #(get % "builtin") (store/listing))))]
     (vec
      (concat
       (for [[need {:keys [doc]}] (sort-by key @ui/capabilities)]
         (entity "capability" (name need) nil ":moldable/doc" doc))
       ;; (the command table is JSON-shaped: string keys)
       (for [[cmd spec] (sort-by key (get (ui/table {}) "commands"))]
         (entity "command" (str cmd) nil ":moldable/doc" (get spec "doc")))
       (for [[tag {:keys [kind doc]}] code]
         (entity "component" (name tag) nil ":moldable/component-kind" (name kind) ":moldable/doc" doc))
       (for [[tag {:keys [doc title presents]}] views]
         (entity "view" (name tag) title ":moldable/title" title ":moldable/doc" doc
                 ":moldable/presents" (when presents (name presents))
                 ":moldable/builtin" (when-not (.isFile (io/file ((:dir @store/config)) "components" (str (name tag) ".edn"))) true)))
       (for [[n d] docs]
         (entity "document" n (when (string? (:ui/title d)) (:ui/title d))
                 ":moldable/title" (when (string? (:ui/title d)) (:ui/title d))
                 ":moldable/doc" (when (string? (:ui/doc d)) (:ui/doc d))
                 ":moldable/builtin" (when (builtin n) true)
                 ":moldable/internal" (when (:ui/internal d) true)))
       ;; then the edges
       (for [[tag {:keys [needs]}] code :when (seq needs)]
         (array-map ":moldable/ident" (ident "component" (name tag))
                    ":moldable/needs" (vec (for [n (sort needs)] [":moldable/ident" (ident "capability" (name n))]))))
       (for [[tag {:keys [layout]}] views :let [u (uses layout)] :when (seq u)]
         (array-map ":moldable/ident" (ident "view" (name tag)) ":moldable/uses" u))
       (for [[n d] docs :let [u (uses (:ui/layout d))] :when (seq u)]
         (array-map ":moldable/ident" (ident "document" n) ":moldable/uses" u)))))))
