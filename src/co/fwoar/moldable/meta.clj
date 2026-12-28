(ns co.fwoar.moldable.meta
  "The moldable UI as part of the graph it is drawn over: its documents, its
  views, its components, its commands and what a component may need are
  entities, so that what there is to build with — and what is built of what —
  can be asked for as anything else is.

    :moldable/ident      what names it: document:browse, view:object-facts,
                         component:table, command:open, capability:page; a
                         view's own command is command:<view>.<name>
    :moldable/kind       document | view | component | command | capability
    :moldable/name       its name, as a document or a tag has it
    :moldable/title      a document's or a view's title
    :moldable/doc        what it is for
    :moldable/component-kind  of a component: container, view, text, control, island, behaviour
    :moldable/presents   of a view: the type whose objects it shows
    :moldable/edits      of a view: the kind of value it edits
    :moldable/builtin    true of a document or view the application comes with
    :moldable/internal   true of a UI document that is an internal template rather than a destination
    :moldable/uses       of a document or view: the components its layout is made of
    :moldable/exemplifies  of a document: the components and views it is an example of
    :moldable/address    of a document: the address it is shown at, by the route table
    :moldable/required   of a view or component: the props it must be given
    :moldable/needs      of a component: the capabilities it is granted
    :moldable/command    of a view: the commands of its own (its :commands)
    :moldable/draft      a change a device made that the server did not take, kept in
                         its outbox: the write's id. Not part of the UI and never in a
                         store — laid over the graph a device draws
                         (co.fwoar.moldable.outbox/lay), for the commands that need one

  `schema` is those attributes, for an application to add to its own; and
  `transaction` what there is, read from the store and the registries, for it
  to build its graph with. What else each entity is written with — so that it is
  one of the application's objects, with a type and a title — is the
  application's (`extra`)."
  (:require [clojure.java.io :as io]
            [co.fwoar.moldable.routes :as routes]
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
     ":moldable/edits" (a "Of a view: the kind of value it edits, wherever one of that kind is edited or asked for.")
     ":moldable/builtin"  (a "true of a document or a view the application comes with, where it has not made its own.")
     ":moldable/internal" (a "true of a UI document that is an internal template or view host rather than a standalone destination.")
     ":moldable/uses"  (a "Of a document or a view: the components its layout is made of."
                          ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many")
     ":moldable/needs" (a "Of a component: the capabilities it is granted."
                          ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many")
     ":moldable/exemplifies" (a "Of a document: the components and views it is an example of (its :ui/exemplifies)."
                                ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many")
     ":moldable/command" (a "Of a view: a command of its own, run only from inside it (command:<view>.<name>)."
                            ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many")
     ":moldable/address" (a "Of a document: the address it is shown at, by the frame's route table.")
     ":moldable/required" (a "Of a view or component: a prop it must be given."
                             ":db/cardinality" ":db.cardinality/many")
     ":moldable/when"  (a "Of a view: the Datalog predicate query saying when it applies.")
     ":moldable/prop"  (a "Of a view or component: a prop it accepts."
                          ":db/cardinality" ":db.cardinality/many")
     ":moldable/provides" (a "Of a component: a live relation it provides."
                              ":db/cardinality" ":db.cardinality/many")
     ":moldable/slot"  (a "Of a document: a slot of its initial state."
                          ":db/cardinality" ":db.cardinality/many")
     ":moldable/source" (a "Of a document or a view: a data source it defines."
                           ":db/cardinality" ":db.cardinality/many")
     ":moldable/arg"   (a "Of a command: a parameter (name:type) it asks for."
                          ":db/cardinality" ":db.cardinality/many")
     ":moldable/effect" (a "Of a command: an effect it performs."
                           ":db/cardinality" ":db.cardinality/many")
     ":moldable/translator" (a "Of a document or command: a translator binding (from gesture -> command)."
                               ":db/cardinality" ":db.cardinality/many")
     ":moldable/draft" (a "A change a device made that the server did not take, kept in its outbox as a draft: the write's id. Laid over the graph that device draws, never written to a store."))))

(def kinds "The kinds of thing described." ["document" "view" "component" "command" "capability"])

(defn- tags-in
  "The component tags a layout is made of (a node is [tag props? child ...])."
  [layout]
  (distinct (for [node (tree-seq sequential? seq layout)
                  :when (and (vector? node) (keyword? (first node)) (not (#{:prop :children :state} (first node))))]
              (first node))))

(defn- format-translator
  "A UI or global translator entry as a human-readable binding string."
  [{:keys [from to gesture command] :as t}]
  (let [f    (or from (get t "from"))
        to-t (or to (get t "to"))
        g    (or gesture (get t "gesture"))
        c    (or command (get t "command"))]
    (if c
      (str (some-> f name) " " (some-> g name) " -> " (pr-str c))
      (str (some-> f name) " -> " (some-> to-t name)))))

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
                                  (mapcat (fn [[k v]]
                                            (when (and (some? v) (not= "" v) (or (not (coll? v)) (seq v)))
                                              [k v]))
                                          (partition 2 kvs)))))
         code    (sort-by key @ui/registry)
         views   (sort-by key components)
         known   (into (set (map key code)) (map key views))
         of-tag  (fn [tag] (ident (if (contains? components tag) "view" "component") (name tag)))
         uses    (fn [layout] (vec (for [t (tags-in layout) :when (known t)] [":moldable/ident" (of-tag t)])))
         required (fn [props] (vec (sort (for [[k p] props :when (:required p)] (name k)))))
         ;; where a document is shown: what the frame's route table says of show-ui
         table   (store/routes)
         address (fn [n] (when table (:path (routes/path-for table "show-ui" {"name" n}))))
         docs    (for [n (store/names)
                       :let [d (try (ui/parse (store/source n)) (catch Exception _ nil))]
                       :when (map? d)]
                   [n d])
         builtin (set (map #(get % "name") (filter #(get % "builtin") (store/listing))))
         ;; the commands every UI has — with those of the frame's tables a UI shown
         ;; in its main column inherits — and those of the views that have their own
         ;; (named <view>.<name>, their translators marked with the view)
         tbl     (ui/table (ui/in-frame {} (store/frame-document)) nil components)
         trs     (get tbl "translators")
         cmds    (get tbl "commands")]
     (vec
      (concat
       (for [[need {:keys [doc]}] (sort-by key @ui/capabilities)]
         (entity "capability" (name need) nil ":moldable/doc" doc))
       ;; (the command table is JSON-shaped: string keys)
       (for [[cmd spec] (sort-by key cmds)
             :let [args (vec (for [[a t] (get spec "args")] (str (name a) ":" (name t))))
                   fxs  (vec (distinct (for [[fx & _] (get spec "do")] (name fx))))
                   ctrs (vec (for [t trs :when (= (str cmd) (str (first (get t "command"))))]
                               (format-translator t)))]]
         (entity "command" (str cmd) nil
                 ":moldable/doc" (get spec "doc")
                 ":moldable/arg" args
                 ":moldable/effect" fxs
                 ":moldable/translator" ctrs))
       (for [[tag {:keys [kind doc props provides]}] code]
         (entity "component" (name tag) nil
                 ":moldable/component-kind" (name kind)
                 ":moldable/doc" doc
                 ":moldable/prop" (vec (map name (sort (keys props))))
                 ":moldable/required" (required props)
                 ":moldable/provides" (vec (map name (sort (keys provides))))))
       (for [[tag {when-q :when :keys [doc title presents props sources edits]}] views]
         (entity "view" (name tag) title
                 ":moldable/title" title
                 ":moldable/doc" doc
                 ":moldable/presents" (when presents (name presents))
                 ":moldable/edits" (when (string? edits) edits)
                 ":moldable/when" (when when-q (pr-str when-q))
                 ":moldable/prop" (vec (map name (sort (keys props))))
                 ":moldable/required" (required props)
                 ":moldable/source" (vec (map name (sort (keys sources))))
                 ;; what can be done inside it: its own translators
                 ":moldable/translator" (vec (for [t trs :when (= (name tag) (get t "view"))]
                                               (format-translator t)))
                 ":moldable/builtin" (when-not (.isFile (io/file ((:dir @store/config)) "components" (str (name tag) ".edn"))) true)))
       (for [[n d] docs]
         (entity "document" n (when (string? (:ui/title d)) (:ui/title d))
                 ":moldable/title" (when (string? (:ui/title d)) (:ui/title d))
                 ":moldable/doc" (when (string? (:ui/doc d)) (:ui/doc d))
                 ":moldable/address" (address n)
                 ":moldable/slot" (vec (map name (sort (keys (:ui/state d)))))
                 ":moldable/source" (vec (map name (sort (keys (:ui/sources d)))))
                 ":moldable/translator" (vec (map format-translator (:ui/translators d)))
                 ":moldable/builtin" (when (builtin n) true)
                 ":moldable/internal" (when (:ui/internal d) true)))
       ;; then the edges
       (for [[tag {:keys [needs]}] code :when (seq needs)]
         (array-map ":moldable/ident" (ident "component" (name tag))
                    ":moldable/needs" (vec (for [n (sort needs)] [":moldable/ident" (ident "capability" (name n))]))))
       (for [[tag {:keys [layout]}] views :let [u (uses layout)] :when (seq u)]
         (array-map ":moldable/ident" (ident "view" (name tag)) ":moldable/uses" u))
       (for [[n d] docs :let [u (uses (:ui/layout d))] :when (seq u)]
         (array-map ":moldable/ident" (ident "document" n) ":moldable/uses" u))
       ;; a view's own commands (in the table they are marked with their view)
       (for [[tag _] views
             :let [own (vec (for [[cmd spec] (sort-by key cmds) :when (= (name tag) (get spec "view"))]
                              [":moldable/ident" (ident "command" (str cmd))]))]
             :when (seq own)]
         (array-map ":moldable/ident" (ident "view" (name tag)) ":moldable/command" own))
       ;; what a document says it is an example of (:ui/exemplifies)
       (for [[n d] docs
             :let [x (vec (for [t (:ui/exemplifies d) :when (and (keyword? t) (known t))]
                            [":moldable/ident" (of-tag t)]))]
             :when (seq x)]
         (array-map ":moldable/ident" (ident "document" n) ":moldable/exemplifies" x)))))))
