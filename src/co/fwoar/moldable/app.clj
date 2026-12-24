(ns co.fwoar.moldable.app
  "The framework as an application by itself: a project directory, and a handler
  that serves it.

    <project>/ui/<name>.edn, ui/components/<tag>.edn   its UIs (co.fwoar.moldable.store)
    <project>/ui/shell.edn          its frame — the routes, the place a UI is shown —
                                    when it has made one (else the framework's)
    <project>/graph/schema.json     its attributes (else the framework's few); /ui/schema edits it
    <project>/graph/base/*.json     transactions taken as they are, in name order
    <project>/graph/authored/*.json transactions that are validated, in name order; /ui/facts
                                    adds one for each fact asserted or retracted
    <project>/data/<file>           data to import, kept as it was given: a CSV or JSON file.
                                    Putting a newer file in its place brings the graph up to date
    <project>/graph/imports/*.json  how each file's rows become objects (co.fwoar.moldable.import)
    <project>/plugins/<name>.clj|.cljs|.cljc   its plugins: server, browser, both
                                    (co.fwoar.moldable.plugin)

  An empty directory is a project: its page opens in the designer
  (co.fwoar.moldable.boot). `handler` is a function of a request map (:request-method
  :uri :query-string :body) to a response map, so any server can run it;
  co.fwoar.moldable.run starts one.

  An application with objects of its own (the wiki) does not use this namespace:
  it tells the framework what its objects are and serves the same endpoints
  itself. Here an object is an entity with an :object/id, called by its
  :object/title, of the type its :object/type names."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.api :as api]
            [co.fwoar.moldable.builtin :as builtin]
            [co.fwoar.moldable.cap :as cap]
            [co.fwoar.moldable.change :as change]
            [co.fwoar.moldable.follow :as follow]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.import :as import]
            [co.fwoar.moldable.meta :as meta]
            [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.objects :as objects]
            [co.fwoar.moldable.prompt :as prompt]
            [co.fwoar.moldable.plugin :as plugin]
            [co.fwoar.moldable.store :as store]
            [co.fwoar.moldable.json :as mjson]
            [co.fwoar.moldable.ui :as ui]
            [co.fwoar.moldable.db :as d])
  (:import (java.io File)
           (java.net URLDecoder)))

(defn- resource-text [name] (some-> (io/resource (str "co/fwoar/moldable/" name)) (slurp :encoding "UTF-8")))

;; ---------------------------------------------------------------- the objects

(defn standalone!
  "Tell the framework that the application is this one: its objects are the
  entities with an :object/id, and its UIs are in `root`/ui."
  [^File root]
  ;; what an object is here: portable, so a native port's core is told the same (objects)
  (g/adapt! objects/adapter)
  (store/configure! {:dir (fn [] (io/file root "ui"))
                     ;; the UIs the application comes with: importing data
                     :builtin (merge (builtin/documents) (builtin/guide))
                     ;; the frame a project that has not made its own is shown in: its routes
                     ;; are what the server answers addresses by (store/route)
                     :frame (fn [] (resource-text "app/shell.edn"))
                     ;; and the views every object has, which the inspector's panes show
                     :builtin-components (builtin/components)
                     :declare-hint "assert it as a type ({\":type/name\" …}) in a transaction under graph/"}))

;; ------------------------------------------------------------------ the graph

(defn- json-files [^File dir]
  (sort-by #(.getName ^File %)
           (for [^File f (or (seq (.listFiles dir)) []) :when (and (.isFile f) (str/ends-with? (.getName f) ".json"))] f)))

;; ------------------------------------------------------------------ importing
;;
;; A file to import is kept as it was given, under data/; a mapping under
;; graph/imports/ says how its rows become objects. The graph is built from
;; both, so a newer file put in the old one's place is all it takes to bring the
;; data up to date.

(def ^:private shape
  "An imported row here: an object named by its id, of the type its mapping says."
  {:ident  ":object/id"
   :always (fn [ns] [[":object/type" ns]])
   :title  ":object/title"})

(defn- data-file
  "The file kept under data/ by that name, or nil: a plain name ending in a kind
  there is a reader for (.csv, .json, what a plugin reads), so a name from a
  request addresses nothing else."
  ^File [^File root name]
  (when-let [[_ ext] (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*\.([A-Za-z0-9]+)" (str name))]
    (when (some #{(str/lower-case ext)} (import/kinds))
      (io/file root "data" (str name)))))

(defn- mappings
  "The mappings under graph/imports/, in name order -> [mapping ...]."
  [^File root]
  (vec (keep #(try (json/read-str (slurp % :encoding "UTF-8")) (catch Exception _ nil))
             (json-files (io/file root "graph" "imports")))))

(defn- imported
  "What the mappings make of the files -> {:entities [...] :attributes {\":attr\"
  kind} :many #{\":attr\"} :types #{name}}."
  [^File root]
  (let [ms (mappings root)]
    {:entities   (import/entities
                  (for [m ms, t (get m "tables")
                        :let [f (data-file root (str/replace (str (get t "file")) #"^data/" ""))]
                        :when (and f (.isFile f))]
                    {:rows     (:rows (import/table (slurp f :encoding "UTF-8") (import/kind-of (.getName f))
                                                    {:blank (get t "blank") :replace (get t "replace")}))
                     :entities (get t "entities")})
                  shape)
     :attributes (apply merge (sorted-map) (map import/attributes ms))
     ;; those a mapping gives several values to
     :many       (into (sorted-set) (mapcat import/many ms))
     :types      (into (sorted-set) (for [m ms, t (get m "tables"), e (get t "entities")] (get e "ns")))}))

(defn preview
  "What there is to map of a file kept for importing (the :import capability's
  answer), or nil where there is no such file."
  [^File root name]
  (when-let [f (data-file root name)]
    (when (.isFile f)
      (let [{:keys [columns rows] :as t} (import/table (slurp f :encoding "UTF-8") (import/kind-of name))]
        {"file"    (str name)
         "count"   (count rows)
         "columns" columns
         ;; for each column, the first value a row has for it
         "sample"  (into {} (for [c columns :let [v (some #(get % c) rows)] :when v
                                  ;; (a cell of several values, shown as a list)
                                  :let [v (str/replace v import/many-sep " · ")]]
                              [c (if (> (count v) 60) (str (subs v 0 60) "…") v)]))
         "suggest" (import/suggest t name)}))))

(defn- settled
  "A form's fields ({\"type\" \"id\" \"title\" \"use:<column>\" \"attr:<column>\"
  \"as:<column>\" \"of:<column>\" \"many:<column>\"}) as what `import/mapping-of`
  takes, the columns in the file's order."
  [columns form]
  {"type"    (get form "type")
   "id"      (get form "id")
   "title"   (get form "title")
   "columns" (vec (for [c columns]
                    {"column" c
                     "attr"   (get form (str "attr:" c))
                     "as"     (get form (str "as:" c))
                     "of"     (get form (str "of:" c))
                     "many"   (true? (get form (str "many:" c)))
                     "use"    (true? (get form (str "use:" c)))}))})

(declare snapshot)

(defn import!
  "Write the mapping a person settled on for a file kept under data/, and say
  what the graph now has of it -> {\"file\" \"type\" \"count\"}."
  [^File root name form]
  (let [f (or (data-file root name) (throw (ex-info (str "a file to import is one of: " (str/join ", " (map #(str "." %) (import/kinds)))) {:status 400})))]
    (when-not (.isFile f) (throw (ex-info (str "there is no data/" name) {:status 404})))
    (let [t       (import/table (slurp f :encoding "UTF-8") (import/kind-of name))
          mapping (import/mapping-of (str "data/" name) (settled (:columns t) form))
          type    (get-in mapping ["tables" 0 "entities" 0 "ns"])
          out     (io/file root "graph" "imports" (str (import/slug (str/replace (str name) #"\.[A-Za-z0-9]+$" "")) ".json"))]
      (.mkdirs (.getParentFile out))
      (spit out (str (with-out-str (json/pprint mapping :escape-slash false :escape-unicode false)) "\n") :encoding "UTF-8")
      {"file"  (str name)
       "type"  type
       "count" (or (d/q '[:find (count ?e) . :in $ ?t :where [?e :object/type ?t]] (:db (snapshot root)) type) 0)})))

;; -------------------------------------------------------- editing the graph
;;
;; The graph is built from files, so it is edited by writing them: an attribute
;; added or changed is graph/schema.json; a fact asserted or retracted is one
;; more transaction under graph/authored/, numbered after the last — what was
;; said, in the order it was said.

(defn- own-schema
  "The project's schema as its file has it (the framework's few, where it has none)."
  [^File root]
  (let [f (io/file root "graph" "schema.json")]
    (json/read-str (if (.isFile f) (slurp f :encoding "UTF-8") (resource-text "app/schema.json")))))

(defn- write-json! [^File f data]
  (.mkdirs (.getParentFile f))
  (spit f (str (with-out-str (json/pprint data :escape-slash false :escape-unicode false)) "\n") :encoding "UTF-8"))

(defn schema-view
  "The graph's attributes, for the :schema component: those of the schema the
  graph was built with (an import's among them), each saying whether it is the
  project's own to change."
  [^File root snap]
  (let [own (own-schema root)]
   {"editable" true
    "attributes"
    (vec (for [[ident spec] (sort-by key (:schema snap))]
           {"ident"  ident
            "kind"   (if (= ":db.type/ref" (get spec ":db/valueType")) "ref" "value")
            "many"   (= ":db.cardinality/many" (get spec ":db/cardinality"))
            "unique" (some? (get spec ":db/unique"))
            "layer"  (get spec ":graph/layer" "")
            "doc"    (get spec ":graph/doc" "")
            ;; an attribute someone added: not the framework's own, nor an import's
            "own"    (and (contains? own ident) (= "authored" (get spec ":graph/layer"))
                          (not (re-find #"^:(object|type)/" ident)))}))}))

(defn- ident-of [text]
  (let [t (str/trim (str text)) t (if (str/starts-with? t ":") t (str ":" t))]
    (when-not (re-matches #":[A-Za-z][A-Za-z0-9_.-]*/[A-Za-z][A-Za-z0-9_.?!*-]*" t)
      (throw (ex-info "an attribute is written :kind/name" {:status 400})))
    t))

(defn set-attribute!
  "Add an attribute to the project's schema, or change it."
  [^File root {:strs [ident kind many unique doc writable moves]}]
  (let [ident (ident-of ident)]
    (write-json! (io/file root "graph" "schema.json")
                 (assoc (own-schema root) ident
                        (cond-> {":graph/layer" "authored"}
                          (= "ref" kind)    (assoc ":db/valueType" ":db.type/ref")
                          (true? many)      (assoc ":db/cardinality" ":db.cardinality/many")
                          (true? unique)    (assoc ":db/unique" ":db.unique/identity")
                          ;; one a view may change (co.fwoar.moldable.change)
                          (true? writable)  (assoc ":graph/writable" true)
                          ;; the steps it may take, value to value (co.fwoar.moldable.graph/moves)
                          (and (sequential? moves) (seq moves)) (assoc ":graph/moves" (vec moves))
                          (seq (str doc))   (assoc ":graph/doc" (str doc)))))
    {"ident" ident}))

(declare next-transaction)

(defn- example-cells
  "An example of an object, as the one row of a table -> {:columns [name ...] :rows
  [{name text}]}, or nil where the text is not one: a JSON object (a key a
  column, an array several values), or lines of NAME:value as a calendar event
  has them (a parameter a column of its own, NAME.PARAM; a name met again,
  several values; BEGIN and END left out)."
  [text]
  (let [lines (remove str/blank? (map str/trim (str/split-lines (str/replace (str text) #"\r?\n[ \t]" ""))))
        table (fn [pairs]
                (let [cols (vec (distinct (map first pairs)))]
                  {:columns cols
                   :rows [(into {"#" "1"}
                                (for [c cols]
                                  [c (str/join import/many-sep (distinct (remove str/blank? (map second (filter #(= c (first %)) pairs)))))]))]}))]
    (cond
      (str/starts-with? (str/trim (str text)) "{")
      (let [m (try (json/read-str text) (catch Exception _ (throw (ex-info "that reads as neither JSON nor a list of attributes" {:status 400}))))]
        (when (map? m)
          (table (for [[k v] m, x (if (sequential? v) (if (seq v) v [""]) [v])]
                   [(str k) (cond (nil? x) "" (coll? x) (mjson/write x) :else (str x))]))))

      (and (seq lines) (every? #(re-matches #"[A-Za-z][A-Za-z0-9-]*(;[^:]*)?:.*" %) lines))
      (table (for [line lines
                   :let [[_ pname params value] (re-matches #"([A-Za-z][A-Za-z0-9-]*)((?:;[^:]*)?):(.*)" line)
                         pname (str/upper-case pname)]
                   :when (not (#{"BEGIN" "END"} pname))
                   pair (cons [pname (if (#{"CATEGORIES" "RESOURCES"} pname) (str/replace value #"(?<!\\)," import/many-sep) value)]
                              (for [p (remove str/blank? (str/split params #";"))
                                    :let [[k v] (str/split p #"=" 2)]
                                    :when (not= "VALUE" (str/upper-case (str k)))]
                                [(str pname "." (str/upper-case (str k))) (str v)]))]
               pair)))))

(defn- listed-attributes
  "Attributes written a line each -> [{\"name\" \"kind\" \"many\" \"doc\"} ...]: a name;
  `name -> type` where it is a link to another object; `*` after the name (or the
  arrow) where there are several; — (or --, or #) and what it says."
  [text]
  (vec (for [line (str/split-lines (str text))
             :let [line (str/trim line)]
             :when (seq line)
             :let [[head doc] (map str/trim (str/split line #"\s+(?:—|--|#)\s+" 2))
                   [_ nm star1 arrow star2 target] (re-matches #"(\S+?)(\*?)\s*(?:(->)(\*?)\s*(\S+))?" head)]]
         (if-not nm
           (throw (ex-info (str "not an attribute: " line " (a name; name -> type; name* for several)") {:status 400}))
           {"name" nm
            "kind" (if arrow "ref" "value")
            "many" (boolean (or (seq star1) (seq star2)))
            "doc"  (str (when arrow (str "a " target)) (when (and arrow (seq (str doc))) ": ") doc)}))))

(defn declare-kind!
  "Declare a kind of object, all its attributes at once -> {\"type\" \"attributes\"
  [ident ...]}. `text` is its attributes a line each (`listed-attributes`), or an
  example of one (`example-cells`): then they are what importing such a thing
  would propose (co.fwoar.moldable.import/suggest) — a name without what its
  fellows all begin with, several where the example has several, a link where
  it lists names — less what names it and what says only how the example was
  made. An attribute is :<type>/<name>, unless the name says its own kind
  (kind/name). The type is declared too."
  [^File root snap {:strs [type text]}]
  (let [type  (import/slug type)
        _     (when-not (seq type) (throw (ex-info "what is each one? (a concert, a person)" {:status 400})))
        found (if-let [example (example-cells text)]
                (for [suggested [(import/suggest example (str type ".example"))]
                      {:strs [attr as many use column]} (get suggested "columns")
                      ;; (in one example every value is the only one: what names it is only
                      ;; what is called an id)
                      :when (or use (and (= column (get suggested "id"))
                                         (not (#{"id" "uid"} (import/slug column)))))]
                  {"name" (subs attr 1) "kind" (if (= "ref" as) "ref" "value") "many" many
                   "doc" (str "as " column " in the example it was declared from")})
                (listed-attributes text))
        _     (when (empty? found) (throw (ex-info "no attributes: write one a line, or paste an example" {:status 400})))
        specs (for [{:strs [name kind many doc]} found]
                [(ident-of (if (str/includes? name "/") name (str type "/" name)))
                 (cond-> {":graph/layer" "authored"}
                   (= "ref" kind)  (assoc ":db/valueType" ":db.type/ref")
                   (true? many)    (assoc ":db/cardinality" ":db.cardinality/many")
                   (seq (str doc)) (assoc ":graph/doc" (str doc)))])]
    (write-json! (io/file root "graph" "schema.json") (into (own-schema root) specs))
    ;; the kind itself, where the graph has not got it: said in a transaction, as any fact is
    (when-not (d/q '[:find ?t . :in $ ?n :where [?t :type/name ?n]] (:db snap) type)
      (write-json! (next-transaction root (str "declare-" type)) [{":type/name" type}]))
    {"type" type "attributes" (mapv first specs)}))

(defn remove-attribute!
  "Take an attribute out of the project's schema. (What was said with it stays in
  the transactions, and is dropped, with a warning, when the graph is built.)"
  [^File root ident]
  (write-json! (io/file root "graph" "schema.json") (dissoc (own-schema root) (str ident)))
  {"ident" (str ident)})

(defn- shown
  "A value as the :facts component shows it and as it is retracted (JSON): a
  reference by the id of what it names."
  [db ref? v]
  (if ref?
    (let [id (:object/id (d/entity db v))]
      {"value" (or id (str "#" v)) "json" (mjson/write (if id [":object/id" id] v))})
    {"value" (if (keyword? v) (str v) (str v))
     "json"  (mjson/write (if (keyword? v) (str v) v))}))

(defn facts-view
  "What the graph says of an object, for the :facts-of component, and what can be
  asserted of it: every attribute but the derived ones and the graph's own."
  [snap ref]
  (let [db   (:db snap)
        eid  (d/entid db [:object/id (str ref)])
        ref? (fn [a] (= ":db.type/ref" (get-in (:schema snap) [(str a) ":db/valueType"])))]
    {"ref"    (str ref)
     "exists" (some? eid)
     "editable" true
     "facts"  (vec (for [datom (when eid (d/datoms db :eavt eid))
                         :let [a (:a datom)]
                         :when (and (not= a :object/id)
                                    (not (true? (get-in (:schema snap) [(str a) ":graph/sensitive"]))))]
                     (merge {"attr" (str a)
                             ;; what follows from the rest is not retracted here
                             "fixed" (= "derived" (get-in (:schema snap) [(str a) ":graph/layer"]))}
                            (shown db (ref? a) (:v datom)))))
     "attributes" (vec (for [[ident spec] (sort-by key (:schema snap))
                             :when (and (not= "derived" (get spec ":graph/layer"))
                                        (not (true? (get spec ":graph/sensitive")))
                                        (not (re-find #"^:(type|attr|tx)/|^:object/id$" ident)))]
                         ident))}))

(defn- next-transaction
  "The file the next authored transaction is written to: numbered after the last."
  ^File [^File root label]
  (let [dir  (io/file root "graph" "authored")
        last (reduce max 0 (keep #(some-> (re-find #"^(\d+)" (.getName ^File %)) second Long/parseLong) (json-files dir)))]
    (io/file dir (format "%04d-%s.json" (inc last) label))))

(defn- read-as
  "What was typed, as the value an attribute takes: a reference where the
  attribute holds an object, else as `as` says (auto: a whole number, a number,
  true or false where it reads as one; else text)."
  [schema attr text as]
  (let [t (str/trim (str text))]
    (cond
      (= ":db.type/ref" (get-in schema [attr ":db/valueType"])) [":object/id" t]
      (= "string" as) (str text)
      (and (#{"auto" "long"} as) (re-matches #"-?\d{1,18}" t)) (Long/parseLong t)
      (and (#{"auto" "double"} as) (re-matches #"-?(\d+\.\d*|\.\d+|\d+)([eE][-+]?\d+)?" t)) (Double/parseDouble t)
      (and (#{"auto" "bool"} as) (re-matches #"(?i)true|false" t)) (= "true" (str/lower-case t))
      (#{"long" "double" "bool"} as) (throw (ex-info (str (pr-str t) " does not read as that") {:status 400}))
      :else (str text))))

(defn assert-fact!
  "Write a transaction asserting one fact about an object (which is made, if the
  graph has none by that id)."
  [^File root snap {:strs [ref attr value as]}]
  (when-not (seq (str/trim (str ref))) (throw (ex-info "which object?" {:status 400})))
  (when-not (contains? (:schema snap) (str attr)) (throw (ex-info (str attr " is not an attribute of the schema") {:status 400})))
  (when-not (seq (str/trim (str value))) (throw (ex-info "a fact needs a value" {:status 400})))
  (let [f (next-transaction root "assert")]
    (write-json! f [{":object/id" (str/trim (str ref)) (str attr) (read-as (:schema snap) (str attr) value (or as "auto"))}
                    {":db/id" "datomic.tx" ":tx/label" (str "asserted " attr " of " (str/trim (str ref)))}])
    {"file" (.getName f)}))

(defn retract-fact!
  "Write a transaction retracting one fact about an object."
  [^File root {:strs [ref attr json]}]
  (let [f (next-transaction root "retract")]
    (write-json! f [[":db/retract" [":object/id" (str ref)] (str attr) (json/read-str (str json))]
                    {":db/id" "datomic.tx" ":tx/label" (str "retracted " attr " of " ref)}])
    {"file" (.getName f)}))

(defn change-fact!
  "Write a transaction changing one attribute of an object from one value to
  another — and setting the one its move asks for (`with`) — what
  co.fwoar.moldable.change checked."
  [^File root {:keys [ref attr old new with eid]} db]
  (let [f (next-transaction root "change")
        held (fn [a] (when (and db eid) (get (d/entity db eid) (keyword (subs a 1)))))]
    (write-json! f (cond-> []
                     (some? old) (conj [":db/retract" [":object/id" ref] attr old])
                     (some? new) (conj {":object/id" ref attr new})
                     true        (into (for [[a v] (sort-by key with)
                                             :let [h (held a)]
                                             op (cond-> []
                                                  (and (some? h) (not= h v)) (conj [":db/retract" [":object/id" ref] a h])
                                                  (not= h v) (conj {":object/id" ref a v}))]
                                         op))
                     true        (conj {":db/id" "datomic.tx" ":tx/label" (str "changed " attr " of " ref)})))
    {"file" (.getName f) "ref" ref "attr" attr "new" new}))

(defonce ^:private built (atom nil)) ; [stamp snapshot]

(defn snapshot
  "The project's graph -> {:db :schema :built :warnings}, built from its files
  (and again only when one has changed)."
  [^File root]
  (let [schema-file (io/file root "graph" "schema.json")
        base        (json-files (io/file root "graph" "base"))
        authored    (json-files (io/file root "graph" "authored"))
        imports     (json-files (io/file root "graph" "imports"))
        data        (sort-by #(.getName ^File %)
                             (for [^File f (or (seq (.listFiles (io/file root "data"))) []) :when (.isFile f)] f))
        ;; (the UIs are in the graph too: a document saved is a graph to build again)
        uis         (for [^File f (concat (.listFiles (io/file root "ui")) (.listFiles (io/file root "ui" "components")))
                          :when (.isFile f)] f)
        stamp       (vec (for [^File f (concat [schema-file] base authored imports data (sort-by #(.getPath ^File %) uis))]
                           [(.getPath f) (.lastModified f) (.length f)]))]
    (if (= stamp (first @built))
      (second @built)
      (let [{:keys [entities attributes many types]} (imported root)
            ;; the moldable UI itself, as objects: each a part of it, of the type its kind is
            parts  (meta/transaction (fn [ident kind title] [[":object/id" ident] [":object/type" kind] [":object/title" title]]))
            schema (into (merge (json/read-str (if (.isFile schema-file) (slurp schema-file) (resource-text "app/schema.json")))
                                (meta/schema "base"))
                         ;; what the mappings assert is in the schema with them
                         (for [[a kind] attributes]
                           [a (cond-> {":graph/layer" "base" ":graph/doc" "imported"}
                                (= "ref" kind) (assoc ":db/valueType" ":db.type/ref")
                                (contains? many a) (assoc ":db/cardinality" ":db.cardinality/many"))]))
            {:keys [db warnings]}
            (g/build-db {:schema   schema
                         :base     (cond-> (conj (mapv #(json/read-str (slurp %)) base)
                                                 (into (vec (concat
                                                             [{":type/name" "moldable"}
                                                              {":type/name" "attribute-def"}
                                                              {":type/name" "move-def"}
                                                              {":type/name" "type-def"}
                                                              {":type/name" "transaction"}]
                                                             (for [k meta/kinds] {":type/name" k ":type/isa" ["moldable"]})))
                                                       parts))
                                     ;; the imported rows: their types and every object by name
                                     ;; first — one may point at another the same file makes,
                                     ;; whichever comes first — then the objects in full
                                     (seq entities) (conj (into (vec (for [t types] {":type/name" t}))
                                                                (for [e entities] (select-keys e [":object/id"])))
                                                          (vec entities)))
                         :authored (for [^File f authored]
                                     {:file (str "graph/authored/" (.getName f)) :data (json/read-str (slurp f))})})
            snap {:db db :schema schema :built (str (count stamp) " file(s)") :warnings warnings}]
        (reset! built [stamp snap])
        snap))))

;; ------------------------------------------------------------------- the page

(defn- esc [s]
  (-> (str s) (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;") (str/replace "\"" "&quot;")))

(defn- frame
  "The application's frame, drawn -> {\"html\" \"table\"}: the project's own
  (ui/shell.edn) or the framework's."
  [snapshot]
  (let [own (store/page snapshot "shell" {} nil)]
    (if (and own (empty? (get own "problems")))
      {"html" (get-in own ["regions" "shell"] "") "table" (get own "table")}
      (let [doc (ui/parse (resource-text "app/shell.edn"))
            library (:components (store/library))
            {:keys [regions]} (ui/render snapshot doc {:library library})]
        {"html" (get regions "shell" "") "table" (ui/table doc (:db snapshot) library)}))))

(defn page
  "The one page of the application: its frame, the command table the routes run
  on, the styles and the script."
  [^File root]
  (let [{:strs [html table]} (frame (snapshot root))]
    (str "<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">"
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
         "<title>" (esc (.getName (.getCanonicalFile root))) "</title>"
         "<link rel=\"stylesheet\" href=\"/moldable.css\">"
         ;; what the documents say of their own layout (each :measure's width)
         "<link rel=\"stylesheet\" href=\"/measures.css\"></head>\n"
         "<body class=\"moldable-app\"><div id=\"shell\">" html "</div>\n"
         "<script type=\"application/json\" id=\"shell-ui\">"
         (store/script-data {"table" table})
         "</script>\n<script src=\"/moldable.js\"></script></body></html>\n")))

;; ---------------------------------------------------------------- the handler

(defn- query-map [qs]
  (into {} (for [pair (str/split (or qs "") #"&") :when (seq pair)
                 :let [[k v] (str/split pair #"=" 2)]]
             [(URLDecoder/decode k "UTF-8") (URLDecoder/decode (or v "") "UTF-8")])))

(defn- respond-json [status body]
  {:status status :headers {"Content-Type" "application/json; charset=utf-8" "Cache-Control" "no-cache"}
   :body (json/write-str body)})

(defn- asset [name type]
  (if-let [r (io/resource (str "co/fwoar/moldable/public/" name))]
    {:status 200 :headers {"Content-Type" type "Cache-Control" "no-cache"} :body (slurp r :encoding "UTF-8")}
    {:status 404 :headers {"Content-Type" "text/plain"} :body (str name " has not been built")}))

(defn- json-map [text] (let [v (try (json/read-str (str text)) (catch Exception _ nil))] (if (map? v) v {})))

;; ------------------------------------------------------------- capabilities
;;
;; Access is granted by a capability and by nothing else (co.fwoar.moldable.cap):
;; each request needs one operation, and a request with no token may do only
;; what the application lets anyone do.

(def ops
  "What a token may allow here: read (see the UIs, the graph, the models there
  are), ask (put a question to a model — it spends money; see the `model`
  caveat), edit (import data, change the schema, assert and retract facts) and
  design (save a UI)."
  ["read" "ask" "edit" "design"])

(defn keeper
  "The project's keeper: its secret in <root>/.moldable-secret (or
  $MOLDABLE_SECRET, from the environment an entry point passes), revocations in
  <root>/.moldable-revoked."
  [^File root env]
  (cap/file-keeper root {:ops ops :given (get env "MOLDABLE_SECRET")}))

(defn- operation
  "The operation a request needs, with its context -> [op ctx], or nil for what
  anyone may have: the page and its script (there must be something to sign in
  from) and the session itself."
  [method uri req]
  (case method
    :get (when (or (and (or (str/starts-with? uri "/api/") (str/starts-with? uri "/plugins/"))
                        (not= uri "/api/session"))
                   ;; the graph itself, for a client that draws on its own
                   (= uri "/graph.json"))
           ["read" nil])
    :post (case uri
            "/api/session" nil
            ("/api/ui-draft" "/api/ui-applicable" "/api/ui-attributes" "/api/ui-records" "/api/ui-panes" "/api/ui-view") ["read" nil]
            ;; the client's stream of the sources its views follow, and what it carries
            ;; changed: read as any reading is (co.fwoar.moldable.follow)
            ("/api/follow" "/api/follow/subscribe" "/api/follow/unsubscribe") ["read" nil]
            "/api/ui-save" ["design" nil]
            ("/api/ui-prompt" "/api/ui-explain") ["ask" {:model (str (get req "model" ""))}]
            ;; a view's change to its object: `edit`, asked of the token narrowed to
            ;; that object (the route does it)
            "/api/change" nil
            ["edit" nil])
    nil))

(defn- presented-token
  "The token a request carries: a Bearer authorization, else the session cookie
  — which, when it no longer holds a valid token, counts as no cookie: the
  browser is signed out, not locked out."
  [keeper request]
  (or (some->> (get-in request [:headers "authorization"]) (re-matches #"(?i)bearer\s+(\S+)") second)
      (when-let [c (some->> (get-in request [:headers "cookie"]) (re-find #"(?:^|;\s*)moldable_cap=([^;\s]+)") second)]
        (when (some->> (cap/decode keeper c) (cap/authentic? keeper)) c))))

(defn- authorize!
  "Allow the request to perform `op`, or throw (401, 403)."
  [{:keys [keeper anonymous]} request op ctx]
  (let [refuse (fn [status & msg] (throw (ex-info (apply str msg) {:status status})))]
    (if-let [token (presented-token keeper request)]
      (let [t (cap/decode keeper token)]
        (cond
          (not (and t (cap/authentic? keeper t))) (refuse 401 "invalid or revoked capability token")
          (not (cap/permits? t (assoc ctx :op op)))
          (refuse 403 "this token does not allow '" op "'" (when (seq (:model ctx)) (str " with model " (:model ctx))))))
      (when-not (contains? anonymous op)
        (refuse 403 "this needs the '" op "' capability — sign in with a token (clojure -M:run DIR cap mint)")))))

(defn- session-cookie [request token max-age]
  (str "moldable_cap=" token "; Path=/; HttpOnly; SameSite=Strict; Max-Age=" max-age
       (when (= "https" (get-in request [:headers "x-forwarded-proto"])) "; Secure")))

(defn- session-info
  "What the page is told of its session: whether capabilities are checked,
  whether it is signed in, and what it may do — `ask` only where there is a
  model to ask."
  [{:keys [auth? keeper anonymous]} request]
  (let [t      (when auth? (some->> (presented-token keeper request) (cap/decode keeper)))
        valid? (boolean (and t (cap/authentic? keeper t)))
        may    (cond (not auth?) ops
                     valid?      (cap/allowed-ops keeper (:caveats t))
                     :else       (filterv anonymous ops))]
    {"auth" (boolean auth?)
     "signed_in" valid?
     "ops" (vec (cond->> may
                  (empty? (get (models/catalog) "models")) (remove #{"ask"})))}))

(defn handler
  "The application in `root` -> (fn [request]) -> response. What the framework's
  client asks for is answered here: a UI drawn (GET /api/ui/<name>), the
  designer's working copy (POST /api/ui-draft), saving (POST /api/ui-save), the
  graph's functions (GET /api/graph); any other address is the page.

  Each request needs an operation (`ops`), granted by a capability token
  (co.fwoar.moldable.cap; `keeper`) sent as a Bearer authorization or held in
  the session cookie that POST /api/session trades a token for. opts:
  :auth? (default true; false: every request may do everything), :anonymous
  (what a request with no token may do; default #{\"read\"}), :env (the
  environment, a map: an entry point's) and :follow (how a followed source is
  asked again: co.fwoar.moldable.follow/timing's keys, over its).

  A response that streams (POST /api/follow: the client's one stream, whose sources
  POST /api/follow/subscribe and /unsubscribe change) is `:co.fwoar.moldable/stream`, a
  function of the OutputStream it is written to (co.fwoar.moldable.sse): a server
  that runs the handler writes it as it is made (co.fwoar.moldable.sse/http-kit)."
  ([root] (handler root nil))
  ([^File root {:keys [auth? anonymous env] follow-timing :follow :or {auth? true anonymous #{"read"}}}]
  (let [access {:auth? auth? :anonymous (set anonymous) :keeper (keeper root env)}]
  (standalone! root)
  (when auth? ((:secret (:keeper access)))) ; made now, not on the first request
  ;; the project's plugins: the server's are loaded now, the browser's sent to the page
  (plugin/load-dir! (io/file root "plugins"))
  (fn [{:keys [request-method uri query-string body] :as request}]
    (try
      (let [q    (query-map query-string)
            snap (delay (snapshot root))]
       ;; an object's text (what :markdown draws of it) is its :object/text
       (binding [;; what this session may do, for the command tables drawn for it: a
                 ;; command that names operations is enabled only where they are held
                 ui/*operations* (get (session-info access request) "ops")
                 store/*given* {;; an object's text is what it holds for the attribute the schema
                                ;; gives that role (:object/text, unless the project says otherwise)
                                :text   (fn [ref]
                                          (let [db (:db @snap)]
                                            (when-let [e (d/entid db [:object/id ref])]
                                              (d/q '[:find ?t . :in $ ?e :where [?s :attr/role "text"] [?s :attr/ident ?a] [?e ?a ?t]] db e))))
                                ;; what the :import component maps: a file kept under data/
                                :import (fn [file] (preview root file))
                                ;; what the :schema and :facts-of components edit
                                :schema (fn [] (schema-view root @snap))
                                :facts  (fn [ref] (facts-view @snap ref))}]
       (let [_ nil
            ;; (a file to import is not JSON: its body is read by the route that keeps it)
            req  (delay (if (= uri "/api/import-file")
                          {}
                          (json-map (if (string? body) body (some-> body (slurp :encoding "UTF-8"))))))]
        (when auth?
          (when-let [[op ctx] (operation request-method uri (if (= :post request-method) @req {}))]
            (authorize! access request op ctx)))
        (case request-method
          :get
          (cond
            (= uri "/moldable.js")  (asset "moldable.js" "text/javascript; charset=utf-8")
            (= uri "/moldable.css") (asset "moldable.css" "text/css; charset=utf-8")
            (= uri "/measures.css") {:status 200
                                     :headers {"Content-Type" "text/css; charset=utf-8" "Cache-Control" "no-cache"}
                                     :body (store/stylesheet)}
            ;; whoever can reach the application designs it — and may ask a model, where
            ;; there is one to choose (a provider the environment activated)
            (= uri "/api/session")  (respond-json 200 (session-info access request))
            ;; the models there are to choose from (those of the providers the environment activated)
            (= uri "/api/models")   (respond-json 200 (models/catalog))
            ;; the project's plugins that run in the page: their bundles, each a script
            (= uri "/api/plugins")  (respond-json 200 {"plugins" (plugin/browser-scripts (io/file root "plugins") "/plugins")})
            (re-matches #"/plugins/[A-Za-z0-9_-]+\.js" uri)
            (if-let [f (plugin/bundle (io/file root "plugins") (second (re-matches #"/plugins/(.+)\.js" uri)))]
              {:status 200 :headers {"Content-Type" "text/javascript; charset=utf-8" "Cache-Control" "no-cache"}
               :body (slurp f :encoding "UTF-8")}
              {:status 404 :headers {"Content-Type" "text/plain"} :body "no such plugin"})
            (= uri "/api/ui")       (respond-json 200 {"uis" (store/listing)
                                                       "components" (api/->json (store/vocabulary))
                                                       "library" (store/library-sources)})
            (str/starts-with? uri "/api/ui/")
            (let [name (URLDecoder/decode (subs uri (count "/api/ui/")) "UTF-8")]
              (if-let [out (cond
                             ;; (tokens=1: from a port that keeps panes — each says its token)
                             (= "panes" (get q "format")) (store/panes @snap name (json-map (get q "state")) nil
                                                                       (when (= "1" (get q "tokens")) {}))
                             (= "1" (get q "records"))    (store/page-records @snap name (json-map (get q "state")) nil nil)
                             :else                        (store/page @snap name (json-map (get q "state")) nil))]
                (respond-json 200 out)
                (respond-json 404 {"error" (str "no UI called " name)})))
            (= uri "/api/ui-accept")
            (if-let [out ((if (= "panes" (get q "format")) store/accept-panes store/accept)
                          @snap (get q "command") (json-map (get q "args"))
                          ;; the command's signature, where the port sends it: with
                          ;; it a command no view accepts still has a sheet
                          {:specs (store/arg-specs (get q "specs")) :doc (not-empty (get q "doc"))
                           ;; the document it is run in: its own types are read from it
                           :ui (not-empty (get q "ui"))})]
              (respond-json 200 out)
              (respond-json 404 {"error" "no view accepts that command"}))
            (= uri "/api/ui-editor")
            (if-let [out ((if (= "panes" (get q "format")) store/editor-panes store/editor)
                          @snap (get q "kind") (not-empty (get q "value")))]
              (respond-json 200 out)
              (respond-json 404 {"error" "no view edits that kind of value"}))
            ;; the graph snapshot itself, in datascript's serializable form (as the
            ;; wiki's /graph.json): what a native port's core draws from offline
            (= uri "/graph.json")
            (let [{:keys [db schema built]} @snap]
              {:status 200 :headers {"Content-Type" "application/json; charset=utf-8" "Cache-Control" "no-cache"}
               :body (json/write-str {"db" (d/serializable db) "schema" schema "built" built}
                                     :escape-unicode false :escape-slash false)})
            (= uri "/api/graph")
            (respond-json 200 {"result" (api/graph-call @snap (get q "fn")
                                                         (let [a (try (json/read-str (get q "args" "[]")) (catch Exception _ []))]
                                                           (if (sequential? a) a []))
                                                         nil)})
            (str/starts-with? uri "/api/") (respond-json 404 {"error" "unknown endpoint"})
            ;; the page — for an address the frame's routes have a command for. One they
            ;; have none for is not found (the page still comes, to say so and to leave by)
            :else {:status (if (store/route uri) 200 404)
                   :headers {"Content-Type" "text/html; charset=utf-8" "Cache-Control" "no-cache"}
                   :body (page root)})

          :post
          (case uri
            ;; sign in: a token traded for the session cookie
            "/api/session"
            (let [token (str (get @req "token" ""))
                  t     (cap/decode (:keeper access) token)]
              (if (and t (cap/authentic? (:keeper access) t))
                (assoc-in (respond-json 200 {"signed_in" true "ops" (cap/allowed-ops (:keeper access) (:caveats t))})
                          [:headers "Set-Cookie"] (session-cookie request token 31536000))
                (respond-json 401 {"error" "invalid or revoked capability token"})))
            "/api/ui-draft"
            (respond-json 200 (store/draft @snap (str (get @req "source" ""))
                                           (filter sequential? (get @req "commands"))
                                           (let [st (get @req "state")] (if (map? st) st {}))
                                           nil (when (= "panes" (get @req "form")) :panes)))
            ;; a model's proposal for the working copy. The request names its model — the
            ;; one chosen in the picker beside the prompt: with none it is refused
            "/api/ui-prompt"
            (let [model (str (get @req "model" ""))
                  ask   (models/asker model)]
              (respond-json 200 (store/prompt @snap (str (get @req "source" ""))
                                              {:request  (str (get @req "prompt" ""))
                                               :selected (let [p (get @req "selected")] (when (sequential? p) (vec p)))
                                               :model    model
                                               :state    (let [st (get @req "state")] (if (map? st) st {}))
                                               :history  (get @req "history")}
                                              nil
                                              (fn [snapshot doc components opts]
                                                (prompt/propose snapshot doc components opts ask)))))
            ;; a model's account of what a view's query finds: the model named, as above
            "/api/ui-explain"
            (let [model (str (get @req "model" ""))
                  ask   (models/asker model)
                  db    (:db @snap)]
              (respond-json 200 {"text" (prompt/explain (str (get @req "query" "")) (str (get @req "inputs" "")) model ask
                                                        {:attr-doc (fn [attr]
                                                                     (when-let [k (try (edn/read-string attr) (catch Exception _ nil))]
                                                                       (when (d/entid db [:attr/ident k])
                                                                         (or (d/q '[:find ?doc . :in $ ?a :where [?s :attr/ident ?a] [?s :attr/doc ?doc]] db k) ""))))})}))
            ;; the client's one stream of the sources its views follow (co.fwoar.moldable.progress),
            ;; each as it changes: its rows now, then again each time the project's files say
            ;; otherwise — the snapshot is built again when one of them changes, whoever
            ;; changed it — and the sources it carries changed against it (co.fwoar.moldable.follow)
            ("/api/follow" "/api/follow/subscribe" "/api/follow/unsubscribe")
            (let [out (follow/route (subs uri (count "/api/follow")) #(snapshot root)
                                    (follow/owner (or (presented-token (:keeper access) request) :anonymous))
                                    @req follow-timing)]
              (if (:co.fwoar.moldable/stream out) out (respond-json (:status out) (:body out))))
            "/api/ui-save"
            (respond-json 200 (store/save! (str (get @req "name" "")) (str (get @req "source" ""))))
            ;; a file to import, kept as it was given (data/<name>): what was there by
            ;; that name is replaced, which is how the data is brought up to date
            "/api/import-file"
            (let [name (get q "name")
                  f    (or (data-file root name)
                           (throw (ex-info (str "a file to import is plainly named and one of: " (str/join ", " (map #(str "." %) (import/kinds)))) {:status 400})))]
              (.mkdirs (.getParentFile f))
              (with-open [out (io/output-stream f)]
                (if (string? body) (.write out (.getBytes ^String body "UTF-8")) (io/copy body out)))
              (respond-json 200 (preview root name)))
            ;; the mapping settled on in the :import component: written, and the graph built with it
            "/api/import"
            (respond-json 200 (import! root (str (get @req "file" "")) (let [f (get @req "form")] (if (map? f) f {}))))
            ;; the graph edited: an attribute of the schema, a fact asserted or retracted
            "/api/schema"
            (respond-json 200 (cond (map? (get @req "set"))     (set-attribute! root (get @req "set"))
                                    (map? (get @req "declare")) (declare-kind! root @snap (get @req "declare"))
                                    (get @req "remove")         (remove-attribute! root (get @req "remove"))
                                    :else (throw (ex-info "set, declare or remove?" {:status 400}))))
            "/api/facts"
            (respond-json 200 (cond (map? (get @req "assert"))  (assert-fact! root @snap (get @req "assert"))
                                    (map? (get @req "retract")) (retract-fact! root (get @req "retract"))
                                    :else (throw (ex-info "assert or retract?" {:status 400}))))
            ;; one attribute of the object a view presents, from the value the view saw
            ;; to another: the request's token is narrowed to the object first, and a
            ;; change with no scope is refused. One at a time: the comparison is with
            ;; the graph as the change before it left it.
            "/api/change"
            (let [scope (change/scope request)
                  token (when auth? (presented-token (:keeper access) request))]
              (when-not scope
                (throw (ex-info (str "a change names the object it is scoped to (the " change/scope-header " header)") {:status 400})))
              (when (and auth? (not (if token
                                      (change/permitted? (:keeper access) token "edit" scope nil)
                                      (contains? (:anonymous access) "edit"))))
                (throw (ex-info (str "this needs the 'edit' capability on " scope) {:status 403})))
              (respond-json 200 (locking built
                                  (let [now (snapshot root)]
                                    (change/change! (:db now) (:schema now) :object/id scope @req
                                                    #(change-fact! root % (:db now)))))))
            ;; what the graph says of one object: the designer's Dig pane
            "/api/ui-attributes"
            (if-let [out (store/attributes @snap (str (get @req "ref" "")))]
              (respond-json 200 out)
              (respond-json 404 {"error" (str "nothing called " (get @req "ref" ""))}))
            ;; a UI's pane tree again, for a port that says which panes it holds
            ;; ({"known" {uid token}}): those are left out of the answer
            "/api/ui-panes"
            (let [name  (str (get @req "name" ""))
                  given (let [st (get @req "state")] (if (map? st) st {}))
                  known (let [k (get @req "known")] (when (map? k) k))]
              (if-let [out (store/panes @snap name given nil known)]
                (respond-json 200 out)
                (respond-json 404 {"error" (str "no UI called " name)})))
            "/api/ui-records"
            (let [name  (str (get @req "name" ""))
                  given (let [st (get @req "state")] (if (map? st) st {}))
                  known (let [k (get @req "known")] (if (map? k) k {}))]
              (if-let [out (store/page-records @snap name given nil known)]
                (respond-json 200 out)
                (respond-json 404 {"error" (str "no UI called " name)})))
            ;; one view of an object, apart from its UI (what an :inspector did not
            ;; work out): its data, for the asker to draw — or, asked to, its drawing
            "/api/ui-view"
            (if-let [out (store/view @snap (str (get @req "name" "")) (str (get @req "source" ""))
                                     (let [st (get @req "state")] (if (map? st) st {})) nil
                                     {:object (str (get @req "object" "")) :view (str (get @req "view" ""))
                                      :type (str (get @req "type" "")) :form (str (get @req "form" ""))
                                      :draw? (true? (get @req "draw"))
                                      :have (let [h (get @req "have")] (when (string? h) h))})]
              (respond-json 200 out)
              (respond-json 404 {"error" "no such view"}))
            "/api/ui-applicable"
            (if-let [out (store/applicable @snap (str (get @req "name" "")) (str (get @req "source" ""))
                                           (filter string? (get @req "objects")) nil
                                           (let [st (get @req "state")] (when (map? st) st)))]
              (respond-json 200 out)
              (respond-json 404 {"error" "no such UI"}))
            (respond-json 404 {"error" "unknown endpoint"}))

          ;; sign out
          :delete
          (if (= uri "/api/session")
            (assoc-in (respond-json 200 {"signed_in" false}) [:headers "Set-Cookie"] (session-cookie request "" 0))
            {:status 405 :headers {"Content-Type" "text/plain"} :body "method not allowed"})

          {:status 405 :headers {"Content-Type" "text/plain"} :body "method not allowed"}))))
      (catch Exception e
        (respond-json (or (:status (ex-data e)) 400) {"error" (or (ex-message e) (str e))})))))))
