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
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.import :as import]
            [co.fwoar.moldable.meta :as meta]
            [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.prompt :as prompt]
            [co.fwoar.moldable.plugin :as plugin]
            [co.fwoar.moldable.store :as store]
            [co.fwoar.moldable.ui :as ui]
            [datascript.core :as d])
  (:import (java.io File)
           (java.net URLDecoder)))

(defn- resource-text [name] (some-> (io/resource (str "co/fwoar/moldable/" name)) (slurp :encoding "UTF-8")))

;; ---------------------------------------------------------------- the objects

(defn- describe [db eid]
  (let [e (d/entity db eid)]
    {:eid    eid
     :ref    (:object/id e)
     :title  (or (not-empty (:object/title e)) (:type/name e) (some-> (:attr/ident e) str)
                 (:object/id e) (str "#" eid))
     :ns     (cond (:object/id e) (or (:object/type e) "object")
                   (:type/name e) "type"
                   (:attr/ident e) "attr")
     :exists true}))

(defn standalone!
  "Tell the framework that the application is this one: its objects are the
  entities with an :object/id, and its UIs are in `root`/ui."
  [^File root]
  (g/adapt! {:ident        :object/id
             :entid        (fn [db ref] (d/entid db [:object/id ref]))
             :object?      (fn [db eid] (some? (:object/id (d/entity db eid))))
             :describe     describe
             :primary-type (fn [db eid] (or (:object/type (d/entity db eid)) "entity"))
             :href         (fn [ref] (str "/ui/inspect?path=" (java.net.URLEncoder/encode (str ref) "UTF-8")))
             :link-attr    :object/links
             ;; a view's query is explored on the query screen (ui/query), where it is
             ;; written out to change and run (what it was given as input is not carried)
             :explorer-href (fn [src _inputs _view]
                              (str "/ui/query?q=" (java.net.URLEncoder/encode (str "=" src) "UTF-8")))})
  (store/configure! {:dir (fn [] (io/file root "ui"))
                     ;; the UIs the application comes with: importing data
                     :builtin (builtin/documents)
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
  "The file kept under data/ by that name, or nil: a plain name ending .csv or
  .json, so a name from a request addresses nothing else."
  ^File [^File root name]
  (when (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*\.(?i:csv|json)" (str name))
    (io/file root "data" (str name))))

(defn- mappings
  "The mappings under graph/imports/, in name order -> [mapping ...]."
  [^File root]
  (vec (keep #(try (json/read-str (slurp % :encoding "UTF-8")) (catch Exception _ nil))
             (json-files (io/file root "graph" "imports")))))

(defn- imported
  "What the mappings make of the files -> {:entities [...] :attributes {\":attr\"
  kind} :types #{name}}."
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
         "sample"  (into {} (for [c columns :let [v (some #(get % c) rows)] :when v]
                              [c (if (> (count v) 60) (str (subs v 0 60) "…") v)]))
         "suggest" (import/suggest t name)}))))

(defn- settled
  "A form's fields ({\"type\" \"id\" \"title\" \"use:<column>\" \"attr:<column>\"
  \"as:<column>\"}) as what `import/mapping-of` takes, the columns in the file's order."
  [columns form]
  {"type"    (get form "type")
   "id"      (get form "id")
   "title"   (get form "title")
   "columns" (vec (for [c columns]
                    {"column" c
                     "attr"   (get form (str "attr:" c))
                     "as"     (get form (str "as:" c))
                     "use"    (true? (get form (str "use:" c)))}))})

(declare snapshot)

(defn import!
  "Write the mapping a person settled on for a file kept under data/, and say
  what the graph now has of it -> {\"file\" \"type\" \"count\"}."
  [^File root name form]
  (let [f (or (data-file root name) (throw (ex-info "a file to import is a .csv or .json" {:status 400})))]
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
  [^File root {:strs [ident kind many unique doc]}]
  (let [ident (ident-of ident)]
    (write-json! (io/file root "graph" "schema.json")
                 (assoc (own-schema root) ident
                        (cond-> {":graph/layer" "authored"}
                          (= "ref" kind)    (assoc ":db/valueType" ":db.type/ref")
                          (true? many)      (assoc ":db/cardinality" ":db.cardinality/many")
                          (true? unique)    (assoc ":db/unique" ":db.unique/identity")
                          (seq (str doc))   (assoc ":graph/doc" (str doc)))))
    {"ident" ident}))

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
      {"value" (or id (str "#" v)) "json" (json/write-str (if id [":object/id" id] v) :escape-slash false)})
    {"value" (if (keyword? v) (str v) (str v))
     "json"  (json/write-str (if (keyword? v) (str v) v) :escape-slash false :escape-unicode false)}))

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
                         :when (not= a :object/id)]
                     (merge {"attr" (str a)
                             ;; what follows from the rest is not retracted here
                             "fixed" (= "derived" (get-in (:schema snap) [(str a) ":graph/layer"]))}
                            (shown db (ref? a) (:v datom)))))
     "attributes" (vec (for [[ident spec] (sort-by key (:schema snap))
                             :when (and (not= "derived" (get spec ":graph/layer"))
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
      (let [{:keys [entities attributes types]} (imported root)
            ;; the moldable UI itself, as objects: each a part of it, of the type its kind is
            parts  (meta/transaction (fn [ident kind title] [[":object/id" ident] [":object/type" kind] [":object/title" title]]))
            schema (into (merge (json/read-str (if (.isFile schema-file) (slurp schema-file) (resource-text "app/schema.json")))
                                (meta/schema "base"))
                         ;; what the mappings assert is in the schema with them
                         (for [[a kind] attributes]
                           [a (cond-> {":graph/layer" "base" ":graph/doc" "imported"}
                                (= "ref" kind) (assoc ":db/valueType" ":db.type/ref"))]))
            {:keys [db warnings]}
            (g/build-db {:schema   schema
                         :base     (cond-> (conj (mapv #(json/read-str (slurp %)) base)
                                                 (into (vec (for [k meta/kinds] {":type/name" k})) parts))
                                     ;; the imported rows: their types, then the objects
                                     (seq entities) (conj (into (vec (for [t types] {":type/name" t})) entities)))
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
            {:keys [regions]} (ui/render snapshot doc {:library (:components (store/library))})]
        {"html" (get regions "shell" "") "table" (ui/table doc (:db snapshot))}))))

(defn page
  "The one page of the application: its frame, the command table the routes run
  on, the styles and the script."
  [^File root]
  (let [{:strs [html table]} (frame (snapshot root))]
    (str "<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">"
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
         "<title>" (esc (.getName (.getCanonicalFile root))) "</title>"
         "<link rel=\"stylesheet\" href=\"/moldable.css\"></head>\n"
         "<body class=\"moldable-app\"><div id=\"shell\">" html "</div>\n"
         "<script type=\"application/json\" id=\"shell-ui\">"
         (str/replace (json/write-str {"table" table}) "</" "<\\/")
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

(defn handler
  "The application in `root` -> (fn [request]) -> response. What the framework's
  client asks for is answered here: a UI drawn (GET /api/ui/<name>), the
  designer's working copy (POST /api/ui-draft), saving (POST /api/ui-save), the
  graph's functions (GET /api/graph); any other address is the page."
  [^File root]
  (standalone! root)
  ;; the project's plugins: the server's are loaded now, the browser's sent to the page
  (plugin/load-dir! (io/file root "plugins"))
  (fn [{:keys [request-method uri query-string body]}]
    (try
      (let [q    (query-map query-string)
            snap (delay (snapshot root))]
       ;; an object's text (what :markdown draws of it) is its :object/text
       (binding [store/*given* {;; an object's text is what it holds for the attribute the schema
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
            req  (delay (json-map (if (string? body) body (some-> body (slurp :encoding "UTF-8")))))]
        (case request-method
          :get
          (cond
            (= uri "/moldable.js")  (asset "moldable.js" "text/javascript; charset=utf-8")
            (= uri "/moldable.css") (asset "moldable.css" "text/css; charset=utf-8")
            ;; whoever can reach the application designs it — and may ask a model, where
            ;; there is one to choose (a provider the environment activated)
            (= uri "/api/session")  (respond-json 200 {"ops" (cond-> ["design"]
                                                               (seq (get (models/catalog) "models")) (conj "ask"))})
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
              (if-let [out (store/page @snap name (json-map (get q "state")) nil)]
                (respond-json 200 out)
                (respond-json 404 {"error" (str "no UI called " name)})))
            (= uri "/api/ui-accept")
            (if-let [out (store/accept @snap (get q "command") (json-map (get q "args")))]
              (respond-json 200 out)
              (respond-json 404 {"error" "no view accepts that command"}))
            (= uri "/api/ui-editor")
            (if-let [out (store/editor @snap (get q "kind") (not-empty (get q "value")))]
              (respond-json 200 out)
              (respond-json 404 {"error" "no view edits that kind of value"}))
            (= uri "/api/graph")
            (respond-json 200 {"result" (api/graph-call @snap (get q "fn")
                                                         (let [a (try (json/read-str (get q "args" "[]")) (catch Exception _ []))]
                                                           (if (sequential? a) a []))
                                                         nil)})
            (str/starts-with? uri "/api/") (respond-json 404 {"error" "unknown endpoint"})
            :else {:status 200 :headers {"Content-Type" "text/html; charset=utf-8" "Cache-Control" "no-cache"}
                   :body (page root)})

          :post
          (case uri
            "/api/ui-draft"
            (respond-json 200 (store/draft @snap (str (get @req "source" ""))
                                           (filter sequential? (get @req "commands"))
                                           (let [st (get @req "state")] (if (map? st) st {}))
                                           nil))
            ;; a model's proposal for the working copy. The request names its model — the
            ;; one chosen in the picker beside the prompt: with none it is refused
            "/api/ui-prompt"
            (let [model (str (get @req "model" ""))
                  ask   (models/asker model)]
              (respond-json 200 (store/prompt @snap (str (get @req "source" ""))
                                              {:request  (str (get @req "prompt" ""))
                                               :selected (let [p (get @req "selected")] (when (sequential? p) (vec p)))
                                               :model    model
                                               :state    (let [st (get @req "state")] (if (map? st) st {}))}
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
            "/api/ui-save"
            (respond-json 200 (store/save! (str (get @req "name" "")) (str (get @req "source" ""))))
            ;; a file to import, kept as it was given (data/<name>): what was there by
            ;; that name is replaced, which is how the data is brought up to date
            "/api/import-file"
            (let [name (get q "name")
                  f    (or (data-file root name)
                           (throw (ex-info "a file to import is a .csv or .json, plainly named" {:status 400})))]
              (.mkdirs (.getParentFile f))
              (with-open [out (io/output-stream f)]
                (if (string? body) (.write out (.getBytes ^String body "UTF-8")) (io/copy body out)))
              (respond-json 200 (preview root name)))
            ;; the mapping settled on in the :import component: written, and the graph built with it
            "/api/import"
            (respond-json 200 (import! root (str (get @req "file" "")) (let [f (get @req "form")] (if (map? f) f {}))))
            ;; the graph edited: an attribute of the schema, a fact asserted or retracted
            "/api/schema"
            (respond-json 200 (cond (map? (get @req "set")) (set-attribute! root (get @req "set"))
                                    (get @req "remove")     (remove-attribute! root (get @req "remove"))
                                    :else (throw (ex-info "set or remove?" {:status 400}))))
            "/api/facts"
            (respond-json 200 (cond (map? (get @req "assert"))  (assert-fact! root @snap (get @req "assert"))
                                    (map? (get @req "retract")) (retract-fact! root (get @req "retract"))
                                    :else (throw (ex-info "assert or retract?" {:status 400}))))
            "/api/ui-applicable"
            (if-let [out (store/applicable @snap (str (get @req "name" "")) (str (get @req "source" ""))
                                           (filter string? (get @req "objects")) nil)]
              (respond-json 200 out)
              (respond-json 404 {"error" "no such UI"}))
            (respond-json 404 {"error" "unknown endpoint"}))

          {:status 405 :headers {"Content-Type" "text/plain"} :body "method not allowed"}))))
      (catch Exception e
        (respond-json (or (:status (ex-data e)) 400) {"error" (or (ex-message e) (str e))})))))
