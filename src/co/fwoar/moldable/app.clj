(ns co.fwoar.moldable.app
  "The framework as an application by itself: a project directory, and a handler
  that serves it.

    <project>/ui/<name>.edn, ui/components/<tag>.edn   its UIs (co.fwoar.moldable.store)
    <project>/ui/shell.edn          its frame — the routes, the place a UI is shown —
                                    when it has made one (else the framework's)
    <project>/graph/schema.json     its attributes (else the framework's few)
    <project>/graph/base/*.json     transactions taken as they are, in name order
    <project>/graph/authored/*.json transactions that are validated, in name order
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
            [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.api :as api]
            [co.fwoar.moldable.graph :as g]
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
             :link-attr    :object/links})
  (store/configure! {:dir (fn [] (io/file root "ui"))
                     :declare-hint "assert it as a type ({\":type/name\" …}) in a transaction under graph/"}))

;; ------------------------------------------------------------------ the graph

(defn- json-files [^File dir]
  (sort-by #(.getName ^File %)
           (for [^File f (or (seq (.listFiles dir)) []) :when (and (.isFile f) (str/ends-with? (.getName f) ".json"))] f)))

(defonce ^:private built (atom nil)) ; [stamp snapshot]

(defn snapshot
  "The project's graph -> {:db :schema :built :warnings}, built from its files
  (and again only when one has changed)."
  [^File root]
  (let [schema-file (io/file root "graph" "schema.json")
        base        (json-files (io/file root "graph" "base"))
        authored    (json-files (io/file root "graph" "authored"))
        stamp       (vec (for [^File f (concat [schema-file] base authored)]
                           [(.getPath f) (.lastModified f) (.length f)]))]
    (if (= stamp (first @built))
      (second @built)
      (let [schema (json/read-str (if (.isFile schema-file) (slurp schema-file) (resource-text "app/schema.json")))
            {:keys [db warnings]}
            (g/build-db {:schema   schema
                         :base     (mapv #(json/read-str (slurp %)) base)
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
       (binding [store/*given* {:text (fn [ref] (some-> (d/entity (:db @snap) [:object/id ref]) :object/text))}]
       (let [_ nil
            req  (delay (json-map (if (string? body) body (some-> body (slurp :encoding "UTF-8")))))]
        (case request-method
          :get
          (cond
            (= uri "/moldable.js")  (asset "moldable.js" "text/javascript; charset=utf-8")
            (= uri "/moldable.css") (asset "moldable.css" "text/css; charset=utf-8")
            ;; whoever can reach the application designs it; it asks no model
            (= uri "/api/session")  (respond-json 200 {"ops" ["design"]})
            (= uri "/api/models")   (respond-json 200 {"default" "" "models" []})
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
            "/api/ui-save"
            (respond-json 200 (store/save! (str (get @req "name" "")) (str (get @req "source" ""))))
            "/api/ui-applicable"
            (if-let [out (store/applicable @snap (str (get @req "name" "")) (str (get @req "source" ""))
                                           (filter string? (get @req "objects")) nil)]
              (respond-json 200 out)
              (respond-json 404 {"error" "no such UI"}))
            (respond-json 404 {"error" "unknown endpoint"}))

          {:status 405 :headers {"Content-Type" "text/plain"} :body "method not allowed"}))))
      (catch Exception e
        (respond-json (or (:status (ex-data e)) 400) {"error" (or (ex-message e) (str e))})))))
