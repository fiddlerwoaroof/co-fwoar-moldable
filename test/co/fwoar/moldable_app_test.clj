(ns co.fwoar.moldable-app-test
  "The framework as an application by itself (co.fwoar.moldable.app): an empty
  directory is a project, and what the client asks of it is answered. (Its own
  test namespace, run by itself: the application sets the framework's host.)"
  (:require [clojure.data.json :as json]
            [co.fwoar.moldable.db :as d]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.api :as api]
            [co.fwoar.moldable.app :as app]
            [co.fwoar.moldable.cap :as cap]
            [co.fwoar.moldable.change :as change]
            [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.plugin :as plugin]
            [co.fwoar.moldable.run :as run]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "moldable" (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest an-empty-directory-is-an-application
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        get* (fn [uri & [qs]] (h {:request-method :get :uri uri :query-string qs}))
        post (fn [uri body] (h {:request-method :post :uri uri :body (json/write-str body)}))
        body (fn [r] (json/read-str (:body r)))]
    (try
      (testing "its page is the framework's frame: the routes, the place a UI is put, the script"
        (let [{:keys [status body]} (get* "/")]
          (is (= 200 status))
          (is (str/includes? body "data-behaviour=\"router\""))
          (is (str/includes? body "<main id=\"article\"></main>"))
          (is (str/includes? body "id=\"shell-ui\""))
          (is (str/includes? body "src=\"/moldable.js\""))))
      (testing "it has no UI yet (which is what opens the designer), and whoever reaches it may design"
        (is (= [["browse" true] ["describe" true] ["designer" true] ["facts" true] ["guide" true] ["import" true] ["inspect" true] ["layout" true] ["moldable" true] ["outbox" true] ["query" true] ["schema" true] ["uis" true]] (map (juxt #(get % "name") #(get % "builtin")) (get (body (get* "/api/ui")) "uis")))
            "none of its own: only what the framework comes with")
        (is (= ["designer"] (keep #(when (get % "browser") (get % "name")) (get (body (get* "/api/ui")) "uis")))
            "the designer's frame is listed as a part of a browser tool: a port lists it not")
        (is (some #{"table"} (map #(subs (get % "tag") 1) (get (body (get* "/api/ui")) "components"))))
        (is (= {"auth" false "signed_in" false "ops" ["read" "edit" "design"]} (body (get* "/api/session"))))
        (is (= 404 (:status (get* "/api/ui/main")))))
      (testing "a working copy is drawn, saved, and then shown"
        (let [source "{:ui/title \"Main\" :ui/layout [:stack {} [:heading {} \"Hello\"]]}"
              draft  (body (post "/api/ui-draft" {"source" source "commands" [["set-title" "Home"]] "state" {}}))]
          (is (str/includes? (get draft "html") "Hello"))
          (is (str/includes? (get draft "source") "\"Home\""))
          (is (= {"name" "main" "problems" 0 "warnings" 0} (body (post "/api/ui-save" {"name" "main" "source" (get draft "source")}))))
          (is (.isFile (io/file root "ui" "main.edn")))
          (is (= [["browse" true] ["describe" true] ["designer" true] ["facts" true] ["guide" true] ["import" true] ["inspect" true] ["layout" true] ["main" nil] ["moldable" true] ["outbox" true] ["query" true] ["schema" true] ["uis" true]] (map (juxt #(get % "name") #(get % "builtin")) (get (body (get* "/api/ui")) "uis"))))
          (let [page (body (get* "/api/ui/main"))]
            (is (= "Home" (get page "title")))
            (is (str/includes? (get page "html") "Hello")))
          (testing "and as a pane tree, for a port that draws natively"
            (let [tree (body (get* "/api/ui/main" "format=panes"))]
              (is (= ["main" "Home"] [(get tree "name") (get tree "title")]))
              (is (string? (get-in tree ["root" "tag"])))
              (is (not (contains? tree "html")))
              (is (nil? (get-in tree ["root" "token"])) "asked for no tokens, it says none")))
          (testing "and for a port that keeps panes: each says its token, and one it holds is left out"
            (let [tree  (body (get* "/api/ui/main" "format=panes&tokens=1"))
                  token (get-in tree ["root" "token"])]
              (is (= "root" (get-in tree ["root" "uid"])))
              (is (string? token))
              (is (= {"uid" "root" "token" token "reuse" true}
                     (get (body (post "/api/ui-panes" {"name" "main" "state" {} "known" {"root" token}})) "root")))
              (is (= "stack" (get-in (body (post "/api/ui-panes" {"name" "main" "state" {} "known" {"root" "0:0"}}))
                                     ["root" "tag"]))
                  "a token that is not the pane's: the pane is sent")
              (is (= 404 (:status (post "/api/ui-panes" {"name" "nothing" "state" {}}))))))))
      (testing "its graph is built from its files, and asked by name"
        (.mkdirs (io/file root "graph" "authored"))
        (spit (io/file root "graph" "authored" "0001.json")
              (json/write-str [{":type/name" "person"}
                               {":object/id" "ada" ":object/title" "Ada" ":object/type" "person"}]))
        (is (= [["ada"]] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode
                                                                         (json/write-str ["[:find ?i :where [?e :object/type \"person\"] [?e :object/id ?i]]"])
                                                                         "UTF-8"))))
                              "result")))
        (testing "and served whole, for a client that draws on its own"
          (let [snap (body (get* "/graph.json" nil))
                db   (d/from-serializable (get snap "db"))]
            (is (= #{["ada"]} (d/q '[:find ?i :where [?e :object/type "person"] [?e :object/id ?i]] db)))
            (is (map? (get snap "schema"))))))
      (testing "data is imported: the file kept as it is, a mapping suggested, corrected and written, the graph built from both"
        (let [csv "id,name,born,alive\n1,Ada Lovelace,1815,false\n2,Grace Hopper,1906,false\n3,Barbara Liskov,1939,true\n"
              up  (fn [uri qs text] (h {:request-method :post :uri uri :query-string qs :body text}))
              pre (body (up "/api/import-file" "name=people.csv" csv))]
          (is (= csv (slurp (io/file root "data" "people.csv"))) "kept verbatim")
          (is (= ["id" "name" "born" "alive"] (get pre "columns")))
          (is (= 3 (get pre "count")))
          (is (= {"type" "people" "id" "id" "title" "name"} (select-keys (get pre "suggest") ["type" "id" "title"])))
          (is (= ["long" "string" "long" "bool"] (mapv #(get % "as") (get-in pre ["suggest" "columns"]))))
          (is (= 400 (:status (up "/api/import-file" "name=../x.csv" "a\n"))) "only a plain .csv or .json name")
          (testing "the import UI comes with the application, and shows the mapping for the file its slot holds"
            (is (some #{"import"} (map #(get % "name") (get (body (get* "/api/ui")) "uis"))))
            (let [html (get (body (get* "/api/ui/import" (str "state=" (java.net.URLEncoder/encode "{\"file\":\"=people.csv\"}" "UTF-8")))) "html")]
              (is (str/includes? html "data-file-command"))
              (is (str/includes? html "data-field=\"attr:born\" value=\":people/born\""))
              (is (str/includes? html "people.csv · 3 rows"))
              (is (str/includes? html "data-form-command=\"[&quot;import-data&quot;,&quot;people.csv&quot;]\""))))
          (let [out (body (post "/api/import" {"file" "people.csv"
                                               "form" {"type" "scientist" "id" "id" "title" "name"
                                                       "use:id" false "use:name" true "use:born" true "use:alive" false
                                                       "attr:name" ":person/name" "attr:born" ":person/born" "attr:alive" ":person/alive"
                                                       "as:name" "string" "as:born" "long" "as:alive" "bool"}}))]
            (is (= {"file" "people.csv" "type" "scientist" "count" 3} out))
            (is (.isFile (io/file root "graph" "imports" "people.json")))
            (let [q (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))]
              (is (= [["scientist:2" "Grace Hopper" 1906]]
                     (q "[:find ?i ?t ?b :where [?e :person/born ?b] [(= ?b 1906)] [?e :object/id ?i] [?e :object/title ?t]]")))
              (is (= [] (q "[:find ?e :where [?e :person/alive _]]")) "a column not kept is not imported")
              (testing "a newer file in its place brings the data up to date"
                (Thread/sleep 1100) ; the file's time is what says it changed
                (spit (io/file root "data" "people.csv") (str csv "4,Katherine Johnson,1918,false\n"))
                (is (= [[4]] (q "[:find (count ?e) :where [?e :object/type \"scientist\"]]"))))))))
      (testing "a JSON file is a table too"
        (let [pre (body (h {:request-method :post :uri "/api/import-file" :query-string "name=books.json"
                            :body (json/write-str {"books" [{"isbn" "1" "title" "SICP" "year" 1985}
                                                            {"isbn" "2" "title" "PAIP" "year" 1992 "tags" ["lisp" "ai"]}]})}))]
          (is (= ["isbn" "title" "year" "tags"] (get pre "columns")))
          (is (= 2 (get pre "count")))
          (is (= "lisp · ai" (get-in pre ["sample" "tags"])) "a list is a cell of several values (044be8f3)")))
      (testing "the graph is edited by writing the files it is built from: an attribute, a fact asserted, a fact retracted"
        (let [q    (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))
              draw (fn [name state] (get (body (get* (str "/api/ui/" name) (str "state=" (java.net.URLEncoder/encode (json/write-str state) "UTF-8")))) "html"))]
          (is (= {"ident" ":book/pages"} (body (post "/api/schema" {"set" {"ident" "book/pages" "kind" "value" "doc" "how long it is"}}))))
          (is (= {"ident" ":book/author"} (body (post "/api/schema" {"set" {"ident" ":book/author" "kind" "ref" "many" true}}))))
          (is (= 400 (:status (post "/api/schema" {"set" {"ident" "no slash"}}))))
          (let [file (json/read-str (slurp (io/file root "graph" "schema.json")))]
            (is (= {":graph/layer" "authored" ":graph/doc" "how long it is"} (get file ":book/pages")))
            (is (= {":graph/layer" "authored" ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many"} (get file ":book/author")))
            (is (contains? file ":object/id") "the framework's own attributes are kept with it"))
          (let [html (draw "schema" {})]
            (is (str/includes? html ":book/pages"))
            (is (str/includes? html "data-command=\"[&quot;schema-remove&quot;,&quot;:book/pages&quot;]\"") "its own attribute can be taken away")
            (is (not (str/includes? html "[&quot;schema-remove&quot;,&quot;:object/id&quot;]")) "the framework's cannot"))
          (is (re-matches #"\d{4}-assert\.json" (get (body (post "/api/facts" {"assert" {"ref" "book:sicp" "attr" ":book/pages" "value" "657"}})) "file")))
          (post "/api/facts" {"assert" {"ref" "book:sicp" "attr" ":object/title" "value" "SICP"}})
          (post "/api/facts" {"assert" {"ref" "book:sicp" "attr" ":book/author" "value" "ada"}})
          (is (= 400 (:status (post "/api/facts" {"assert" {"ref" "book:sicp" "attr" ":nope/x" "value" "1"}}))))
          (is (= [["SICP" 657 "ada"]] (q "[:find ?t ?p ?a :where [?b :object/id \"book:sicp\"] [?b :object/title ?t] [?b :book/pages ?p] [?b :book/author ?w] [?w :object/id ?a]]"))
              "a number where it reads as one; an object where the attribute holds one")
          (let [html (draw "facts" {"object" "=book:sicp"})]
            (is (str/includes? html "<td class=\"mono\">:book/pages</td><td>657</td>"))
            (is (str/includes? html "[&quot;fact-retract&quot;,&quot;book:sicp&quot;,&quot;:book/pages&quot;,&quot;657&quot;]"))
            (is (str/includes? html "<option value=\":book/pages\">")))
          (post "/api/facts" {"retract" {"ref" "book:sicp" "attr" ":book/pages" "json" "657"}})
          (post "/api/facts" {"retract" {"ref" "book:sicp" "attr" ":book/author" "json" "[\":object/id\",\"ada\"]"}})
          (is (= [] (q "[:find ?p :where [?b :object/id \"book:sicp\"] [?b :book/pages ?p]]")))
          (is (= [] (q "[:find ?w :where [?b :object/id \"book:sicp\"] [?b :book/author ?w]]")))
          (is (= ["0001.json" "0002-assert.json" "0003-assert.json" "0004-assert.json" "0005-retract.json" "0006-retract.json"]
                 (sort (map #(.getName %) (.listFiles (io/file root "graph" "authored")))))
              "each change is one more transaction, in order")
          (post "/api/schema" {"remove" ":book/pages"})
          (is (not (contains? (json/read-str (slurp (io/file root "graph" "schema.json"))) ":book/pages")))))
      (testing "the screens are linked, and the graph can be browsed: its types, an object, a query"
        (let [draw (fn [name state] (body (get* (str "/api/ui/" name) (str "state=" (java.net.URLEncoder/encode (json/write-str state) "UTF-8")))))
              frame (:body (get* "/"))]
          (is (str/includes? frame "<nav class=\"moldable-nav\" data-follows=\"route/current\">"))
          (is (str/includes? frame "<a href=\"/ui/browse\" data-key=\"ui:browse\">Browse</a>"))
          (doseq [n ["browse" "inspect" "query" "facts" "schema" "import" "moldable"]]
            (is (= [] (get (draw n {}) "problems")) (str n " is a sound document")))
          (let [html (get (draw "browse" {"type" "=scientist"}) "html")]
            (is (str/includes? html "data-pt=\"kind\"") "a type is something to click")
            (is (str/includes? html "href=\"/ui/inspect?path=scientist%3A2\"") "an object leads to its screen")
            (is (str/includes? html "Grace Hopper")))
          (testing "the attributes are discovered from the data: those the objects of the type carry, and what they hold for one"
            (let [html (get (draw "browse" {"type" "=scientist" "attribute" "=:person/born"}) "html")]
              (is (str/includes? html "data-pt=\"attribute\"") "an attribute is something to click")
              (is (re-find #"data-pobj=\":person/born\"[^<]*<code[^>]*>:person/born</code></span></td><td>4</td>" html) "born, on all four")
              (is (str/includes? html ">1906<") "and what each holds for it")
              (is (not (str/includes? html ":book/pages")) "not the attributes of other things")))
          (is (str/includes? (get (draw "browse" {}) "html") "href=\"/ui/query?q=%3D%5B%3Afind")
              "a view's query opens on the query screen")
          (let [html (get (draw "inspect" {"path" "book:sicp"}) "html")]
            (is (str/includes? html "<td class=\"mono\">:object/title</td><td>SICP</td>")))
          (let [html (get (draw "query" {"q" "=[:find ?t :where [?e :object/title ?t] [?e :object/type \"scientist\"]]"}) "html")]
            (is (str/includes? html "Barbara Liskov"))
            (is (str/includes? html "data-submit-command")))
          (is (str/includes? (get (draw "query" {"q" "=[:find ?t :where"}) "html") "query error"))))
      (testing "the UI itself is in the graph: documents, views, components, commands and capabilities are objects, and what is made of what can be asked"
        (let [q (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))]
          (is (= #{"document" "view" "component" "command" "capability"}
                 (set (map first (q "[:find ?k :where [?e :moldable/kind ?k]]")))))
          (is (= [["Home"]] (q "[:find ?t :where [?d :moldable/ident \"document:main\"] [?d :object/title ?t]]"))
              "the project's own document, an object with a title")
          (is (some #{["document:browse" "component:table"]}
                    (q "[:find ?d ?c :where [?x :moldable/uses ?y] [?x :moldable/ident ?d] [?y :moldable/ident ?c]]"))
              "a document is made of components")
          (is (some #{["component:markdown" "capability:page"]}
                    (q "[:find ?c ?n :where [?x :moldable/needs ?y] [?x :moldable/ident ?c] [?y :moldable/ident ?n]]")))
          (is (= [["view:object-facts" "entity"]] (q "[:find ?i ?t :where [?v :moldable/title \"Facts\"] [?v :moldable/ident ?i] [?v :moldable/presents ?t]]")))
          (is (some #{["document"]} (q "[:find ?t :where [?e :object/id \"document:browse\"] [?e :entity/isa ?t]]"))
              "and so browsable with everything else")))
      (testing "the list of UIs is a document over those objects: what the address of no UI in particular shows"
        (let [q    (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))
              page (body (get* "/api/ui/uis"))
              html (str/replace (get page "html") #" data-presents=\"[^\"]*\"" "")] ; (what its regions present: moldable-test)
          (testing "what it reads is in the graph: what a document is an example of, where it is shown, the props a component must be given"
            (is (some #{["document:moldable" "component:graph"]}
                      (q "[:find ?d ?c :where [?x :moldable/exemplifies ?y] [?x :moldable/ident ?d] [?y :moldable/ident ?c]]")))
            (is (some #{["document:uis" "view:document-brief"]}
                      (q "[:find ?d ?c :where [?x :moldable/exemplifies ?y] [?x :moldable/ident ?d] [?y :moldable/ident ?c]]"))
                "a view is exemplified as a component is")
            (is (= [["/ui/browse"]] (q "[:find ?a :where [?d :moldable/ident \"document:browse\"] [?d :moldable/address ?a]]"))
                "an address by the frame's route table")
            (is (= [["source"]] (q "[:find ?p :where [?c :moldable/ident \"component:table\"] [?c :moldable/required ?p]]"))))
          (is (= [] (get page "problems")))
          (is (= "UIs" (get page "title")))
          (testing "each document in brief: a link to where it is shown, its file, what it is for"
            (is (str/includes? html "<li><div class=\"ui-stack ui-brief\"><a class=\"ui-link\" href=\"/ui/browse\">Browse</a><span class=\"ui-label\">ui/browse.edn</span><p>What is in the graph"))
            (is (str/includes? html "<a class=\"ui-link\" href=\"/ui/main\">Home</a><span class=\"ui-label\">ui/main.edn</span>")
                "the project's own among them"))
          (testing "the internal ones folded away, and how many they are said"
            (is (re-find #"<details class=\"ui-details ui-internal\"><summary>Templates &amp; views \(\d+\)</summary>" html))
            (is (re-find #"(?s)<details class=\"ui-details ui-internal\">.*href=\"/ui/describe\"" html))
            (is (not (re-find #"(?s)href=\"/ui/describe\".*<details class=\"ui-details ui-internal\">" html))))
          (testing "the ways to a new one are commands: what each lacks it asks for"
            (is (re-find #"<button class=\"ui-button ui-disabled\" data-command=\"\[&quot;ask-for-ui&quot;\]\" data-command-disabled=\"\" aria-disabled=\"true\" disabled data-command-hint=\"[^\"]+\" title=\"[^\"]+\">Ask for a UI…</button>" html)
                "drawn disabled from the first, saying what would enable it: there is no model here to ask (ticket:91b3073d, facts#1c19c138)")
            (is (str/includes? html "<button class=\"ui-button\" data-command=\"[&quot;design-ui&quot;]\">Design a new UI…</button>"))
            (is (= [["name" "any"]] (get-in page ["table" "commands" "design-ui" "args"])))
            (is (= ["design"] (get-in page ["table" "commands" "design-ui" "ops"])) "only for a session that may design")
            (is (= ["design" "ask"] (get-in page ["table" "commands" "ask-for-ui" "ops"]))))
          (testing "the components and the views, each with its props (* required) and the documents that are examples of it"
            (is (re-find #"data-pobj=\"component:table\"[^<]*(<span[^>]*>[^<]*</span>)?table</a></td><td>view</td><td>the result as a sortable table</td><td><span class=\"ui-label\">[^<]*source\*[^<]*</span></td><td>(<a class=\"ui-link\" href=\"/ui/[a-z]+\">[a-z]+</a>(, )?)*<a class=\"ui-link\" href=\"/ui/moldable\">moldable</a>" html))
            (is (re-find #"data-pobj=\"view:document-brief\"[^<]*(<span[^>]*>[^<]*</span>)?In brief</a></td><td>document-brief</td><td>moldable</td>" html))
            (is (str/includes? html "<a class=\"ui-link\" href=\"/ui/uis\">uis</a>") "this document an example of what it is made of"))
          (testing "a part of the UI is clicked for the inspector, where its views are"
            (is (some #(= {"from" "moldable" "gesture" "select" "command" ["inspect" "object"]}
                          (select-keys % ["from" "gesture" "command"]))
                      (get-in page ["table" "translators"]))))
          (testing "and as a pane tree, for a port that draws natively"
            (let [tree (body (get* "/api/ui/uis" "format=panes"))
                  item (get-in tree ["root" "children" 1 "items" 0])]
              (is (= "UIs" (get tree "title")))
              (is (= "document-brief" (get item "view")))
              (is (= {"tag" "link" "address" "/ui/browse" "label" "Browse"}
                     (select-keys (get-in item ["pane" "children" 0]) ["tag" "address" "label"])))
              (is (re-matches #"Templates & views \(\d+\)" (get-in tree ["root" "children" 2 "summary"])))))))
      (testing "the views ask the graph what an attribute is for: an object's text is what it holds for the attribute whose role is text"
        (let [q (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))]
          (is (= [[":object/text"]] (q "[:find ?a :where [?s :attr/role \"text\"] [?s :attr/ident ?a]]")))
          (post "/api/facts" {"assert" {"ref" "book:sicp" "attr" ":object/text" "value" "# Wizards\n\nA *book*."}})
          (let [html (get (body (get* "/api/ui/inspect" (str "state=" (java.net.URLEncoder/encode "{\"path\":\"book:sicp\"}" "UTF-8")))) "html")]
            (is (str/includes? html "data-tab=\"object-text\"") "the Text view applies")
            (is (str/includes? html "<em>book</em>")))
          (let [html (get (body (get* "/api/ui/inspect" (str "state=" (java.net.URLEncoder/encode "{\"path\":\"scientist:1\"}" "UTF-8")))) "html")]
            (is (not (str/includes? html "data-tab=\"object-text\"")) "and not where there is no text"))
          (testing "an inspector works out the view it shows; another is asked for when its tab is chosen — its data, or its drawing (ticket:c9519085)"
            (let [state  {"path" "book:sicp"}
                  html   (get (body (get* "/api/ui/inspect" (str "state=" (java.net.URLEncoder/encode (json/write-str state) "UTF-8")))) "html")
                  later  (map second (re-seq #"data-tab=\"([^\"]+)\" hidden data-pending=\"1\"></div>" html))
                  asking {"name" "inspect" "state" state "object" "book:sicp" "view" (first later)}
                  data   (body (post "/api/ui-view" asking))
                  drawn  (body (post "/api/ui-view" (assoc asking "draw" true)))]
              (is (seq later) "the views it did not work out")
              (is (str/includes? html "data-ref=\"book:sicp\""))
              (is (= #{"snapshot" "answers" "calls" "given" "source" "stamp" "frame"} (set (keys data))))
              (is (not (contains? (body (post "/api/ui-view" (assoc asking "have" (get data "stamp")))) "frame"))
                  "the library and the schema come once")
              (is (= ["html"] (keys drawn)))
              (is (str/includes? (get drawn "html") "ui-design-link"))
              (is (= 404 (:status (post "/api/ui-view" (assoc asking "view" "no-such-view")))))))))
      (testing "a project's own frame takes the framework's place"
        (spit (io/file root "ui" "shell.edn")
              "{:ui/title \"Shell\" :ui/layout [:region {:name \"shell\"} [:place {:name \"mine\"}] [:place {:name \"article\" :role \"main\"}]]}")
        (is (str/includes? (:body (get* "/")) "<div id=\"mine\"></div>")))
      (finally
        (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))

(deftest a-model-is-asked-only-when-chosen
  ;; with a provider active there are models to choose from — Haiku to begin with — and
  ;; the designer may ask; a request that names no model is refused, never given a default
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        get* (fn [uri] (json/read-str (:body (h {:request-method :get :uri uri}))))
        post (fn [uri body] (h {:request-method :post :uri uri :body (json/write-str body)}))
        body (fn [r] (json/read-str (:body r)))
        sent (atom [])
        source "{:ui/title \"Main\" :ui/layout [:stack {} [:heading {} \"Hello\"]]}"]
    (try
      (is (= {"default" "" "models" []} (get* "/api/models")) "no provider, no model")
      (is (= ["read" "edit" "design"] (get (get* "/api/session") "ops")) "no model, nothing to ask")
      ;; a stand-in for the Anthropic provider: what it is sent is kept, nothing leaves the process
      (binding [plugin/*plugin* "anthropic"]
        (models/provider! "anthropic"
                          {:chat-stream (fn [opts on-delta]
                                          (swap! sent conj (select-keys opts [:model :provider]))
                                          (on-delta ["content" (if (str/includes? (str (get (first (:messages opts)) "content")) "explain")
                                                                 "It finds things."
                                                                 "[[\"set-title\", \"Asked\"]]")]))}))
      (is (= ["claude-haiku-5-5" ["claude-haiku-5-5" "claude-sonnet-5-5" "claude-opus-5-5"]]
             (let [m (get* "/api/models")] [(get m "default") (mapv #(get % "id") (get m "models"))])))
      (is (= ["read" "ask" "edit" "design"] (get (get* "/api/session") "ops")))
      (let [r (post "/api/ui-prompt" {"source" source "prompt" "call it Asked"})]
        (is (= 400 (:status r)))
        (is (re-find #"no model was chosen" (get (body r) "error")))
        (is (empty? @sent) "and nothing was asked"))
      (is (= 400 (:status (post "/api/ui-prompt" {"source" source "prompt" "x" "model" "some-other-model"}))))
      (is (= 400 (:status (post "/api/ui-explain" {"query" "[:find ?e :where [?e :object/id]]"}))))
      (is (empty? @sent))
      (let [out (body (post "/api/ui-prompt" {"source" source "prompt" "call it Asked" "model" "claude-sonnet-5-5"}))]
        (is (= [["set-title" "Asked"]] (get out "commands")))
        (is (str/includes? (get out "source") "\"Asked\""))
        (is (= "claude-sonnet-5-5" (get out "model")))
        (is (= [{:model "claude-sonnet-5-5" :provider "anthropic"}] @sent) "the model chosen is the one asked"))
      (is (= {"text" "It finds things."}
             (body (post "/api/ui-explain" {"query" "[:find ?e :where [?e :object/id]]" "model" "claude-haiku-5-5"}))))
      (is (= "claude-haiku-5-5" (:model (last @sent))))
      (finally (plugin/forget! "anthropic")))))

(deftest access-is-by-capability
  ;; each request needs an operation; with no token a visitor may only read, and a token
  ;; allows what its caveats leave open — narrowed by its holder, never widened
  (let [root   (temp-dir)
        h      (app/handler root)
        keeper (app/keeper root {})
        call   (fn [method uri body & [token cookie]]
                 (h (cond-> {:request-method method :uri uri :headers {}}
                      body   (assoc :body (json/write-str body))
                      token  (assoc-in [:headers "authorization"] (str "Bearer " token))
                      cookie (assoc-in [:headers "cookie"] cookie))))
        body   (fn [r] (json/read-str (:body r)))
        source "{:ui/title \"Main\" :ui/layout [:stack {} [:heading {} \"Hello\"]]}"
        save   {"name" "main" "source" source}
        full   (cap/mint keeper [])
        reader (cap/attenuate keeper full ["allow read"])
        maker  (cap/attenuate keeper full ["allow read,design"])]
    (testing "the secret is the project's, hidden, and never served"
      (is (.isFile (io/file root ".moldable-secret")))
      (is (not (str/includes? (:body (call :get "/.moldable-secret" nil)) (str/trim (slurp (io/file root ".moldable-secret")))))))
    (testing "with no token: reading, and nothing else"
      (is (= {"auth" true "signed_in" false "ops" ["read"]} (body (call :get "/api/session" nil))))
      (is (= 200 (:status (call :get "/" nil))) "the page itself is anyone's: there must be something to sign in from")
      (is (= 200 (:status (call :get "/api/ui" nil))))
      (is (= 200 (:status (call :get "/graph.json" nil))) "reading the graph is reading")
      (is (= 200 (:status (call :post "/api/ui-draft" {"source" source "commands" [] "state" {}}))))
      (is (= 403 (:status (call :post "/api/ui-save" save))))
      (is (re-find #"needs the 'design' capability" (get (body (call :post "/api/ui-save" save)) "error")))
      (is (= 403 (:status (call :post "/api/schema" {"set" {"ident" "book/pages" "kind" "value"}}))))
      (is (= 403 (:status (call :post "/api/facts" {"assert" {"ref" "a" "attr" ":object/title" "value" "A"}}))))
      (is (= 403 (:status (call :post "/api/import" {"file" "x.csv"}))))
      (is (= 403 (:status (call :post "/api/ui-prompt" {"source" source "prompt" "x" "model" "claude-haiku-5-5"}))))
      (is (not (.exists (io/file root "ui" "main.edn")))))
    (testing "a token allows what its caveats leave open"
      (is (= 403 (:status (call :post "/api/ui-save" save reader))))
      (is (= 200 (:status (call :post "/api/ui-save" save maker))))
      (is (.isFile (io/file root "ui" "main.edn")))
      (is (= 403 (:status (call :post "/api/schema" {"set" {"ident" "book/pages" "kind" "value"}} maker))) "design is not edit")
      (is (= 200 (:status (call :post "/api/schema" {"set" {"ident" "book/pages" "kind" "value"}} full))))
      (is (= 401 (:status (call :post "/api/ui-save" save (str maker "x")))) "a token altered is no token")
      (is (= 401 (:status (call :post "/api/ui-save" save (cap/mint (assoc keeper :secret (fn [] (.getBytes "another secret"))) [])))))
      (let [haiku-only (cap/attenuate keeper full ["allow read,ask" "model claude-haiku-5-5"])
            r (call :post "/api/ui-prompt" {"source" source "prompt" "x" "model" "claude-opus-5-5"} haiku-only)]
        (is (= 403 (:status r)) "a token may say which models it may ask")
        (is (re-find #"does not allow 'ask' with model claude-opus-5-5" (get (body r) "error")))))
    (testing "signing in trades a token for a cookie the page never sees; signing out drops it"
      (let [r      (call :post "/api/session" {"token" maker})
            cookie (get-in r [:headers "Set-Cookie"])]
        (is (= {"signed_in" true "ops" ["read" "design"]} (body r)))
        (is (re-find #"^moldable_cap=\S+; Path=/; HttpOnly; SameSite=Strict" cookie))
        (let [held (first (str/split cookie #";"))]
          (is (= {"auth" true "signed_in" true "ops" ["read" "design"]} (body (call :get "/api/session" nil nil held))))
          (is (= 200 (:status (call :post "/api/ui-save" save nil held)))))
        (is (= 401 (:status (call :post "/api/session" {"token" "nonsense"}))))
        (is (re-find #"moldable_cap=; .*Max-Age=0" (get-in (call :delete "/api/session" nil) [:headers "Set-Cookie"])))))
    (testing "a revoked token is refused, and its cookie is no session"
      ((:revoke! keeper) (:id (cap/decode keeper maker)))
      (is (= 401 (:status (call :post "/api/ui-save" save maker))))
      (is (= ["read"] (get (body (call :get "/api/session" nil nil (str "moldable_cap=" maker))) "ops"))))
    (testing "what anyone may do is the application's to say; checking can be turned off"
      (is (= 403 (:status ((app/handler root {:anonymous #{}}) {:request-method :get :uri "/api/ui" :headers {}}))))
      (is (= 403 (:status ((app/handler root {:anonymous #{}}) {:request-method :get :uri "/graph.json" :headers {}})))
          "nor the graph")
      (is (= 200 (:status ((app/handler root {:anonymous #{}}) {:request-method :get :uri "/" :headers {}}))))
      (is (= 200 (:status ((app/handler root {:auth? false}) {:request-method :post :uri "/api/ui-save" :body (json/write-str save)})))))))

(deftest an-act-caveat-is-exactly-what-it-lists
  ;; a token made of a plan (`act`): it does each listed act to its object and nothing
  ;; else — no other object, no other act, nothing that names no act — and no `allowed-ops`
  ;; is opened by it, since it holds only of what it lists
  (let [root   (temp-dir)
        keeper (app/keeper root {})
        full   (cap/mint keeper [])
        plan   (cap/attenuate keeper full ["allow edit" (str "act " (cap/act-item "write" "wiki/a.md") "," (cap/act-item "stage" "x,y"))])
        t      (cap/decode keeper plan)
        may?   (fn [ctx] (and (cap/authentic? keeper t) (cap/permits? t (merge {:op "edit"} ctx))))]
    (is (may? {:act "write" :ref "wiki/a.md"}))
    (is (may? {:act "stage" :ref "x,y"}) "a comma in a ref is escaped as a ref caveat escapes it")
    (is (not (may? {:act "write" :ref "wiki/b.md"})) "another object")
    (is (not (may? {:act "edit" :ref "wiki/a.md"})) "another act on the same object")
    (is (not (may? {:act "write" :ref "libs/x.clj"})))
    (is (not (may? {:ref "wiki/a.md"})) "a request that names no act")
    (is (not (may? {:act "write" :ref "wiki/a.md" :op "read"})) "the operation is still the token's")
    (is (= ["edit"] (cap/allowed-ops keeper (:caveats t))) "the operations it leaves open, ignoring what it is of")
    (let [narrower (cap/decode keeper (cap/attenuate keeper plan [(str "act " (cap/act-item "write" "wiki/a.md"))]))]
      (is (cap/permits? narrower {:op "edit" :act "write" :ref "wiki/a.md"}))
      (is (not (cap/permits? narrower {:op "edit" :act "stage" :ref "x,y"})) "narrowed again, by its holder"))))

(deftest a-confined-token-embeds-but-reads-only-its-own
  ;; `confine` holds only for a request that names an object — and for one that reads
  ;; nothing (:reads-nothing: the embedding of a query's text), which serves nothing
  ;; it keeps apart; never for a request that serves everything (ticket:9d4f0dfd)
  (let [root   (temp-dir)
        keeper (app/keeper root {})
        full   (cap/mint keeper [])
        world  (cap/decode keeper (cap/attenuate keeper full ["allow read,embed" "confine w:,t: w:a/1,t:a"]))
        may?   (fn [ctx] (and (cap/authentic? keeper world) (cap/permits? world ctx)))]
    (testing "it embeds a query"
      (is (may? {:op "embed" :reads-nothing true})))
    (testing "it still reads no page outside its confinement"
      (is (may? {:op "read" :ref "w:a/1/s"}))
      (is (may? {:op "read" :ref "alpha"}))
      (is (not (may? {:op "read" :ref "w:b"})))
      (is (not (may? {:op "read" :ref "w:b" :reads-nothing true})) "what names an object is asked of it"))
    (testing "and reaches nothing that serves everything"
      (is (not (may? {:op "read" :ns "*"})))
      (is (not (may? {:op "read"})))
      (is (not (may? {:op "embed"})) "an embed not said to read nothing"))
    (testing "its operations are still its own"
      (is (not (may? {:op "ask" :reads-nothing true}))))
    (testing "a `ref` or `act` token is not opened by it"
      (let [page (cap/decode keeper (cap/attenuate keeper full ["allow read,embed" "ref alpha"]))
            plan (cap/decode keeper (cap/attenuate keeper full ["allow embed" (str "act " (cap/act-item "write" "a"))]))]
        (is (not (cap/permits? page {:op "embed" :reads-nothing true})))
        (is (not (cap/permits? plan {:op "embed" :reads-nothing true})))))))

(deftest a-project-is-given-what-it-takes-to-run-it
  (let [root (temp-dir)]
    (is (= ["deps.edn" ".gitignore"] (run/init-project! root)))
    (let [deps (edn/read-string (slurp (io/file root "deps.edn")))]
      (is (= ["-m" "co.fwoar.moldable.run" "."] (get-in deps [:aliases :run :main-opts])) "clojure -M:run, from the project's directory")
      (is (string? (get-in deps [:deps 'co.fwoar/moldable :local/root])) "the framework as it is being run: here, this checkout"))
    (is (str/includes? (slurp (io/file root ".gitignore")) ".moldable-secret") "its secret is kept out of a repository")
    (spit (io/file root "deps.edn") "{:mine true}")
    (is (= [] (run/init-project! root)) "neither is written over one that is there")
    (is (= "{:mine true}" (slurp (io/file root "deps.edn"))))))

(deftest one-file-makes-things-that-point-at-each-other
  ;; a column read as a link makes a thing of each name, and the row points at it —
  ;; whichever of the two the file comes to first; a column of several makes several
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        post (fn [uri body] (json/read-str (:body (h {:request-method :post :uri uri :body (json/write-str body)}))))
        q    (fn [query] (get (json/read-str (:body (h {:request-method :get :uri "/api/graph"
                                                        :query-string (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8"))})))
                              "result"))]
    (h {:request-method :post :uri "/api/import-file" :query-string "name=shows.csv"
        :body "id,name,venue,composers\n1,Late sonatas,Zipper Hall,Beethoven; Saariaho\n2,Quartets,Zipper Hall,Beethoven\n"})
    (is (= {"file" "shows.csv" "type" "show" "count" 2}
           (post "/api/import" {"file" "shows.csv"
                                "form" {"type" "show" "id" "id" "title" "name"
                                        "use:venue" true "attr:venue" ":show/venue" "as:venue" "ref" "of:venue" "venue"
                                        "use:composers" true "attr:composers" ":show/composer" "as:composers" "ref" "of:composers" "composer"}})))
    (is (= #{["Late sonatas" "Zipper Hall"] ["Quartets" "Zipper Hall"]}
           (set (q "[:find ?n ?v :where [?s :show/venue ?x] [?s :object/title ?n] [?x :object/title ?v]]"))))
    (is (= [[1]] (q "[:find (count ?v) :where [?v :object/type \"venue\"]]")) "one venue, though two rows name it")
    (testing "the designer digs from an object: what it has, and what points at it"
      (let [dug (post "/api/ui-attributes" {"ref" "venue:zipper-hall"})]
        (is (= ["venue:zipper-hall" "Zipper Hall" "venue"] (mapv dug ["ref" "title" "type"])))
        (is (= [[":show/venue" 2]] (mapv (juxt #(get % "attr") #(get % "count")) (get dug "in"))))
        (is (some #(= ":object/title" (get % "attr")) (get dug "out"))))
      (is (= {"error" "nothing called nope"} (post "/api/ui-attributes" {"ref" "nope"}))))
    (is (= [["ref" false]] (q "[:find ?k ?m :where [?a :attr/ident :show/venue] [?a :attr/kind ?k] [(get-else $ ?a :attr/many false) ?m]]"))
        "the mapping declared the attribute: nothing was added to the schema by hand")))

(deftest a-kind-of-object-is-declared-all-at-once
  ;; the Schema screen's second form: every attribute of a kind of object in one go — written
  ;; a line each, or taken from an example of one
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        post (fn [body] (let [r (h {:request-method :post :uri "/api/schema" :body (json/write-str body)})]
                          [(:status r) (json/read-str (:body r))]))
        attrs (fn [] (into {} (for [a (get (json/read-str (:body (h {:request-method :get :uri "/api/graph" :query-string "fn=schema"}))) "attributes" [])]
                                [(get a "ident") a])))
        schema (fn [] (json/read-str (slurp (io/file root "graph" "schema.json"))))]
    (testing "written a line each: a name, a link (-> type), several (*), what it says"
      (is (= [200 {"type" "concert" "attributes" [":concert/start" ":concert/program" ":concert/venue" ":concert/composer" ":show/billing"]}]
             (post {"declare" {"type" "Concert"
                               "text" "start\nprogram — what is played\n\nvenue -> venue\ncomposer* -> composer\nshow/billing"}})))
      (is (= {":graph/layer" "authored"} (get (schema) ":concert/start")))
      (is (= {":graph/layer" "authored" ":graph/doc" "what is played"} (get (schema) ":concert/program")))
      (is (= {":graph/layer" "authored" ":db/valueType" ":db.type/ref" ":graph/doc" "a venue"} (get (schema) ":concert/venue")))
      (is (= {":graph/layer" "authored" ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many" ":graph/doc" "a composer"}
             (get (schema) ":concert/composer")))
      (is (contains? (schema) ":object/title") "what was there stays")
      (is (some #(str/includes? (.getName %) "declare-concert") (.listFiles (io/file root "graph" "authored"))) "the kind itself is declared too"))
    (testing "taken from an example: the lines of a calendar event"
      (let [[status out] (post {"declare" {"type" "gig"
                                           "text" (str "BEGIN:VEVENT\nUID:a1@example\nDTSTART;TZID=America/Los_Angeles:20270217T190000\n"
                                                       "SUMMARY:Late sonatas\nDTSTAMP:20261105T160424Z\nTRANSP:OPAQUE\n"
                                                       "X-GIG-COMPOSER:Beethoven\nX-GIG-COMPOSER:Saariaho\nX-GIG-VENUE:Zipper Hall\nEND:VEVENT\n")}})]
        (is (= 200 status))
        (is (= [":gig/dtstart" ":gig/dtstart-tzid" ":gig/summary" ":gig/composer" ":gig/venue"] (get out "attributes"))
            "less what names it (UID) and what says how it was made; extension names without what they all begin with")
        (is (= {":graph/layer" "authored" ":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many"
                ":graph/doc" "as X-GIG-COMPOSER in the example it was declared from"}
               (get (schema) ":gig/composer"))
            "a name the example has several times is several links")))
    (testing "…or a JSON object"
      (is (= [200 {"type" "book" "attributes" [":book/title" ":book/pages" ":book/authors"]}]
             (post {"declare" {"type" "book" "text" "{\"title\": \"SICP\", \"pages\": 657, \"authors\": [\"Abelson\", \"Sussman\"]}"}})))
      (is (= ":db.cardinality/many" (get-in (schema) [":book/authors" ":db/cardinality"]))))
    (testing "what cannot be read is refused, and nothing is written"
      (let [before (schema)]
        (is (= 400 (first (post {"declare" {"type" "" "text" "a"}}))))
        (is (= 400 (first (post {"declare" {"type" "x" "text" ""}}))))
        (is (= 400 (first (post {"declare" {"type" "x" "text" "good\ntwo words here"}}))))
        (is (= before (schema)))))
    (is (str/includes? (get (json/read-str (:body (h {:request-method :get :uri "/api/ui/schema"}))) "html") "data-form-command=\"[&quot;schema-declare&quot;]\""))
    (is (map? (attrs)))))

(deftest an-optional-input-does-not-make-its-source-wait
  ;; "the concerts of the composer chosen — at the venue chosen, if one is": the second
  ;; input is optional, so the table shows before a venue is clicked and narrows after
  ;; (not an or-join of the two tests: Datahike drops them without an error, ticket:65dab61e)
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        post (fn [uri body] (json/read-str (:body (h {:request-method :post :uri uri :body (json/write-str body)}))))
        doc  (str "{:ui/title \"T\" :ui/state {:composer nil :venue nil}"
                  " :ui/sources {:shows {:query [:find ?s ?v :in $ ?p ?chosen :where [?s :show/composer ?p] [?s :show/venue ?v]"
                  "                                [(nil? ?chosen) ?none] [(= ?v ?chosen) ?same] [(or ?none ?same)]]"
                  "                       :inputs [[:state :composer] [:optional [:state :venue]]]}}"
                  " :ui/layout [:stack [:table {:source :shows :title \"Shows\"}]]}")
        draw (fn [state] (get (post "/api/ui-draft" {"source" doc "commands" [] "state" state}) "html"))
        rows (fn [html] (count (re-seq #"<tr><td" html)))]
    (h {:request-method :post :uri "/api/import-file" :query-string "name=shows.csv"
        :body "id,name,venue,composer\n1,Late sonatas,Zipper Hall,Beethoven\n2,Quartets,Thayer Hall,Beethoven\n3,Suites,Zipper Hall,Bach\n"})
    (post "/api/import" {"file" "shows.csv"
                         "form" {"type" "show" "id" "id" "title" "name"
                                 "use:venue" true "attr:venue" ":show/venue" "as:venue" "ref" "of:venue" "venue"
                                 "use:composer" true "attr:composer" ":show/composer" "as:composer" "ref" "of:composer" "composer"}})
    (is (str/includes? (draw {}) "choose a composer") "an input that is not optional still makes it wait")
    (is (not (str/includes? (draw {"composer" "composer:beethoven"}) "choose a")) "the optional one does not")
    (is (= 2 (rows (draw {"composer" "composer:beethoven"}))) "no venue chosen: both of Beethoven's")
    (is (= 1 (rows (draw {"composer" "composer:beethoven" "venue" "venue:thayer-hall"}))) "a venue chosen: the one there")
    (let [html (draw {"composer" "composer:beethoven" "venue" "venue:thayer-hall"})]
      (is (str/includes? html "data-slot=\"venue\"") "and the heading says so, with its ✕")
      (is (str/includes? html "Thayer Hall")))))

(deftest the-server-routes-by-the-frames-table
  ;; the :router's routes are the server's too, read as the frame is saved: an address no
  ;; route has a command for is not found, and a route added in the designer is found at once
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        get* (fn [uri] (:status (h {:request-method :get :uri uri})))
        shell (slurp (io/resource "co/fwoar/moldable/app/shell.edn"))]
    (is (= [200 200 200 404 404] (mapv get* ["/" "/ui" "/ui/browse" "/nowhere" "/concerts/2027"])) "the framework's own frame: its three routes")
    (is (= 404 (get* "/api/nothing")))
    ;; the project makes the frame its own, with one more route: saved as any document is
    (let [mine (str/replace shell "[\"/ui\"          \"show-ui\" {:name \"\"}]"
                            "[\"/ui\"          \"show-ui\" {:name \"\"}]\n                      [\"/concerts/{year}\" \"show-ui\" {:name \"main\"}]")
          saved (json/read-str (:body (h {:request-method :post :uri "/api/ui-save" :body (json/write-str {"name" "shell" "source" mine})})))]
      (is (not= shell mine))
      (is (= "shell" (get saved "name")))
      (is (= [200 404 200] (mapv get* ["/concerts/2027" "/nowhere" "/ui/browse"])) "from the next request, with no restart")
      (is (str/includes? (:body (h {:request-method :get :uri "/concerts/2027"})) "/concerts/{year}") "and the page it serves has the same table for the browser"))))

(deftest server-ui-records-reuse-and-auth
  (let [root   (temp-dir)
        h      (app/handler root)
        keeper (app/keeper root {})
        full   (cap/mint keeper [])
        reader (cap/attenuate keeper full ["allow read"])
        no-rd  (cap/attenuate keeper full ["allow annotate"])
        call   (fn [method uri body token]
                 (h (cond-> {:request-method method :uri uri :headers {}}
                      body  (assoc :body (json/write-str body))
                      token (assoc-in [:headers "authorization"] (str "Bearer " token)))))
        collect (fn collect [rec]
                  (reduce into
                          (if-let [t (get rec "token")] {(get rec "uid") t} {})
                          (map collect (get rec "children"))))]
    (try
      (is (= 403 (:status (call :post "/api/ui-records" {"name" "browse" "state" {} "known" {}} no-rd))))
      (is (= 200 (:status (h {:request-method :get :uri "/api/ui/browse" :query-string "records=1"
                              :headers {"authorization" (str "Bearer " reader)}}))))
      (let [r1    (call :post "/api/ui-records" {"name" "browse" "state" {"type" "=attribute"} "known" {}} reader)
            known (collect (get (json/read-str (:body r1)) "records"))
            st2   {"type" "=attribute" "attribute" ":object/id"}
            r2-full (call :post "/api/ui-records" {"name" "browse" "state" st2 "known" {}} reader)
            r2    (call :post "/api/ui-records" {"name" "browse" "state" st2 "known" known} reader)
            r3    (call :post "/api/ui-records" {"name" "browse" "state" {"type" "=attribute"} "known" known} reader)
            d2    (json/read-str (:body r2))
            d3    (json/read-str (:body r3))]
        (is (= 200 (:status r1) (:status r2-full) (:status r2) (:status r3)))
        (is (< (count (json/write-str (get d2 "records")))
               (count (json/write-str (get (json/read-str (:body r2-full)) "records"))))
            "known tokens cut record tree size on incremental redraw")
        (is (true? (get-in d3 ["records" "reuse"])) "unchanged root returns single reuse stub")
        (is (< (count (:body r3)) (count (:body r2))))
        (is (some #(true? (get % "reuse")) (tree-seq map? #(get % "children") (get d2 "records")))
            "unchanged sibling subtree emits reuse stub")
        ;; ticket:950f4105 — the server keeps what it drew for every client: one that
        ;; first draws a state holding part of it must leave nothing of its own behind
        (let [st3    {"type" "=type"}
              stubs  (fn [d] (set (keep #(when (true? (get % "reuse")) (get % "uid"))
                                        (tree-seq map? #(get % "children") (get d "records")))))
              ask    (fn [known] (json/read-str (:body (call :post "/api/ui-records" {"name" "browse" "state" st3 "known" known} reader))))
              first-client  (ask known)
              second-client (ask {})
              one     (first (stubs first-client))
              third-client (ask {one (get known one)})]
          (is (seq (stubs first-client)) "the client that holds something is sent stubs")
          (is (empty? (stubs second-client)) "a client that holds nothing is sent every record whole")
          (is (= #{one} (stubs third-client)) "a client is sent stubs for what it holds itself, and no other's")
          (is (= (stubs first-client) (stubs (ask known))) "and the first, asking again, its own")))
      (finally
        (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))

(deftest graph-pull-filters-sensitive-and-describe-ui-renders-presentations
  (let [root (temp-dir)
        _    (.mkdirs (io/file root "graph" "authored"))
        _    (spit (io/file root "graph" "schema.json")
                   (json/write-str (assoc (json/read-str (slurp (io/resource "co/fwoar/moldable/app/schema.json")))
                                          ":item/secret" {":graph/layer" "authored" ":graph/sensitive" true})))
        _    (spit (io/file root "graph" "authored" "0001.json")
                   (json/write-str [{":type/name" "item"}
                                    {":object/id" "item:1" ":object/title" "Bottle" ":object/type" "item" ":item/secret" 420}
                                    {":object/id" "item:2" ":object/title" "Crate" ":object/type" "item"}]))
        ;; a view with a table of its own: it is in the graph with the rest of the UI
        _    (.mkdirs (io/file root "ui" "components"))
        _    (spit (io/file root "ui" "components" "item-hail.edn")
                   (pr-str '{:presents :item :title "Hail" :props {:object {:type :object :required true}}
                             :commands {:hail {:doc "Hail it" :args [[:what :item]] :do [[:describe :what]]}}
                             :translators [{:from :item :gesture :select :command [:hail :object]}]
                             :layout [:value {:object [:prop :object]}]}))
        h    (app/handler root {:auth? false})
        get* (fn [uri & [qs]] (h {:request-method :get :uri uri :query-string qs}))
        post (fn [uri body] (h {:request-method :post :uri uri :body (json/write-str body)}))
        body (fn [r] (json/read-str (:body r)))]
    (try
      (post "/api/facts" {"assert" {"ref" "item:1" "attr" ":object/links" "value" "item:2"}})
      (let [eid (ffirst (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str ["[:find ?e :where [?e :object/id \"item:1\"]]"]) "UTF-8")))) "result"))
            pulled (get (body (get* "/api/graph" (str "fn=pull&args=" (java.net.URLEncoder/encode (json/write-str [eid]) "UTF-8")))) "result")]
        (is (= "item:1" (get pulled ":object/id")))
        (is (not (contains? pulled ":item/secret")) "graph-call pull omits :graph/sensitive attributes"))
      (let [snap {:db     (d/db-with (d/empty-db {:object/id {:db/unique :db.unique/identity}
                                                  :attr/ident {:db/unique :db.unique/identity}})
                                     [{:attr/ident :secret/price :attr/sensitive true}
                                      {:object/id "x" :secret/price 99}])
                  :schema {":secret/price" {":graph/sensitive" true}}}
            res  (api/graph-call snap "pull" [(d/entid (:db snap) [:object/id "x"])] nil)]
        (is (= "x" (get res ":object/id")))
        (is (not (contains? res ":secret/price"))))
      (let [html (get (body (get* "/api/ui/describe" (str "state=" (java.net.URLEncoder/encode "{\"object\":\"item:1\"}" "UTF-8")))) "html")]
        (is (str/includes? html "Bottle"))
        (is (str/includes? html "data-pt=\"item\""))
        (is (str/includes? html "data-pobj=\"item:2\""))
        (is (not (str/includes? html ":item/secret"))))
      ;; ticket:c425d2f6 — what a completing field asks as it is typed, and a sheet
      ;; told the document its command is run in
      (testing "the graph function `options` answers what of a query's result fits what was typed, and settles it"
        (let [ask (fn [opts] (get (body (get* "/api/graph" (str "fn=options&args=" (java.net.URLEncoder/encode
                                                                                   (json/write-str ["[:find ?e :where [?e :object/type \"item\"]]" [] opts]) "UTF-8"))))
                                  "result"))]
          (is (= {"options" [{"value" "item:2" "text" "Crate"}] "total" 1} (ask {"text" "cra"})))
          (is (= 2 (get (ask {}) "total")))
          (is (= "item:1" (get (ask {"text" "bottle" "resolve" true}) "value")))
          (is (nil? (get (ask {"text" "bott" "resolve" true}) "value")))))
      (testing "a sheet told the document its command is run in knows the types only that document declares"
        (spit (io/file root "ui" "components" "an-item.edn")
              (pr-str '{:accepts {:type :item}
                        :props   {:label {:type :string}}
                        :sources {:items {:query [:find ?e :where [?e :object/type "item"]]}
                                  :picked {:from :chosen :relation :value}}
                        :value   :picked
                        :layout  [:menu {:as :chosen :source :items :label [:prop :label]}]}))
        (spit (io/file root "ui" "crates.edn")
              (pr-str '{:ui/types {:crate {:isa :item}}
                        :ui/commands {:ship {:doc "Ship it" :args [[:what :crate]] :do [[:describe :what]]}}
                        :ui/layout [:stack]}))
        (let [sheet (fn [more] (body (get* "/api/ui-accept" (str "command=&args=%7B%7D&doc=Ship&specs="
                                                                 (java.net.URLEncoder/encode (json/write-str [["what" "crate"]]) "UTF-8") more))))]
          (is (str/includes? (get (sheet "") "html") "<input type=\"text\" data-live=\"arg-0/value\"") "not told: a field")
          (is (str/includes? (get (sheet "&ui=crates") "html") "<select") "told: the view that accepts an item")
          (is (= {"what" "arg-0.chosen/value"} (get (sheet "&ui=crates") "args")))
          (is (= "option-pane" (get-in (sheet "&ui=crates&format=panes") ["root" "children" 0 "gadget" "class"])))
          (is (str/includes? (get (sheet "&ui=no-such-document") "html") "<input type=\"text\"") "a document there is not: as untold")))
      (let [q    (fn [query] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode (json/write-str [query]) "UTF-8")))) "result"))
            draw (fn [name state] (get (body (get* (str "/api/ui/" name) (str "state=" (java.net.URLEncoder/encode (json/write-str state) "UTF-8")))) "html"))
            txid (ffirst (q "[:find ?id :where [?t :object/id ?id] [?t :object/type \"transaction\"]]"))]
        (is (some? (ffirst (q "[:find ?e :where [?e :object/id \"attr:object/title\"] [?e :object/type \"attribute-def\"]]"))))
        (is (some? (ffirst (q "[:find ?e :where [?e :object/id \"type:item\"] [?e :object/type \"type-def\"]]"))))
        (is (some? txid))
        (is (some #{"arg"} (map first (q "[:find ?a :where [?c :moldable/ident \"command:open\"] [?c :moldable/arg _] [(ground \"arg\") ?a]]"))))
        (is (some #{"table"} (map first (q "[:find ?n :where [?c :moldable/ident \"component:table\"] [?c :moldable/prop _] [?c :moldable/name ?n]]"))))
        (testing "a view's own commands and translators are in the graph: the command under the view's name"
          (is (= [["item select -> [\"item-hail.hail\" \"object\"]"]]
                 (q "[:find ?t :where [?v :moldable/ident \"view:item-hail\"] [?v :moldable/translator ?t]]")))
          (is (= [["Hail it" "what:item" "describe" "item select -> [\"item-hail.hail\" \"object\"]"]]
                 (q "[:find ?doc ?arg ?fx ?t :where [?c :moldable/ident \"command:item-hail.hail\"] [?c :moldable/doc ?doc] [?c :moldable/arg ?arg] [?c :moldable/effect ?fx] [?c :moldable/translator ?t]]")))
          (is (= [["command:item-hail.hail"]]
                 (q "[:find ?i :where [?v :moldable/ident \"view:item-hail\"] [?v :moldable/command ?c] [?c :moldable/ident ?i]]"))
              "an edge from the view to its command (ticket:5b66bfa3)")
          (is (= "Hail it" (get-in (body (get* "/api/ui/describe")) ["table" "commands" "item-hail.hail" "doc"]))
              "and in the table of a document the server draws"))
        (is (some #{"type"} (map first (q "[:find ?s :where [?d :moldable/ident \"document:browse\"] [?d :moldable/slot ?s]]"))))
        (doseq [[target needle] [["document:browse" "Slots"]
                                 ["view:object-facts" "entity"]
                                 ["component:table" "Needs"]
                                 ["command:open" "Global translators"]
                                 [txid "Asserted attributes"]]]
          (let [html (draw "inspect" {"path" target})]
            (is (str/includes? html needle) (str target " inspect includes " needle))
            (is (not (str/includes? html "query error")) (str target " inspect has no query error")))))
      (finally
        (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))

(deftest a-view-changes-the-object-it-presents
  ;; one attribute, from the value the view saw to another, under a token narrowed to the
  ;; object the request is scoped to (co.fwoar.moldable.change)
  (let [root   (temp-dir)
        h      (app/handler root)
        keeper (app/keeper root {})
        full   (cap/mint keeper [])
        call   (fn [uri body & [token scope]]
                 (h (cond-> {:request-method :post :uri uri :headers {} :body (json/write-str body)}
                      token (assoc-in [:headers "authorization"] (str "Bearer " token))
                      scope (assoc-in [:headers "moldable-scope"] scope))))
        body   (fn [r] (json/read-str (:body r)))
        status (fn [ref] (-> (h {:request-method :get :uri "/api/graph" :headers {"authorization" (str "Bearer " full)}
                                 :query-string (str "fn=q&args=" (java.net.URLEncoder/encode
                                                                  (json/write-str [(str "[:find ?s . :where [?e :object/id \"" ref "\"] [?e :task/status ?s]]")])
                                                                  "UTF-8"))})
                             body (get "result")))
        change (fn [scope token m] (call "/api/change" m token scope))]
    (call "/api/schema" {"set" {"ident" ":task/status" "writable" true}} full)
    (call "/api/schema" {"set" {"ident" ":task/note"}} full)
    (call "/api/schema" {"set" {"ident" ":task/tags" "many" true "writable" true}} full)
    (call "/api/schema" {"set" {"ident" ":task/after" "kind" "ref" "writable" true}} full)
    (doseq [t ["task:a" "task:b"]]
      (call "/api/facts" {"assert" {"ref" t "attr" ":task/status" "value" "open"}} full)
      (call "/api/facts" {"assert" {"ref" t "attr" ":task/note" "value" "as filed"}} full))
    (testing "from the value it holds to another; nothing else of the graph changes"
      (let [r (change "task:a" full {"attr" ":task/status" "old" "open" "new" "doing"})]
        (is (= 200 (:status r)))
        (is (re-matches #"\d{4}-change\.json" (get (body r) "file"))))
      (is (= "doing" (status "task:a")))
      (is (= "open" (status "task:b"))))
    (testing "an attribute is named with its colon or without"
      (is (= 200 (:status (change "task:a" full {"attr" "task/status" "old" "doing" "new" "open"}))))
      (is (= "open" (status "task:a"))))
    (testing "compare-and-set: refused when the object no longer holds what the view saw"
      (let [r (change "task:a" full {"attr" ":task/status" "old" "doing" "new" "done"})]
        (is (= 409 (:status r)))
        (is (str/includes? (get (body r) "error") "is \"open\", not \"doing\"")))
      (is (= "open" (status "task:a"))))
    (testing "a value where there was none, and none where there was one"
      (call "/api/schema" {"set" {"ident" ":task/outcome" "writable" true}} full)
      (is (= 409 (:status (change "task:a" full {"attr" ":task/outcome" "old" "x" "new" "y"}))))
      (is (= 200 (:status (change "task:a" full {"attr" ":task/outcome" "old" nil "new" "shipped"}))))
      (is (= 200 (:status (change "task:a" full {"attr" ":task/outcome" "old" "shipped" "new" nil}))))
      (testing "an object that holds nothing is changed from the empty text as from nothing (a value edited in place)"
        (is (= 400 (:status (change "task:a" full {"attr" ":task/outcome" "old" "" "new" nil}))) "nothing to change")
        (is (= 200 (:status (change "task:a" full {"attr" ":task/outcome" "old" "" "new" "shipped"}))))
        (is (= 409 (:status (change "task:a" full {"attr" ":task/outcome" "old" "" "new" "again"}))) "it holds something now")
        (is (= 200 (:status (change "task:a" full {"attr" ":task/outcome" "old" "shipped" "new" nil}))))))
    (testing "the request names no entity: the scope is the object, and there is no change without one"
      (is (= 400 (:status (change nil full {"attr" ":task/status" "old" "open" "new" "doing"}))))
      (is (= 200 (:status (change "task:a" full {"ref" "task:b" "eid" 1 "attr" ":task/status" "old" "open" "new" "doing"}))))
      (is (= ["doing" "open"] [(status "task:a") (status "task:b")]) "what a body says of another object is not read")
      (is (= 404 (:status (change "task:none" full {"attr" ":task/status" "old" "open" "new" "doing"})))))
    (testing "only what the schema marks writable, and only a plain single value"
      (is (= 400 (:status (change "task:a" full {"attr" ":task/note" "old" "as filed" "new" "rewritten"}))) "not marked")
      (is (= 400 (:status (change "task:a" full {"attr" ":object/id" "old" "task:a" "new" "task:b"}))) "an identity")
      (is (= 400 (:status (change "task:a" full {"attr" ":nope/x" "old" nil "new" 1}))) "not in the schema")
      (is (= 400 (:status (change "task:a" full {"attr" ":task/tags" "old" nil "new" "x"}))) "many-valued")
      (is (= 400 (:status (change "task:a" full {"attr" ":task/after" "old" nil "new" "task:b"}))) "a reference")
      (is (= 400 (:status (change "task:a" full {"attr" ":task/status" "old" "doing" "new" {"a" 1}}))) "not a plain value")
      (is (= 400 (:status (change "task:a" full {"attr" ":task/status" "old" "doing" "new" "doing"}))) "nothing to change"))
    (testing "the token is narrowed to the object: one limited to another object, or without edit, changes nothing"
      (let [m {"attr" ":task/status" "old" "open" "new" "doing"}]
        (is (= 403 (:status (change "task:b" nil m))) "no token")
        (is (= 403 (:status (change "task:b" (cap/attenuate keeper full ["allow read"]) m))))
        (is (= 403 (:status (change "task:b" (cap/attenuate keeper full ["ref task:a"]) m))) "a token for task:a, scoped to task:b")
        (is (= "open" (status "task:b")))
        (is (= 200 (:status (change "task:b" (cap/attenuate keeper full ["allow edit" "ref task:b"]) m))))
        (is (= "doing" (status "task:b")))))
    (testing "an attribute that declares its moves changes only by one of them, and a move that asks is given what it asks for"
      (call "/api/schema" {"set" {"ident" ":task/stage" "writable" true
                                  "moves" [{"from" "open" "to" "doing" "label" "Start"}
                                           {"from" ["open" "doing"] "to" "done" "label" "Done" "asks" ":task/note"}
                                           {"from" "done" "to" "open" "label" "Reopen"}]}} full)
      (call "/api/facts" {"assert" {"ref" "task:c" "attr" ":task/stage" "value" "open"}} full)
      (let [stage (fn [] (-> (h {:request-method :get :uri "/api/graph" :headers {"authorization" (str "Bearer " full)}
                                 :query-string (str "fn=q&args=" (java.net.URLEncoder/encode
                                                                  (json/write-str ["[:find ?s ?n :where [?e :object/id \"task:c\"] [?e :task/stage ?s] [(get-else $ ?e :task/note \"\") ?n]]"])
                                                                  "UTF-8"))})
                             body (get "result") first))
            moves (-> (h {:request-method :get :uri "/api/graph" :headers {"authorization" (str "Bearer " full)}
                          :query-string (str "fn=q&args=" (java.net.URLEncoder/encode
                                                           (json/write-str ["[:find ?f ?t ?l ?o :where [?m :move/attribute :task/stage] [?m :move/from ?f] [?m :move/to ?t] [?m :move/label ?l] [?m :move/order ?o]]"])
                                                           "UTF-8"))})
                      body (get "result") set)]
        (is (= #{["open" "doing" "Start" 0] ["open" "done" "Done" 1] ["doing" "done" "Done" 2] ["done" "open" "Reopen" 3]} moves)
            "one entity per move, a list of values it goes from one each")
        (let [r (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "dropped"})]
          (is (= 400 (:status r)))
          (is (str/includes? (get (body r) "error") "does not move from \"open\" to \"dropped\"")))
        (is (= 400 (:status (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "done"}))) "it asks for a note")
        (is (= 400 (:status (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "done" "with" {":task/note" "  "}}))))
        (is (= 400 (:status (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "doing" "with" {":task/note" "x"}})))
            "nothing comes with a move that asks for nothing")
        (is (= ["open" ""] (stage)))
        (is (= 200 (:status (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "doing"}))))
        (is (= 200 (:status (change "task:c" full {"attr" ":task/stage" "old" "doing" "new" "done" "with" {":task/note" "shipped"}}))))
        (is (= ["done" "shipped"] (stage)) "the value asked for is set with the move")
        (is (= 200 (:status (change "task:c" full {"attr" ":task/stage" "old" "done" "new" "open"}))))
        (is (= 200 (:status (change "task:c" full {"attr" ":task/stage" "old" "open" "new" "done" "with" {"task/note" "again"}}))))
        (is (= ["done" "again"] (stage)) "what it held of the attribute asked for is replaced")))
    (testing "narrowing only restricts: what it makes allows the one operation on the one object"
      (let [t (cap/decode keeper (change/narrow keeper full "edit" "task:a"))]
        (is (cap/authentic? keeper t))
        (is (cap/permits? t {:op "edit" :ref "task:a"}))
        (is (not (cap/permits? t {:op "edit" :ref "task:b"})))
        (is (not (cap/permits? t {:op "design" :ref "task:a"})))
        (is (not (change/permitted? keeper (cap/attenuate keeper full ["ref task:b"]) "edit" "task:a" nil)))))))

;; ticket:aec13c06, ticket:dd9bfa4b
(deftest a-port-asks-for-one-view-and-keeps-the-panes-that-read-a-text
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        post (fn [uri body] (let [r (h {:request-method :post :uri uri :body (json/write-str body)})] [(:status r) (json/read-str (:body r))]))
        get* (fn [uri qs] (json/read-str (:body (h {:request-method :get :uri uri :query-string qs}))))
        collect (fn collect [x]
                  (cond (map? x)    (into (if (get x "token") {(get x "uid") (get x "token")} {}) (map collect (vals (dissoc x "props" "doc"))))
                        (vector? x) (into {} (map collect x))
                        :else {}))]
    (.mkdirs (io/file root "graph" "authored"))
    (spit (io/file root "graph" "authored" "0001.json")
          (json/write-str [{":type/name" "person"}
                           {":object/id" "ada" ":object/title" "Ada" ":object/type" "person" ":object/text" "# Ada"}]))
    (.mkdirs (io/file root "ui" "components"))
    (spit (io/file root "ui" "components" "person-hello.edn")
          (pr-str '{:presents :person :title "Hello" :order 1 :props {:object {:type :object :required true}}
                    :layout [:value {:object [:prop :object]}]}))
    (post "/api/ui-save" {"name" "main" "source" "{:ui/title \"M\" :ui/state {:o \"ada\"} :ui/layout [:stack [:inspector {:slot :o}] [:markdown {:object [:state :o]}]]}"})
    (let [tree  (get* "/api/ui/main" "format=panes&tokens=1")
          plain (get* "/api/ui/main" "format=panes")
          views (get-in tree ["root" "children" 0 "inspecting" "views"])
          {:strs [object view]} (get (second views) "pending")
          asked {"name" "main" "state" {} "object" object "view" view "form" "pane"}
          [status data] (post "/api/ui-view" asked)
          [_ drawn] (post "/api/ui-view" (assoc asked "draw" true))]
      (is (string? (get tree "basis")) "a port that keeps panes is told what they were drawn over")
      (is (not (contains? plain "basis")))
      (is (= [true false] (map #(contains? % "pane") (take 2 views))))
      (is (= 200 status))
      (is (contains? data "snapshot") "its data")
      (is (= view (get-in drawn ["view" "tag"])) "or, where it is to be drawn here, its pane")
      (is (map? (get-in drawn ["view" "pane"])))
      (is (= ["html"] (keys (second (post "/api/ui-view" (dissoc (assoc asked "draw" true) "form"))))) "a page is given HTML, as it was")
      (is (= 404 (first (post "/api/ui-view" (assoc asked "view" "no-such")))))
      (testing "the pane that read a text says its token too, and is left out for one who holds it"
        (let [known (collect (get tree "root"))]
          (is (string? (get-in tree ["root" "children" 1 "token"])))
          (is (true? (get-in (second (post "/api/ui-panes" {"name" "main" "state" {} "known" known})) ["root" "reuse"])) "and all it is in"))))))

(deftest a-working-copy-is-drawn-as-panes-for-a-native-designer
  ;; ticket:6c6427bb: the same draft, its canvas and its properties as pane trees
  (let [root (temp-dir)
        h    (app/handler root {:auth? false})
        post (fn [uri b] (let [r (h {:request-method :post :uri uri :body (json/write-str b)})]
                           (is (= 200 (:status r)))
                           (json/read-str (:body r))))
        text (pr-str '{:ui/title "T"
                       :ui/state {:who nil}
                       :ui/sources {:all {:query [:find ?e :where [?e :object/id]]}}
                       :ui/layout [:stack [:heading {:level 2} "Hello"] [:list {:source :all}]
                                   [:inspector {:slot :who}]
                                   [:acceptor {:type "text" :as :t}]]})
        ask  (fn [form] (post "/api/ui-draft" (cond-> {"source" text "commands" [] "state" {}} form (assoc "form" form))))
        html (ask nil)
        out  (ask "panes")
        edit (fn [path prop] (or (get-in out ["fields" path prop]) (get-in out ["editors" path prop])))]
    (is (= "panes" (get out "form")))
    (is (not (contains? out "html")))
    (is (= (dissoc html "html" "editors" "fields" "tested") (dissoc out "form" "root" "editors" "fields" "tested"))
        "all else is what the browser is answered")
    (testing "the canvas: each node of the layout says where it is"
      (is (= [[] [0] [1] [2] [3]] (cons (get-in out ["root" "path"]) (map #(get % "path") (get-in out ["root" "children"]))))))
    (testing "every property the browser has, each an :edit's pane: its command, and a gadget holding the value"
      (doseq [part ["fields" "editors"] [path props] (get html part)]
        (doseq [prop (keys props)]
          (let [pane (edit path prop)]
            (is (= ["edit" ["design-set-prop" prop]] [(get pane "tag") (get pane "changed")]) (str path " " prop))
            (is (= (str "property-" prop "/value") (get pane "edits")))))))
    (let [source (get-in (edit "1" "source") ["children" 0])
          level  (get-in (edit "0" "level") ["children" 0])]
      (is (= ["option-pane" "all" [{"value" "all" "text" "all"}] "property-source/value"]
             (map (get source "gadget") ["class" "value" "options" "live"])) "a source is chosen among the copy's")
      (is (true? (get source "required")))
      (is (= ["text-field" "2"] (map (get level "gadget") ["class" "value"])))
      (is (seq (get level "doc"))))
    (testing "text that does not check: its problems, and no canvas"
      (let [bad (post "/api/ui-draft" {"source" "{:ui/title \"T\" :ui/layout [:stack [:nope]]}" "commands" [] "form" "panes"})]
        (is (= (get (post "/api/ui-draft" {"source" "{:ui/title \"T\" :ui/layout [:stack [:nope]]}" "commands" []}) "problems")
               (get bad "problems")))
        (is (seq (get bad "problems")))
        (is (nil? (get bad "root")))))))

(deftest a-followed-source-is-streamed-as-it-changes
  ;; POST /api/follow (co.fwoar.moldable.follow): the client's one stream, its sources
  ;; changed by /api/follow/subscribe and /unsubscribe against it, each source's rows sent
  ;; with its key now and again when the graph changes — here, a fact asserted while the
  ;; stream is open — under `read` (facts#e0a96377, ticket:acf33e88)
  (let [root   (temp-dir)
        h      (app/handler root {:follow {:every 50 :for 5000}})
        keeper (app/keeper root {})
        full   (cap/mint keeper [])
        other  (cap/mint keeper ["allow read"])
        call   (fn [uri body & [token]]
                 (h (cond-> {:request-method :post :uri uri :headers {} :body (json/write-str body)}
                      token (assoc-in [:headers "authorization"] (str "Bearer " token)))))
        answer (fn [r] [(:status r) (json/read-str (:body r))])
        q      "[:find ?n :where [?e :object/type \"task\"] [?e :task/note ?n]]"
        notes  {"key" "notes" "query" q "inputs" [] "view" "list"}
        count* {"key" "count" "query" "[:find (count ?e) . :where [?e :object/type \"task\"]]" "inputs" [] "view" "stat"}
        frames (fn [^java.io.ByteArrayOutputStream out]
                 (vec (for [part (str/split (.toString out "UTF-8") #"\n\n") :when (str/starts-with? part "data: ")]
                        (json/read-str (subs part 6)))))
        of     (fn [out k] (filterv #(= k (get % "key")) (frames out)))
        until  (fn [f] (loop [n 0] (or (f) (when (< n 100) (Thread/sleep 50) (recur (inc n))))))
        open   (fn [body & [token]]
                 (let [r   (call "/api/follow" body token)
                       out (java.io.ByteArrayOutputStream.)
                       run (future ((:co.fwoar.moldable/stream r) out))]
                   {:r r :out out :run run
                    :id (until #(get (first (frames out)) "stream"))}))]
    (call "/api/schema" {"set" {"ident" ":task/note"}} full)
    (call "/api/facts" {"assert" {"ref" "task:a" "attr" ":object/type" "value" "task"}} full)
    (call "/api/facts" {"assert" {"ref" "task:a" "attr" ":task/note" "value" "first"}} full)
    (testing "it needs `read`, which a visitor with no token has here"
      (let [closed (app/handler root {:anonymous #{}})]
        (doseq [uri ["/api/follow" "/api/follow/subscribe" "/api/follow/unsubscribe"]]
          (is (= 403 (:status (closed {:request-method :post :uri uri :headers {} :body "{}"}))) uri))))
    (testing "one stream: opened with nothing, two sources subscribed, only the one that changed is sent again; unsubscribed, nothing"
      (let [{:keys [r out run id]} (open {} full)]
        (is (= 200 (:status r)))
        (is (= "text/event-stream; charset=utf-8" (get-in r [:headers "Content-Type"])))
        (is (= "open" (get (first (frames out)) "type")) "the stream says its id first")
        (is (string? id))
        (is (= [200 {"stream" id "keys" ["count" "notes"]}] (answer (call "/api/follow/subscribe" {"stream" id "sources" [notes count*]} full))))
        (is (= [["first"]] (until #(get (first (of out "notes")) "rows"))))
        (is (= [[1]] (until #(get (first (of out "count")) "rows"))))
        ;; a new note's text changes the notes, never the count
        (call "/api/facts" {"assert" {"ref" "task:a" "attr" ":task/note" "value" "changed"}} full)
        (is (= [["changed"]] (until #(when (= 2 (count (of out "notes"))) (get (peek (of out "notes")) "rows")))))
        (Thread/sleep 300)
        (is (= 1 (count (of out "count"))) "what did not change is not sent again")
        (is (= [200 {"stream" id "keys" ["count"]}] (answer (call "/api/follow/unsubscribe" {"stream" id "keys" ["notes"]} full))))
        (let [before (count (of out "notes"))]
          (call "/api/facts" {"assert" {"ref" "task:a" "attr" ":task/note" "value" "again"}} full)
          (Thread/sleep 400)
          (is (= before (count (of out "notes"))) "a source let go of is sent no more"))
        (testing "a subscription from another token is refused: it cannot read through this stream"
          (is (= 403 (first (answer (call "/api/follow/subscribe" {"stream" id "sources" [notes]} other)))))
          (is (= 403 (first (answer (call "/api/follow/unsubscribe" {"stream" id "keys" ["count"]} other)))))
          (is (= 403 (first (answer (call "/api/follow/subscribe" {"stream" id "sources" [notes]})))) "nor from one with none"))
        (testing "a bad query is that source's error, and the others go on"
          (call "/api/follow/subscribe" {"stream" id "sources" [(assoc notes "key" "bad" "query" "[:find")]} full)
          (is (string? (until #(get (first (of out "bad")) "error")))))
        (future-cancel run)))
    (testing "a stream opened with its sources sends them at once; one that has ended is gone (410), its subscriptions forgotten"
      (let [{:keys [out run id]} (open {"sources" [notes]} full)]
        (is (= [["again"]] (until #(get (first (of out "notes")) "rows"))))
        (future-cancel run)
        (is (= 410 (until #(let [s (first (answer (call "/api/follow/subscribe" {"stream" id "sources" [count*]} full)))] (when (= 410 s) s)))))
        (is (= 410 (first (answer (call "/api/follow/subscribe" {"stream" "nonesuch" "sources" [count*]} full)))))))))

