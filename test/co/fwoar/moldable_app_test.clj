(ns co.fwoar.moldable-app-test
  "The framework as an application by itself (co.fwoar.moldable.app): an empty
  directory is a project, and what the client asks of it is answered. (Its own
  test namespace, run by itself: the application sets the framework's host.)"
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.app :as app]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "moldable" (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest an-empty-directory-is-an-application
  (let [root (temp-dir)
        h    (app/handler root)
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
        (is (= [] (get (body (get* "/api/ui")) "uis")))
        (is (some #{"table"} (map #(subs (get % "tag") 1) (get (body (get* "/api/ui")) "components"))))
        (is (= {"ops" ["design"]} (body (get* "/api/session"))))
        (is (= 404 (:status (get* "/api/ui/main")))))
      (testing "a working copy is drawn, saved, and then shown"
        (let [source "{:ui/title \"Main\" :ui/layout [:stack {} [:heading {} \"Hello\"]]}"
              draft  (body (post "/api/ui-draft" {"source" source "commands" [["set-title" "Home"]] "state" {}}))]
          (is (str/includes? (get draft "html") "Hello"))
          (is (str/includes? (get draft "source") "\"Home\""))
          (is (= {"name" "main" "problems" 0} (body (post "/api/ui-save" {"name" "main" "source" (get draft "source")}))))
          (is (.isFile (io/file root "ui" "main.edn")))
          (is (= ["main"] (map #(get % "name") (get (body (get* "/api/ui")) "uis"))))
          (let [page (body (get* "/api/ui/main"))]
            (is (= "Home" (get page "title")))
            (is (str/includes? (get page "html") "Hello")))))
      (testing "its graph is built from its files, and asked by name"
        (.mkdirs (io/file root "graph" "authored"))
        (spit (io/file root "graph" "authored" "0001.json")
              (json/write-str [{":type/name" "person"}
                               {":object/id" "ada" ":object/title" "Ada" ":object/type" "person"}]))
        (is (= [["ada"]] (get (body (get* "/api/graph" (str "fn=q&args=" (java.net.URLEncoder/encode
                                                                         (json/write-str ["[:find ?i :where [?e :object/type \"person\"] [?e :object/id ?i]]"])
                                                                         "UTF-8"))))
                              "result"))))
      (testing "a project's own frame takes the framework's place"
        (spit (io/file root "ui" "shell.edn")
              "{:ui/title \"Shell\" :ui/layout [:region {:name \"shell\"} [:el {:id \"mine\"}] [:el {:tag \"main\" :id \"article\"}]]}")
        (is (str/includes? (:body (get* "/")) "<div id=\"mine\"></div>")))
      (finally
        (doseq [f (reverse (file-seq root))] (.delete ^java.io.File f))))))
