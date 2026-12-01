(ns co.fwoar.moldable-test
  "The framework on an application that is not a wiki: a graph of people with
  attributes of its own, told to the framework with `adapt!`. Run from the
  library's own directory, so nothing of the wiki is on the classpath."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.ui :as ui]
            [datascript.core :as d]))

(def db
  (d/db-with (d/empty-db {:person/id {:db/unique :db.unique/identity}
                          :person/knows {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}
                          :type/name {:db/unique :db.unique/identity}})
             [{:type/name "person"}
              {:db/id -1 :person/id "ada" :person/name "Ada" :person/knows [-2]}
              {:db/id -2 :person/id "grace" :person/name "Grace"}]))

(defn- adapt! []
  (g/adapt! {:entid        (fn [db ref] (d/entid db [:person/id ref]))
             :object?      (fn [db eid] (some? (:person/id (d/entity db eid))))
             :describe     (fn [db eid]
                             (let [e (d/entity db eid)]
                               {:eid eid :ref (:person/id e) :title (or (:person/name e) (str "#" eid))
                                :ns "person" :exists true}))
             :primary-type (fn [_ _] "person")
             :href         (fn [ref] (str "/people/" ref))
             :link-attr    :person/knows}))

(deftest the-store-builds-another-applications-graph
  (adapt!)
  (g/adapt! {:ident :person/id})
  (let [schema {":person/id"    {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":person/name"  {":graph/layer" "base"}
                ":person/knows" {":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many"
                                 ":graph/layer" "authored"}
                ":type/name"    {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":type/isa"     {":db/cardinality" ":db.cardinality/many" ":graph/layer" "base"}
                ":entity/isa"   {":db/cardinality" ":db.cardinality/many" ":graph/layer" "derived"}
                ":attr/ident"   {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":attr/kind"    {":graph/layer" "base"}
                ":attr/layer"   {":graph/layer" "base"}
                ":tx/source"    {":graph/layer" "base"}
                ":tx/label"     {":graph/layer" "base"}
                ":tx/file"      {":graph/layer" "base"}}
        {:keys [db warnings llm-report]}
        (g/build-db {:schema schema
                     :base [[{":type/name" "person"}
                             {":person/id" "ada" ":person/name" "Ada"}]]
                     :authored [{:file "people/0001.json"
                                 :data [{":person/id" "ada" ":person/knows" [[":person/id" "grace"]]
                                         ":person/name" "Ada L." ":entity/isa" ["wizard"] ":nope/x" 1}]}]})]
    (is (= [{:file "people/0001.json" :datoms 5 :minted 1}] llm-report))
    (testing "an authored layer asserts what is its own, and a ref it names is minted"
      (is (= #{"grace"} (set (d/q '[:find [?k ...] :where [?a :person/id "ada"] [?a :person/knows ?g] [?g :person/id ?k]] db))))
      (is (= "Ada L." (:person/name (d/entity db [:person/id "ada"]))) "an attribute of an unprotected layer may be asserted"))
    (testing "what is derived or unknown is dropped, with a warning"
      (is (some #(re-find #":entity/isa is derived-derived; an authored layer must not assert it" %) warnings))
      (is (some #(re-find #"unknown attribute :nope/x \(add it to the schema\)" %) warnings)))
    (testing "every object has its types, and the schema describes itself"
      (is (= #{"person"} (:entity/isa (d/entity db [:person/id "grace"]))))
      (is (= "ref" (:attr/kind (d/entity db [:attr/ident :person/knows])))))))

(deftest another-application
  (adapt!)
  (let [doc {:ui/title "People"
             :ui/state {:who nil}
             :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}
                          :known  {:query '[:find ?k :in $ ?p :where [?p :person/knows ?k]]
                                   :inputs [[:state :who]]}}
             :ui/commands {:pick {:doc "Show whom they know" :args [[:who :person]] :do [[:set :who :who]]}}
             :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
             :ui/layout [:row {} [:table {:source :people}] [:list {:source :known}]]}]
    (testing "a document is checked and drawn with no wiki in sight"
      (is (empty? (ui/check doc nil)))
      (let [{:keys [html problems title]} (ui/render {:db db :schema {}} doc {:state {:who "ada"}})]
        (is (= "People" title))
        (is (empty? problems))
        (is (str/includes? html "Ada"))
        (is (str/includes? html "href=\"/people/grace\"") "an object's address is the application's")
        (is (str/includes? html "data-pt=\"person\"") "and so is its type")))
    (testing "a slot holding a ref is bound to the application's entity"
      (let [{:keys [html]} (ui/render {:db db :schema {}} doc {:state {:who "grace"}})]
        (is (not (str/includes? html "href=\"/people/ada\" title=\"ada\"><span class=\"g-ns g-ns-person\">person</span>Ada</a></li>")))))
    (testing "the command table carries the document's command over the framework's"
      (let [table (ui/table doc db)]
        (is (contains? (get table "commands") "pick"))
        (is (contains? (get table "commands") "open"))
        (is (not (contains? (get table "commands") "ask")) "the wiki's commands are not the framework's")))
    (testing "only the framework's capabilities exist"
      (is (= #{:place :inspect} (set (keys @ui/capabilities)))))
    (is (nil? (find-ns 'wiki.ui)))))
