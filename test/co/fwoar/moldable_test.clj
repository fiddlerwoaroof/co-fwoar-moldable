(ns co.fwoar.moldable-test
  "The framework on an application that is not a wiki: a graph of people with
  attributes of its own, told to the framework with `adapt!`. Run from the
  library's own directory, so nothing of the wiki is on the classpath."
  (:require [clojure.data.json]
            [clojure.edn :as edn]
            [clojure.java.io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.api]
            [co.fwoar.moldable.builtin :as builtin]
            [co.fwoar.moldable.cut :as cut]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.markdown-presentations :as markdown-presentations]
            [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.objects]
            [co.fwoar.moldable.openai :as openai]
            [co.fwoar.moldable.plugin :as plugin]
            [co.fwoar.moldable.progress :as progress]
            [co.fwoar.moldable.prompt :as prompt]
            [co.fwoar.moldable.recording :as recording]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.command-views :as command-views]
            [co.fwoar.moldable.working-copy :as copy]
            [co.fwoar.moldable.store :as store]
            [co.fwoar.moldable.toolbar :as toolbar]
            [co.fwoar.moldable.ui :as ui]
            [co.fwoar.moldable.views :as views]
            [co.fwoar.moldable.db :as d]))

(def db
  (d/db-with (d/empty-db {:person/id {:db/unique :db.unique/identity}
                          :person/knows {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}
                          :type/name {:db/unique :db.unique/identity}})
             [{:type/name "person"}
              {:db/id -1 :person/id "ada" :person/name "Ada" :person/knows [-2]}
              {:db/id -2 :person/id "grace" :person/name "Grace"}]))

(defn- bare
  "A drawing without what its regions say they present (`data-presents`): for what is
  asked here of its markup otherwise. What they say is a test of its own."
  [html]
  (str/replace html #" data-presents=\"[^\"]*\"" ""))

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

(deftest a-transaction-is-counted-by-what-it-changed-net
  ;; DataScript reports each step of an entity stated several times in one transaction
  ;; (Datahike only the net); the count is of what changed, on either engine
  (let [net  #(#'g/net-count (:tx-data (d/transact! %1 %2)))
        conn (d/create-conn {:k {:db/unique :db.unique/identity}})]
    (testing "a new entity's value A, then B, then A again: its key and A are added"
      (let [rep (d/transact! conn [{:k "x" :v "A"} {:k "x" :v "B"} {:k "x" :v "A"}])]
        (is (< 2 (count (:tx-data rep))) "DataScript reports the churn")
        (is (= 2 (#'g/net-count (:tx-data rep))))))
    (testing "A to B and back to A again is no change"
      (is (zero? (net conn [{:k "x" :v "B"} {:k "x" :v "A"}]))))
    (testing "a value retracted and added again is no change"
      (is (zero? (net conn [[:db/retract [:k "x"] :v "A"] [:db/add [:k "x"] :v "A"]]))))
    (testing "a value added and retracted is no change"
      (is (zero? (net conn [[:db/add [:k "x"] :w "Z"] [:db/retract [:k "x"] :w "Z"]]))))
    (testing "a plain change is a retraction and an addition"
      (is (= 2 (net conn [{:k "x" :v "C"}]))))))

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

(deftest a-column-may-be-one-key-of-a-json-value
  (adapt!)
  (let [db (d/db-with (d/empty-db {:person/id {:db/unique :db.unique/identity}})
                      [{:person/id "ada" :person/note "{\"mood\":\"glad\",\"age\":36,\"likes\":[\"sums\"]}"}
                       {:person/id "grace" :person/note "not json"}])
        q   "[:find ?id (field ?n \"mood\") (field ?n \"age\") (field ?n \"likes\") :where [?p :person/id ?id] [?p :person/note ?n]]"
        {:keys [rows info]} (g/execute db q)]
    (testing "(field ?v k) reads one key of the JSON object ?v holds; a list as its JSON text, nothing where ?v is no such object"
      (is (= [["ada" "glad" 36 "[\"sums\"]"] ["grace" nil nil nil]] (sort-by first rows))))
    (testing "the column is headed by its key"
      (is (= ["id" "mood" "age" "likes"] (views/column-headings info rows))))
    (testing "the same of a map query, and of a scalar find"
      (is (= [["glad"]] (:rows (g/execute db (pr-str '{:find [(field ?n "mood")] :where [[?p :person/id "ada"] [?p :person/note ?n]]})))))
      (is (= [["glad"]] (:rows (g/execute db "[:find (field ?n \"mood\") . :where [?p :person/id \"ada\"] [?p :person/note ?n]]")))))))

(deftest a-json-object-may-be-read-as-rows-of-its-keys
  (adapt!)
  (let [db (d/db-with (d/empty-db {:person/id {:db/unique :db.unique/identity}})
                      [{:person/id "ada" :person/note "{\"ref\":\"ada\",\"mood\":\"glad\",\"age\":36,\"likes\":[\"sums\"]}"}
                       {:person/id "grace" :person/note "not json"}])
        {:keys [rows info]} (g/execute db "[:find ?id (entries ?n \"ref\") :where [?p :person/id ?id] [?p :person/note ?n]]")]
    (testing "(entries ?v k…) is a row for each key of the JSON object ?v holds, but those named, in key order; none where ?v is no object"
      (is (= [["ada" "age" 36] ["ada" "likes" "[\"sums\"]"] ["ada" "mood" "glad"]] rows)))
    (testing "its two columns are headed key and value"
      (is (= ["id" "key" "value"] (views/column-headings info rows))))))

(deftest a-long-list-shows-its-first-rows-and-asks-for-more
  (adapt!)
  (let [doc  {:ui/title "People"
              :ui/state {:shown nil}
              :ui/sources {:people {:query '[:find ?n :where [?p :person/name ?n]]}}
              :ui/layout [:stack {} [:list {:source :people :limit 1 :shown :shown}]]}
        html (fn [state] (:html (ui/render {:db db :schema {}} doc {:state state})))]
    (testing "a list shows :limit rows, says how many there are, and has a gadget that shows more"
      (is (empty? (ui/check doc nil)))
      (let [h (html {})]
        (is (= 1 (count (re-seq #"<li>" h))))
        (is (str/includes? h "showing 1 of 2 rows"))
        (is (str/includes? h (str "[&quot;set-slot&quot;,&quot;shown&quot;,&quot;=2&quot;]")))))
    (testing "what the slot holds is how many it shows"
      (let [h (html {:shown "=2"})]
        (is (= 2 (count (re-seq #"<li>" h))))
        (is (not (str/includes? h "showing")))))))

(deftest a-workflow-says-how-far-it-has-come
  (adapt!)
  (progress/workflow! :errand {:doc "an errand (invented)"
                               :steps [{:step "ask" :label "Asked"}
                                       {:step "fetch" :label "Fetched" :awaits "someone to go"}
                                       {:step "bring" :label "Brought"}]})
  (let [wf (progress/workflow :errand)]
    (testing "a step not known is settled by the order: the first awaits its action or is due, the rest pending"
      (is (= [[1 "ask" "Asked" "due" ""] [2 "fetch" "Fetched" "pending" "someone to go"] [3 "bring" "Brought" "pending" ""]]
             (progress/progress wf [])))
      (is (= ["done" "awaiting" "pending"] (map #(nth % 3) (progress/progress wf [["ask" "done"]]))))
      (is (= ["done" "running" "pending"] (map #(nth % 3) (progress/progress wf [["ask" "done"] ["fetch" "running"]]))))
      (is (= ["done" "skipped" "due"] (map #(nth % 3) (progress/progress wf [["ask" "done"] ["fetch" "skipped"]]))))
      (is (= ["done" "done" "due"] (map #(nth % 3) (progress/progress wf [["ask" "done"] ["fetch" "done"] ["fetch" "running"]]))
             (map #(nth % 3) (progress/progress wf [["ask" "done"] ["fetch" "running"] ["fetch" "done"]])))
          "two rows of a step: the most it is known to have come to, whatever their order"))
    (testing "the view draws it from a source of [step state], and a source followed says what to ask again"
      (let [doc {:ui/title "Errand"
                 :ui/sources {:known {:query '[:find ?step ?state :where [?p :person/id "ada"] [(ground "ask") ?step] [(ground "done") ?state]]
                                      :follow true}}
                 :ui/layout [:workflow {:of "errand" :source :known :title "The errand"}]}
            html (:html (ui/render {:db db :schema {}} doc {}))]
        (is (empty? (ui/check doc nil)))
        (is (str/includes? html "data-key=\"fetch\" data-state=\"awaiting\""))
        (is (str/includes? html "<span class=\"ui-step-awaits\">someone to go</span>"))
        (is (str/includes? html "data-follow=\""))
        (is (= "awaiting" (get-in (ui/panes {:db db :schema {}} doc {}) ["root" "steps" 1 "state"])))))
    (testing "what a stream of a followed source sends: data, cells, and a table's body"
      (let [p (progress/payload {:db db :schema {}} "[:find ?n :where [?p :person/id \"ada\"] [?p :person/name ?n]]" [] "table" {})]
        (is (= [["Ada"]] (get p "rows")))
        (is (= [["Ada"]] (get p "cells")))
        (is (str/includes? (get p "html") "Ada"))))))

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
      (is (empty? (ui/check (assoc doc :ui/internal true) nil)))
      (is (= [:ui/internal] (:path (first (ui/check (assoc doc :ui/internal "yes") nil)))))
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
    (testing "the framework's capabilities, and no application's"
      (is (= #{:place :inspect :commands :markdown :markdown-doc :page :import :schema :facts :history :query :query-data :query-presets :opens :outbox} (set (keys @ui/capabilities)))))
    (testing "Markdown is drawn: a piece of text, or the text an object's ref names (GitHub's dialect)"
      (let [draw (fn [layout] (:html (ui/render {:db db :schema {}} {:ui/title "t" :ui/layout layout}
                                                {:text (fn [ref] (when (= ref "ada") "# Ada\n\n## Works\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n## Works\n"))})))]
        (is (str/includes? (draw [:markdown {:text "some *text*"}]) "<p>some <em>text</em></p>"))
        (let [html (draw [:stack {} [:markdown {:as :body :object "ada"}]])]
          (is (str/includes? html "<div class=\"ui-markdown\" data-ref=\"ada\"><h1 data-pt=\"heading\" data-pobj=\"ada\" data-pvalue=\"1\" data-pprose=\"1\" id=\"ada\">Ada</h1>"))
          (is (str/includes? html "<table data-pt=\"markdown-table\"") "tables are GitHub's")
          (is (str/includes? html "id=\"works\">Works</h2>"))
          (is (str/includes? html "id=\"works-2\">Works</h2>") "a repeated heading's id is numbered"))
        (is (str/includes? (draw [:markdown {:object "nobody"}]) "ui-waiting") "no text at hand: it waits")
        (testing "and it is a data source: its headings"
          (let [doc {:ui/title "t"
                     :ui/sources {:toc {:from :body :relation :sections}}
                     :ui/layout [:stack {} [:markdown {:as :body :object "ada"}] [:table {:source :toc}]]}
                html (:html (ui/render {:db db :schema {}} doc {:text (fn [_] "# A\n\n## One\n\n## Two\n")}))]
            (is (str/includes? html "One"))
            (is (str/includes? html "two"))
            (is (not (str/includes? html "g-val")) "plain text where no type is said")
            (testing "whose plain values are presentations where the column says of what"
              (let [doc  (assoc doc
                                :ui/types {:word {:isa :value}}
                                :ui/layout [:stack {} [:markdown {:as :body :object "ada"}]
                                            [:table {:source :toc :presents [:word :word :word]}]])
                    snap {:db db :schema {}}
                    opts {:text (fn [_] "# A\n\n## One\n\n## Two\n")}]
                (is (re-find #"<td><span class=\"g-val\" data-pt=\"word\" data-pobj=\"One\"" (:html (ui/render snap doc opts))))
                (is (some #{{"object" "One" "type" "word" "value" true "text" "One"}}
                          (tree-seq coll? seq (ui/panes snap doc opts)))
                    "in the pane a port draws too")))))))
    (is (nil? (find-ns 'wiki.ui)))))

(deftest a-list-detail-marks-what-is-chosen
  ;; ticket 2d176c9e (facts#45b75575): the collection marks the row its detail shows
  (adapt!)
  (let [doc {:ui/title "People"
             :ui/state {:who nil}
             :ui/slots {:who {:type :person}}
             :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
             :ui/commands {:pick {:doc "Read about them" :args [[:who :person]] :do [[:set :who :who]]}}
             :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
             :ui/layout [:list-detail
                         [:stack [:table {:source :people :title "People"}]]
                         [:inspector {:slot :who}]]}
        html  (fn [state] (:html (ui/render {:db db :schema {}} doc {:state state})))
        table (fn [state] (get-in (ui/panes {:db db :schema {}} doc {:state state})
                                  ["root" "children" 0 "children" 0]))
        named (fn [p i] (get-in p ["rows" i 0 "object"]))]
    (testing "nothing chosen: no row is marked"
      (is (not (str/includes? (html {}) "aria-current")))
      (is (= [] (get (table {}) "chosen"))))
    (testing "the row the detail shows is marked, in the HTML and in the pane"
      (let [h (html {:who "grace"})
            p (table {:who "grace"})]
        (is (= 1 (count (re-seq #"aria-current=\"true\"" h))))
        (is (re-find #"<tr aria-current=\"true\"><td><a [^>]*href=\"/people/grace\"" h))
        (is (= ["grace"] (map #(named p %) (get p "chosen"))))
        (is (= "who" (get-in p ["props" "chosen"])) "the table is given the detail's slot")))
    (testing "a table that names its own slot keeps it"
      (let [doc (assoc doc :ui/state {:who nil :other nil}
                       :ui/layout [:list-detail
                                   [:table {:source :people :chosen :other}]
                                   [:inspector {:slot :who}]])
            p   (get-in (ui/panes {:db db :schema {}} doc {:state {:who "grace" :other "ada"}}) ["root" "children" 0])]
        (is (= ["ada"] (map #(named p %) (get p "chosen"))))))
    (testing "a table outside a list-detail says nothing of it"
      (let [p (get-in (ui/panes {:db db :schema {}} (assoc doc :ui/layout [:table {:source :people}]) {:state {:who "grace"}})
                      ["root"])]
        (is (not (contains? p "chosen")))))))

(deftest rows-become-entities-by-a-mapping
  (let [imp (fn [sym] @(requiring-resolve (symbol "co.fwoar.moldable.import" (name sym))))
        csv "Name,Maker,Year,Note\n\"Cask, 23\",Stag's Leap,1985,\"said \"\"fine\"\"\"\nUnknown,Ridge,n/a,\n"
        t   ((imp 'table) csv "csv" {:blank ["" "Unknown"]})]
    (testing "a CSV is read as a table: quoted fields, blank values left out, each row numbered"
      (is (= ["Name" "Maker" "Year" "Note"] (:columns t)))
      (is (= [{"#" "1" "Name" "Cask, 23" "Maker" "Stag's Leap" "Year" "1985" "Note" "said \"fine\""}
              {"#" "2" "Maker" "Ridge" "Year" "n/a"}]
             (:rows t))))
    (testing "a mapping makes entities, written as the application says; a row may make several, and one met again is added to"
      (let [out ((imp 'entities)
                 [{:rows (:rows t) :from "wines.csv"
                   :entities [{"ns" "wine" "id" "{#}" "title" "{Name}"
                               "attrs" {":wine/year" {"column" "Year" "as" "long"}
                                        ":wine/maker" {"ref" "maker:{Maker}" "slug" true}}}
                              {"ns" "maker" "id" "{Maker}" "slug" true "title" "{Maker}" "attrs" {}}]}]
                 {:ident ":thing/id" :always (fn [ns] [[":thing/kind" ns]]) :title ":thing/name"
                  :from (fn [froms] [":thing/from" (vec froms)])})]
        (is (= [{":thing/id" "wine:1" ":thing/kind" "wine" ":thing/name" "Cask, 23"
                 ":wine/maker" [":thing/id" "maker:stag-s-leap"] ":wine/year" 1985 ":thing/from" ["wines.csv"]}
                {":thing/id" "maker:stag-s-leap" ":thing/kind" "maker" ":thing/name" "Stag's Leap" ":thing/from" ["wines.csv"]}
                {":thing/id" "wine:2" ":thing/kind" "wine" ":wine/maker" [":thing/id" "maker:ridge"] ":thing/from" ["wines.csv"]}
                {":thing/id" "maker:ridge" ":thing/kind" "maker" ":thing/name" "Ridge" ":thing/from" ["wines.csv"]}]
               out)
            "a value that cannot be read as what the mapping says (n/a as a number) is left out")))
    (testing "a mapping is suggested for a table nobody has mapped, and what a person settles on is a mapping"
      (let [s ((imp 'suggest) t "data/Wine List.csv")]
        (is (= "wine-list" (get s "type")))
        (is (= "Maker" (get s "id")) "a column whose values are all there and all different")
        (is (= "Name" (get s "title")))
        (is (= [":wine-list/name" ":wine-list/maker" ":wine-list/year" ":wine-list/note"] (mapv #(get % "attr") (get s "columns"))))
        (is (= {"tables" [{"file" "data/w.csv"
                           "entities" [{"ns" "wine" "id" "{#}" "slug" true "title" "{Name}"
                                        "attrs" {":wine/year" {"column" "Year" "as" "long"} ":wine/maker" "Maker"}}]}]}
               ((imp 'mapping-of) "data/w.csv"
                {"type" "Wine" "id" "" "title" "Name"
                 "columns" [{"column" "Name" "attr" ":wine/name" "as" "string" "use" false}
                            {"column" "Maker" "attr" "wine/maker" "as" "string" "use" true}
                            {"column" "Year" "attr" ":wine/year" "as" "long" "use" true}]})))))))

(deftest json-lines-lists-and-only-some-rows
  ;; a file of several kinds of thing, one JSON object a line; a list is a cell of several
  ;; values, and a list of objects gives each one's fields to what is made of it
  (let [imp   (fn [sym] @(requiring-resolve (symbol "co.fwoar.moldable.import" (name sym))))
        sep   (imp 'many-sep)
        shape {:ident ":object/id" :always (fn [ns] [[":object/type" ns]]) :title ":object/title"}
        text  (str "{\"_type\":\"memory\",\"key\":\"k1\",\"value\":\"a note\"}\n"
                   "{\"_type\":\"issue\",\"id\":\"t-1\",\"title\":\"One\",\"priority\":2,\"labels\":[\"ui\",\"docs\"]}\n"
                   "\n"
                   "{\"_type\":\"issue\",\"id\":\"t-2\",\"title\":\"Two\",\"labels\":[],"
                   "\"dependencies\":[{\"depends_on_id\":\"t-1\",\"type\":\"blocks\"},"
                   "{\"depends_on_id\":\"t-0\",\"type\":\"parent-child\"},"
                   "{\"depends_on_id\":\"t-3\",\"type\":\"blocks\"}]}\n")
        t     ((imp 'table) text "json")]
    (testing "JSON Lines is read a document a line, and a JSON file as it always was"
      (is (= ["json" "json" "json" "csv"] (mapv (imp 'kind-of) ["a.json" "a.JSONL" "a.ndjson" "a.txt"])))
      (is (= 3 (count (:rows t))))
      (is (= ["_type" "key" "value" "id" "title" "priority" "labels" "dependencies"] (:columns t)))
      (is (= [{"#" "1" "a" "1"} {"#" "2" "a" "2"}] (:rows ((imp 'table) "[{\"a\":1},{\"a\":2}]" "json"))))
      (is (= [{"#" "1" "a" "1"}] (:rows ((imp 'table) "{\"a\":1}\n" "json"))) "a lone object is one row")
      (is (= [{"#" "1" "n" "x"}] (:rows ((imp 'table) "{\"rows\":[{\"n\":\"x\"}]}" "json")))))
    (testing "a list is a cell of several values; an empty one is no cell"
      (is (= (str "ui" sep "docs") (get-in t [:rows 1 "labels"])))
      (is (not (contains? (get-in t [:rows 2]) "labels")))
      (is (= 3 (count (str/split (get-in t [:rows 2 "dependencies"]) (re-pattern sep))))))
    (testing "an entity is made only of the rows its `where` asks for; `each` over a list of objects reads their fields"
      (let [out ((imp 'entities)
                 [{:rows (:rows t)
                   :entities [{"ns" "issue" "id" "{id}" "title" "{title}" "where" {"_type" "issue"}
                               "attrs" {":issue/priority" {"column" "priority" "as" "long"}
                                        ":issue/label" {"each" "labels" "ref" "label:{labels}"}
                                        ":issue/blocked-by" {"each" "dependencies" "where" {"dependencies.type" "blocks"}
                                                             "ref" "issue:{dependencies.depends_on_id}"}
                                        ":issue/parent" {"each" "dependencies" "where" {"dependencies.type" ["parent-child"]}
                                                         "ref" "issue:{dependencies.depends_on_id}"}
                                        ":issue/edge-kind" {"each" "dependencies" "column" "dependencies.type"}}}
                              {"ns" "note" "id" "{key}" "where" {"_type" ["memory" "lesson"]} "attrs" {":note/text" "value"}}
                              {"ns" "edge" "each" "dependencies" "where" {"dependencies.type" "blocks"}
                               "id" "{id}-{dependencies.depends_on_id}" "attrs" {}}]}]
                 shape)]
        (is (= [{":object/id" "note:k1" ":object/type" "note" ":note/text" "a note"}
                {":object/id" "issue:t-1" ":object/type" "issue" ":object/title" "One"
                 ":issue/label" [[":object/id" "label:ui"] [":object/id" "label:docs"]] ":issue/priority" 2}
                {":object/id" "issue:t-2" ":object/type" "issue" ":object/title" "Two"
                 ":issue/blocked-by" [[":object/id" "issue:t-1"] [":object/id" "issue:t-3"]]
                 ":issue/edge-kind" ["blocks" "parent-child"]
                 ":issue/parent" [[":object/id" "issue:t-0"]]}
                {":object/id" "edge:t-2-t-1" ":object/type" "edge"}
                {":object/id" "edge:t-2-t-3" ":object/type" "edge"}]
               out))))))

(deftest a-plugin-reads-another-kind-of-file-and-a-cell-may-hold-several-values
  ;; a format is a reader a plugin registers; what a file repeats or lists is one cell of
  ;; several values, which a mapping makes several values, or several things, of
  (let [imp   (fn [sym] @(requiring-resolve (symbol "co.fwoar.moldable.import" (name sym))))
        sep   (imp 'many-sep)
        shape {:ident ":object/id" :always (fn [ns] [[":object/type" ns]]) :title ":object/title"}]
    (try
      (is (= ["csv" "json"] ((imp 'kinds))))
      (is (= "csv" ((imp 'kind-of) "concerts.cal")) "an extension nothing reads is read as CSV")
      (binding [plugin/*plugin* "cal"]
        ((imp 'reader!) "cal" {:doc "a test calendar"
                               :read (fn [text]
                                       {:columns ["UID" "SUMMARY" "DTSTART" "X-SHOW-COMPOSER" "X-SHOW-VENUE" "DTSTAMP"]
                                        :rows (for [line (str/split-lines text)
                                                    :let [[uid summary start composers venue] (str/split line #"\|")]]
                                                [["UID" uid] ["SUMMARY" summary] ["DTSTART" start]
                                                 ["X-SHOW-COMPOSER" (str/replace composers ";" sep)] ["X-SHOW-VENUE" venue]
                                                 ["DTSTAMP" "2026-11-05T16:04:24Z"]])})}))
      (is (= ["cal" "csv" "json"] (sort ((imp 'kinds)))))
      (is (= "cal" ((imp 'kind-of) "Concerts.CAL")))
      (let [t ((imp 'table) "a1|Late sonatas|2027-02-17T19:00:00|Beethoven;Saariaho|Zipper Hall\nb2|Quartets|2027-03-01T20:00:00|Beethoven|Zipper Hall" "cal")
            s ((imp 'suggest) t "data/shows.cal")]
        (is (= 2 (count (:rows t))))
        (is (= ["shows" "UID" "SUMMARY"] (mapv s ["type" "id" "title"])) "a calendar's uid names a row, its summary is what it is called")
        (is (= [[":shows/uid" "string" false false] [":shows/summary" "string" false true] [":shows/dtstart" "datetime" false true]
                [":shows/composer" "ref" true true] [":shows/venue" "string" false true] [":shows/dtstamp" "datetime" false false]]
               (mapv (juxt #(get % "attr") #(get % "as") #(get % "many") #(get % "use")) (get s "columns")))
            "extension columns lose what they all begin with; a list of names is several links; what says how the file was made is not kept")
        (is (= "composer" (get-in s ["columns" 3 "of"])))
        (let [m ((imp 'mapping-of) "data/shows.cal"
                 {"type" "show" "id" "UID" "title" "SUMMARY"
                  "columns" [{"column" "DTSTART" "attr" ":show/start" "as" "datetime" "use" true}
                             {"column" "X-SHOW-COMPOSER" "attr" ":show/composer" "as" "ref" "of" "composer" "many" true "use" true}
                             {"column" "X-SHOW-VENUE" "attr" ":show/venue" "as" "ref" "of" "venue" "use" true}
                             {"column" "DTSTAMP" "attr" ":show/stamp" "as" "datetime" "use" false}]})
              es ((imp 'entities) [{:rows (:rows t) :entities (get-in m ["tables" 0 "entities"])}] shape)
              by (into {} (map (juxt #(get % ":object/id") identity)) es)]
          (is (= {":show/composer" "ref" ":show/start" "value" ":show/venue" "ref"} ((imp 'attributes) m)) "the mapping is the schema")
          (is (= #{":show/composer"} ((imp 'many) m)) "and says which attributes have several values")
          (is (= ["show" "composer" "venue"] (mapv #(get % "ns") (get-in m ["tables" 0 "entities"]))) "a link's target is a kind of thing of its own")
          (is (= #{"show:a1" "show:b2" "composer:beethoven" "composer:saariaho" "venue:zipper-hall"} (set (keys by))) "one thing of each name, however often it is met")
          (is (= [[":object/id" "composer:beethoven"] [":object/id" "composer:saariaho"]] (get-in by ["show:a1" ":show/composer"])))
          (is (= [[":object/id" "composer:beethoven"]] (get-in by ["show:b2" ":show/composer"])))
          (is (= [":object/id" "venue:zipper-hall"] (get-in by ["show:a1" ":show/venue"])))
          (is (= "2027-02-17T19:00:00" (get-in by ["show:a1" ":show/start"])) "a date and time is ISO text, seconds and all")
          (is (= "Saariaho" (get-in by ["composer:saariaho" ":object/title"])))))
      (testing "a comma-separated column is several values with a separator said; a cell of several read as one is a list in words"
        (let [t  ((imp 'table) "id,tags,when\n1,\"red, dry\",2027-02-17T19:00\n" "csv")
              es ((imp 'entities) [{:rows (:rows t)
                                    :entities [{"ns" "wine" "id" "{id}"
                                                "attrs" {":wine/tag" {"column" "tags" "each" "tags" "sep" ","}
                                                         ":wine/tags" "tags"
                                                         ":wine/at" {"column" "when" "as" "datetime"}
                                                         ":wine/bad" {"column" "tags" "as" "datetime"}}}]}]
                                  shape)]
          (is (= ["red" "dry"] (get (first es) ":wine/tag")))
          (is (= "red, dry" (get (first es) ":wine/tags")))
          (is (= "2027-02-17T19:00:00" (get (first es) ":wine/at")))
          (is (not (contains? (first es) ":wine/bad")))))
      (finally (plugin/forget! "cal")))))

(defn- json-ready?
  "Only what JSON carries: string keys, strings, numbers, booleans, nil, vectors."
  [x]
  (cond (map? x)    (every? (fn [[k v]] (and (string? k) (json-ready? v))) x)
        (vector? x) (every? json-ready? x)
        :else       (or (string? x) (number? x) (boolean? x) (nil? x))))

(deftest every-component-takes-an-id-and-classes
  (adapt!)
  (let [library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:section {:title "A person"} [:text "who"]]}}
        draw    (fn [layout] (ui/render {:db db :schema {}} {:ui/title "t" :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
                                                             :ui/layout layout}
                                        {:library library}))
        html    (comp bare :html draw)]
    (testing "they go on the element that is the component"
      (is (str/includes? (html [:stack {:id "top" :class "wide tall"} [:text "x"]]) "<div id=\"top\" class=\"ui-stack wide tall\">")
          "the id first, the classes after the component's own")
      (is (str/includes? (html [:text {:id "p"} "one" "two"]) "<p id=\"p\">one</p><p>two</p>") "the first element, where there are several")
      (is (re-find #"<table id=\"people\" class=\"[^\"]*narrow\"" (html [:table {:source :people :id "people" :class "narrow"}]))
          "a table's is its <table>, not the panel around it")
      (is (str/includes? (html [:links {:id "nav" :class "top" :items [["Home" "/" "home"]]}]) "<nav id=\"nav\" class=\"top\"><a href=\"/\"")))
    (testing "a composite's go to the root of what it is made of"
      (is (str/includes? (html [:person-card {:object "ada" :id "card" :class "brief"}]) "<section id=\"card\" class=\"ui-section brief\">")))
    (testing "a pane carries them, for a port"
      (is (= {"id" "top" "class" "wide"}
             (get-in (ui/panes {:db db :schema {}} {:ui/title "t" :ui/layout [:stack {:id "top" :class "wide"}]} {}) ["root" "props"]))))
    (testing "they are text, and nothing else is taken that a component did not publish"
      (is (seq (:problems (draw [:stack {:id 3}]))))
      (is (seq (:problems (draw [:stack {:colour "red"}])))))
    (testing "the vocabulary lists them for every component, marked as common"
      (is (every? (fn [{:keys [props]}] (= #{:id :class} (set (map :name (filter :common props)))))
                  (ui/vocabulary library))))))

(deftest a-frame-is-made-of-parts-named-for-what-they-are
  (adapt!)
  (let [doc  {:ui/title "Frame"
              :ui/layout [:region {:name "shell"}
                          [:sidebar {:class "side"} [:links {:items [["Home" "/" "home"]]}]]
                          [:main {:id "main"}
                           [:place {:name "article" :role "article" :class "reveal"}]
                           [:rail {:label "About this"}
                            [:place {:name "toc" :role "navigation" :label "On this page" :hidden true}]]
                           [:place {:name "data" :role "data"}]]]}
        html (:html (ui/render {:db db :schema {}} doc {}))]
    (is (empty? (ui/check doc nil)))
    (is (str/includes? html "<aside class=\"side\"><nav><a href=\"/\""))
    (is (str/includes? html "<main id=\"main\"><article id=\"article\" class=\"reveal\"></article>") "a place's id is its name")
    (is (str/includes? html "<div aria-label=\"About this\" role=\"complementary\"><nav id=\"toc\" aria-label=\"On this page\" hidden></nav></div>"))
    (is (str/includes? html "<script id=\"data\" type=\"application/json\"></script>") "a place for data holds no code")
    (is (= ["sidebar" "main"] (map #(get % "tag") (get-in (ui/panes {:db db :schema {}} doc {}) ["root" "children"]))))
    (is (seq (ui/check {:ui/title "t" :ui/layout [:el {:tag "main"}]} nil)) "there is no plain element to make a frame of")))

(deftest more-ways-to-lay-out
  (adapt!)
  (let [library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:heading {:level 3} "a person"]}
                 :person-line {:presents :person :title "Line" :order 60 :props {:object {:type :object}}
                               :layout [:text "one line"]}}
        doc     {:ui/title "Laid out" :ui/state {:tab nil :who "ada"}
                 :ui/layout [:stack
                             [:tabs {:titles ["One" "Two"] :slot :tab} [:text "first"] [:text "second"]]
                             [:tiles {:size "huge"} [:text "a"] [:text "b"]]
                             [:panel {:title "Framed"} [:text "in"]]
                             [:details {:summary "More" :open true} [:divider] [:link {:to "/ui/browse" :label "Browse"}]]
                             [:object-view {:object [:state :who]}]
                             [:object-view {:object [:state :who] :view "person-line"}]
                             [:object-view {:object [:state :who] :view "no-such-view" :empty "no such view"}]]}
        draw    (fn [state] (bare (:html (ui/render {:db db :schema {}} doc {:library library :state state}))))
        kids    (get-in (ui/panes {:db db :schema {}} doc {:library library :state {:tab "=Two"}}) ["root" "children"])]
    (is (empty? (ui/check doc library)))
    (testing "tabs show one child: the first, then the one whose title the slot holds"
      (is (str/includes? (draw {}) "<p>first</p>"))
      (is (not (str/includes? (draw {}) "<p>second</p>")))
      (is (str/includes? (draw {:tab "=Two"}) "<div class=\"ui-tab-body\" role=\"tabpanel\"><p>second</p></div>"))
      (is (= 1 (get (first kids) "shown")))
      (is (= ["set-slot" "tab" "=One"] (get-in (first kids) ["tabs" 0 "activate"])) "a tab is a gadget: its command puts its title in the slot")
      (is (= 2 (count (get (first kids) "children"))) "a port is given every child, and shows the one"))
    (testing "tiles, a panel, what folds, a rule and a link"
      (is (str/includes? (draw {}) "<div class=\"ui-tiles ui-tiles-medium\"><div class=\"ui-tile\"><p>a</p></div>") "a size it does not know is the middle one")
      (is (str/includes? (draw {}) "<section class=\"ui-panel\"><header class=\"ui-view-head\"><h3 class=\"ui-title\">Framed</h3></header>"))
      (is (str/includes? (draw {}) "<details class=\"ui-details\" open><summary>More</summary>"))
      (is (str/includes? (draw {}) "<hr class=\"ui-divider\"><a class=\"ui-link\" href=\"/ui/browse\">Browse</a>")))
    (testing "an object through one of its type's views: the first, or the one named"
      (is (str/includes? (draw {}) "<h3>a person</h3>"))
      (is (str/includes? (draw {}) "<p>one line</p>"))
      (is (str/includes? (draw {}) "<p class=\"g-empty\">no such view</p>"))
      (is (= ["person-card" "person-line" nil] (map #(get % "view") (drop 4 kids))))
      (is (= "heading" (get-in (nth kids 4) ["pane" "tag"])) "its pane is the view's own"))))

(deftest items-are-shown-by-views-of-their-type
  (adapt!)
  (let [library {:person-card  {:presents :person :title "Card" :props {:object {:type :object}}
                                :layout [:heading {:level 3} "a person"]}
                 :person-brief {:presents :person :title "Brief" :order 60 :props {:object {:type :object}}
                                :sources {:name {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                                :layout [:stat {:source :name}]}
                 :year-brief   {:presents :year :props {:object {:type :object}} :layout [:text "a year"]}}
        doc     {:ui/title "People"
                 :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}
                              :names  {:query '[:find ?n :where [_ :person/name ?n]]}}
                 :ui/layout [:stack
                             [:list {:source :people}]
                             [:list {:source :people :view "person-brief"}]
                             [:list {:source :people :view ["year-brief" "person-brief"]}]
                             [:list {:source :people :view "year-brief"}]
                             [:list {:source :names :view "person-brief"}]
                             [:tiles {:source :people}]
                             [:tiles {:source :people :view "person-brief" :size "small"} [:text "and one more"]]]}
        html    (bare (:html (ui/render {:db db :schema {}} doc {:library library})))
        kids    (get-in (ui/panes {:db db :schema {}} doc {:library library}) ["root" "children"])
        lists   (vec (re-seq #"<ul class=\"ui-list[^\"]*\">.*?</ul>" html))]
    (is (empty? (ui/check doc library)))
    (testing "a list with no view named is as it was: each item its link"
      (is (str/starts-with? (lists 0) "<ul class=\"ui-list\"><li><a class=\"wl g-ent\""))
      (is (nil? (get-in (nth kids 0) ["items" 0 "pane"]))))
    (testing "with a view named, each item is that view of it, its further columns still its note"
      (is (str/starts-with? (lists 1) "<ul class=\"ui-list ui-list-views\"><li><figure class=\"dl-block ui-view ui-stat\""))
      (is (= ["Ada" "Ada" "Grace" "Grace"]
             (map second (re-seq #"(?:ui-stat-value|ui-note)\">(Ada|Grace)</span>" (lists 1))))
          "each person's own name, from the view's query with the item bound")
      (is (= ["person-brief" "person-brief"] (map #(get % "view") (get (nth kids 1) "items"))))
      (is (= "stat" (get-in (nth kids 1) ["items" 0 "pane" "tag"])) "a port is given the view's pane beside the item")
      (is (some? (get-in (nth kids 1) ["items" 0 "item" "object"])) "and the item still, to point at"))
    (testing "of several views named, the first that is a view of the item"
      (is (= (lists 1) (lists 2))))
    (testing "an item none of them presents is its link; so is a plain value"
      (is (str/includes? (lists 3) "<li><a class=\"wl g-ent\""))
      (is (not (str/includes? (lists 4) "ui-stat")))
      (is (nil? (get-in (nth kids 4) ["items" 0 "view"]))))
    (testing "tiles of a source: a tile for each object, by the first view of its type or the one named"
      (is (= 2 (count (re-seq #"<div class=\"ui-tile\"><h3>a person</h3></div>" html))))
      (is (str/includes? html "<div class=\"ui-tiles ui-tiles-small\" data-source=\"people\"><div class=\"ui-tile\"><figure"))
      (is (str/includes? html "</figure></div><div class=\"ui-tile\"><p>and one more</p></div></div>") "its children come after")
      (is (= ["person-card" "person-card"] (map #(get % "view") (get (nth kids 5) "items"))))
      (is (= 1 (count (get (nth kids 6) "children")))))))

(deftest a-tables-columns-are-shown-by-views-of-their-type
  (adapt!)
  (let [library {:person-brief {:presents :person :title "Brief" :props {:object {:type :object}}
                                :sources {:name {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                                :layout [:stat {:source :name}]}
                 :year-brief   {:presents :year :props {:object {:type :object}} :layout [:text "a year"]}}
        doc     {:ui/title "People" :ui/state {:order nil}
                 :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
                 :ui/layout [:stack
                             [:table {:source :people}]
                             [:table {:source :people :views ["person-brief"] :sort :order}]
                             [:table {:source :people :views [["year-brief" "person-brief"] nil]}]
                             [:table {:source :people :views ["year-brief" "person-brief"] :sort :order}]]}
        snap    {:db db :schema {}}
        draw    (fn [state] (:html (ui/render snap doc {:library library :state state})))
        tables  (fn [state] (vec (re-seq #"<table class=\"g-table\">.*?</table>(?:<p class=\"g-more[^>]*>.*?</p>)?" (draw state))))
        names   (fn [table] (map second (re-seq #"ui-stat-value\">(Ada|Grace)</span>" table)))
        kids    (fn [state] (get-in (ui/panes snap doc {:library library :state state}) ["root" "children"]))]
    (is (empty? (ui/check doc library)))
    (testing "a table with no views is as it was: sorted by asking the graph API"
      (is (str/starts-with? ((tables {}) 0) "<table class=\"g-table\"><thead><tr><th data-col=\"0\" class=\"\""))
      (is (not (str/includes? ((tables {}) 0) "data-command")))
      (is (nil? (get-in (first (kids {})) ["rows" 0 0 "pane"]))))
    (testing "a column given a view shows each object by it; the others are as they were"
      (let [t (bare ((tables {}) 1))]
        (is (= 2 (count (re-seq #"<td><figure class=\"dl-block ui-view ui-stat\"" t))))
        (is (= 2 (count (re-seq #"<td>(Ada|Grace)</td>" t))) "the second column is plain still")
        (is (= ["Ada" "Grace"] (names t)) "sorted by its last column, as any table")))
    (testing "its headings are commands on the slot it was given, and never ask the graph API"
      (let [t ((tables {}) 1)]
        (is (not (str/includes? t "data-col")))
        (is (str/includes? t "<th data-command=\"[&quot;set-slot&quot;,&quot;order&quot;,&quot;=0 asc&quot;]\" class=\"\""))
        (is (str/includes? t "<th data-command=\"[&quot;set-slot&quot;,&quot;order&quot;,&quot;=1 desc&quot;]\" class=\"asc\"")
            "the column it is sorted by is turned the other way")))
    (testing "what the slot holds is how it is drawn: the server's first drawing and a redraw are one function"
      (let [t ((tables {:order "=1 desc"}) 1)]
        (is (= ["Grace" "Ada"] (names t)))
        (is (str/includes? t "<th data-command=\"[&quot;set-slot&quot;,&quot;order&quot;,&quot;=1 asc&quot;]\" class=\"desc\"")))
      (is (= ["Ada" "Grace"] (names ((tables {:order "=0 asc"}) 1)))))
    (testing "of several views named for a column, the first that is a view of the object"
      (is (= ["Ada" "Grace"] (names ((tables {}) 2)))))
    (testing "with no slot it is not sorted by a click"
      (is (str/starts-with? ((tables {}) 2) "<table class=\"g-table\"><thead><tr><th class=\"\""))
      (is (not (str/includes? ((tables {}) 2) "data-command"))))
    (testing "an object none of a column's views presents is its link; so is a plain value"
      (let [t ((tables {}) 3)]
        (is (not (str/includes? t "ui-stat")))
        (is (= 2 (count (re-seq #"<td><a class=\"wl g-ent\"" t))))))
    (testing "a long table shows so many rows, and a button — a command on the slot — shows more"
      (with-redefs [ui/view-rows 1]
        (let [t ((tables {}) 1)]
          (is (= ["Ada"] (names t)))
          (is (str/includes? t "<p class=\"g-more mono\">showing 1 of 2 rows <button class=\"ui-button\" data-command=\"[&quot;set-slot&quot;,&quot;order&quot;,&quot;=1 asc 2&quot;]\">more</button></p>"))
          (is (not (str/includes? t "data-total")) "nothing fetches rows from the graph API"))
        (let [t ((tables {:order "=1 desc 2"}) 1)]
          (is (= ["Grace" "Ada"] (names t)))
          (is (not (str/includes? t "g-more"))))
        (is (str/ends-with? ((tables {}) 2) "<p class=\"g-more mono\">showing 1 of 2 rows</p>"))))
    (testing "a port is told how a table stands where a slot holds it: its rows as drawn, in that order, and gadgets for the headings and for more"
      (let [title #(get-in % [0 "title"])
            t     (nth (kids {}) 1)]
        (is (= ["Ada" "Grace"] (map title (get t "rows"))))
        (is (= {"column" 1 "desc" false "shown" 2 "total" 2} (select-keys (get t "order") ["column" "desc" "shown" "total"])))
        (is (= [{"class" "push-button" "activate" ["set-slot" "order" "=0 asc"]}
                {"class" "push-button" "activate" ["set-slot" "order" "=1 desc"]}]
               (get-in t ["order" "heads"]))
            "the commands the HTML's headings carry")
        (is (nil? (get-in t ["order" "more"])))
        (let [t (nth (kids {:order "=1 desc"}) 1)]
          (is (= ["Grace" "Ada"] (map title (get t "rows"))))
          (is (= ["set-slot" "order" "=1 asc"] (get-in t ["order" "heads" 1 "activate"]))))
        (with-redefs [ui/view-rows 1]
          (let [t (nth (kids {}) 1)]
            (is (= ["Ada"] (map title (get t "rows"))) "no more rows than are drawn")
            (is (= {"class" "push-button" "label" "more" "activate" ["set-slot" "order" "=1 asc 2"]} (get-in t ["order" "more"])))
            (is (= [1 2] ((juxt #(get % "shown") #(get % "total")) (get t "order")))))
          (is (= 2 (count (get (nth (kids {:order "=1 desc 2"}) 1) "rows")))))
        (testing "with views and no slot the pane stands as the drawing does, and nothing can change it"
          (is (= {"column" 1 "desc" false "shown" 2 "total" 2} (get (nth (kids {}) 2) "order"))
              "how it stands, and no gadget: neither a heading's nor more")
          (is (= ["Ada" "Grace"] (map title (get (nth (kids {}) 2) "rows"))))
          (with-redefs [ui/view-rows 1]
            (let [t (nth (kids {}) 2)]
              (is (= ["Ada"] (map title (get t "rows"))) "the rows the drawing shows, not every row with a view's pane each")
              (is (= {"column" 1 "desc" false "shown" 1 "total" 2} (get t "order"))))))
        (is (nil? (get (nth (kids {}) 0) "order")) "a table with no views says no order: a port sorts what it has")))
    (testing "a port is given every row: a cell shown by a view is its presentation, with the view's pane"
      (let [rows (get (nth (kids {}) 1) "rows")]
        (is (= 2 (count rows)))
        (is (= ["person-brief" "person-brief"] (map #(get-in % [0 "view"]) rows)))
        (is (= "stat" (get-in rows [0 0 "pane" "tag"])))
        (is (some? (get-in rows [0 0 "object"])) "and the object still, to point at and sort by")
        (is (string? (get-in rows [0 1])) "a plain cell is as it was"))
      (is (nil? (get-in (nth (kids {}) 3) ["rows" 0 0 "view"]))))))

(deftest plain-values-are-shown-by-views-of-their-type
  (adapt!)
  (let [library {:name-card {:presents :name :title "Named" :props {:object {:type :object}}
                             :sources {:who {:query '[:find ?p :in $ ?n :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                             :layout [:list {:source :who}]}}
        doc     {:ui/title "Names" :ui/state {:order nil}
                 :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}
                              :names  {:query '[:find ?n :where [_ :person/name ?n]]}}
                 :ui/layout [:stack
                             [:table {:source :people :presents [nil :name] :views [nil "name-card"] :sort :order}]
                             [:table {:source :people :views [nil "name-card"] :sort :order}]
                             [:table {:source :people :presents [nil :word] :views [nil "name-card"] :sort :order}]
                             [:list {:source :names :presents :name :view "name-card"}]
                             [:list {:source :names :view "name-card"}]
                             [:list {:source :names :presents :word :view "name-card"}]]}
        snap    {:db db :schema {}}
        html    (:html (ui/render snap doc {:library library}))
        tables  (vec (re-seq #"(?s)<table class=\"g-table\">.*?</table>" html))
        lists   (vec (rest (str/split html #"data-source=\"names\"")))
        kids    (get-in (ui/panes snap doc {:library library}) ["root" "children"])
        whose   (fn [text] (map second (re-seq #"data-source=\"name-card.who.1\"[^>]*data-in=\"\[&quot;(Ada|Grace)&quot;\]\"" text)))]
    (is (empty? (ui/check doc library)))
    (testing "a table's column of plain values that says its type: each value by a view that presents the type"
      (is (= ["Ada" "Grace"] (whose (tables 0))) "the view's query is given the value")
      (is (= 2 (count (re-seq #"<td><a class=\"wl g-ent\"" (tables 0)))) "the column of objects, given no view, is as it was")
      (let [rows (get (nth kids 0) "rows")]
        (is (= ["name-card" "name-card"] (map #(get-in % [1 "view"]) rows)))
        (is (= "list" (get-in rows [0 1 "pane" "tag"])) "a port is given the view's pane beside the value")
        (is (= {"object" "Ada" "type" "name" "value" true "text" "Ada"}
               (select-keys (get-in rows [0 1]) ["object" "type" "value" "text"]))
            "and the value still, a presentation of its type")
        (is (= ["Ada"] (map #(get-in % ["item" "title"]) (get-in rows [0 1 "pane" "items"]))))))
    (testing "a value with no type is no presentation, and one of a type the view does not present is as :presents draws it"
      (is (= 2 (count (re-seq #"<td>(Ada|Grace)</td>" (tables 1)))))
      (is (nil? (get-in (nth kids 1) ["rows" 0 1 "view"])))
      (is (= 2 (count (re-seq #"<td><span class=\"g-val\" data-pt=\"word\"" (tables 2)))))
      (is (nil? (get-in (nth kids 2) ["rows" 0 1 "view"]))))
    (testing "a list's values the same way, by the type the list says they present"
      (is (= ["Ada" "Grace"] (whose (lists 0))))
      (is (= ["name-card" "name-card"] (map #(get % "view") (get (nth kids 3) "items"))))
      (is (= "list" (get-in (nth kids 3) ["items" 0 "pane" "tag"])))
      (is (= "Ada" (get-in (nth kids 3) ["items" 0 "item" "object"])))
      (is (empty? (whose (lists 1))) "with no type, the value as it was")
      (is (nil? (get-in (nth kids 4) ["items" 0 "view"])))
      (is (str/includes? (lists 2) "<li><span class=\"g-val\" data-pt=\"word\" data-pobj=\"Ada\""))
      (is (nil? (get-in (nth kids 5) ["items" 0 "view"]))))))

(deftest tiles-and-a-tree-show-plain-values-by-views-of-their-type
  (adapt!)
  (let [library {:name-card {:presents :name :title "Named" :props {:object {:type :object}}
                             :sources {:who {:query '[:find ?p :in $ ?n :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                             :layout [:list {:source :who}]}}
        doc     {:ui/title "Names"
                 :ui/sources {:names  {:query '[:find ?n :where [_ :person/name ?n]]}
                              ;; a name under the person who has it
                              :named  {:query '[:find ?n ?p :where [?p :person/name ?n]]}}
                 :ui/layout [:stack
                             [:tiles {:source :names :presents :name}]
                             [:tiles {:source :names :presents :name :view "name-card"}]
                             [:tiles {:source :names}]
                             [:tiles {:source :names :presents :word}]
                             [:tree {:source :named :presents [:name nil] :view "name-card"}]
                             [:tree {:source :named :presents [:name nil]}]
                             [:tree {:source :named}]
                             [:tree {:source :named :view "name-card"}]]}
        snap    {:db db :schema {}}
        html    (:html (ui/render snap doc {:library library}))
        tiles   (vec (rest (str/split html #"<div class=\"ui-tiles ")))
        trees   (vec (rest (str/split html #"data-view=\"tree\"")))
        kids    (get-in (ui/panes snap doc {:library library}) ["root" "children"])
        whose   (fn [text] (map second (re-seq #"data-source=\"name-card.who.\d+\"[^>]*data-in=\"\[&quot;(Ada|Grace)&quot;\]\"" text)))]
    (is (empty? (ui/check doc library)))
    (testing "tiles of plain values that say their type: each by a view that presents the type"
      (is (= ["Ada" "Grace"] (whose (tiles 0))) "with no view named, the first the type has")
      (is (= ["Ada" "Grace"] (whose (tiles 1))))
      (is (= ["name-card" "name-card"] (map #(get % "view") (get (nth kids 0) "items"))))
      (is (= "list" (get-in (nth kids 1) ["items" 0 "pane" "tag"])) "a port is given the view's pane beside the value")
      (is (= {"object" "Ada" "type" "name" "value" true "text" "Ada"}
             (select-keys (get-in (nth kids 1) ["items" 0 "item"]) ["object" "type" "value" "text"]))
          "and the value still, a presentation of its type"))
    (testing "with no type the value is as it was, and of a type no view presents it is that type's presentation"
      (is (str/includes? (tiles 2) "<div class=\"ui-tile\">Ada</div><div class=\"ui-tile\">Grace</div>"))
      (is (= ["Ada" "Grace"] (map #(get % "item") (get (nth kids 2) "items"))))
      (is (str/includes? (tiles 3) "<div class=\"ui-tile\"><span class=\"g-val\" data-pt=\"word\" data-pobj=\"Ada\""))
      (is (nil? (get-in (nth kids 3) ["items" 0 "view"]))))
    (testing "a tree's column of plain values that says its type: each value a node, by a view that presents the type"
      (is (= ["Ada" "Grace"] (whose (trees 0))))
      (is (str/includes? (trees 0) "<ul class=\"g-tree ui-tree-views\"><li><a class=\"wl g-ent\"") "the parents, objects with no such view, are their links")
      (let [nodes (get (nth kids 4) "nodes")]
        (is (= ["Ada" "Grace"] (map #(get-in % ["item" "title"]) nodes)))
        (is (= [["name-card"] ["name-card"]] (map (fn [n] (map #(get % "view") (get n "children"))) nodes)))
        (is (= {"object" "Ada" "type" "name" "value" true "text" "Ada"}
               (select-keys (get-in nodes [0 "children" 0 "item"]) ["object" "type" "value" "text"])))
        (is (= "list" (get-in nodes [0 "children" 0 "pane" "tag"])))
        (is (nil? (get-in nodes [0 "view"])))))
    (testing "with the type and no view named, a value is a node all the same: its presentation"
      (is (str/includes? (trees 1) "<ul class=\"g-tree\"><li><a class=\"wl g-ent\""))
      (is (= 2 (count (re-seq #"<ul><li><span class=\"g-val\" data-pt=\"name\"" (trees 1)))))
      (is (= ["Ada"] (map #(get-in % ["item" "text"]) (get-in (nth kids 5) ["nodes" 0 "children"]))))
      (is (nil? (get-in (nth kids 5) ["nodes" 0 "children" 0 "view"]))))
    (testing "a tree that says no type is as it was: a plain value is no node"
      (is (not (str/includes? (trees 2) "g-val")))
      (is (= [] (get (nth kids 6) "nodes")))
      (is (= [] (get (nth kids 7) "nodes")))
      (is (empty? (whose (trees 3)))))
    (testing "one value met in two rows is one node, and a value met again on its way down is marked"
      (let [val (fn [v] {"object" v "type" "name" "value" true "text" v})
            ent {"eid" 1 "object" "ada" "title" "Ada"}]
        (is (= [{"item" ent "children" [{"item" (val "x") "children" [{"item" (val "y")}]}]}]
               (ui/tree-nodes [[(val "x") ent] [(val "y") (val "x")]])))
        (is (= [{"item" ent "children" [{"item" (val "x") "children" [{"item" (val "y") "children" [{"item" (val "x") "cycle" true}]}]}]}]
               (ui/tree-nodes [[(val "x") ent] [(val "y") (val "x")] [(val "x") (val "y")]])))
        (is (= [ent (val "Ada")] (map #(get % "item") (ui/tree-nodes [[(val "z") ent] [(val "z") (val "Ada")]])))
            "of a value and an object called the same, the object first — whatever their keys")))
    (testing "a tree's :presents is a type for each column"
      (is (seq (ui/check (assoc doc :ui/layout [:tree {:source :named :presents :name}]) library))))))

(deftest an-attributes-json-is-written-as-the-browser-writes-it
  ;; JSON.stringify escapes neither: a view given such a value as its input was
  ;; drawn with other bytes by the server than by the browser
  (is (= "[&quot;gruyère&quot;,&quot;/ui/browse&quot;]" (ui/attr-json ["gruyère" "/ui/browse"])))
  (is (= "[&quot;a\\&quot;b&quot;,1,null]" (ui/attr-json ["a\"b" 1 nil]))))

(deftest a-table-with-views-and-no-sort-slot-is-warned-of
  (let [table  [:table {:source :people :views [nil "name-card"]}]
        doc    {:ui/title "t" :ui/state {:order nil}
                :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
                :ui/layout [:stack [:panel {:title "People"} table]]}]
    (is (= [{:path [:ui/layout :stack 0 :panel 0 :table :views] :warning true
             :message "a table with :views and no :sort slot cannot be sorted and shows only its first 100 rows: give it :sort, a slot of :ui/state"}]
           (ui/warnings (:ui/layout doc) [:ui/layout])))
    (is (empty? (ui/check doc {})) "it is no problem: the document is drawn")
    (is (empty? (ui/warnings [:stack (assoc-in table [1 :sort] :order)] [])) "given the slot, nothing to say")
    (is (empty? (ui/warnings [:stack [:table {:source :people}] [:table {:source :people :views [nil nil]}]] []))
        "nor of a table that names no view")
    (is (empty? (ui/warnings nil [])))))

(deftest a-view-has-commands-and-translators-of-its-own
  (adapt!)
  (let [friends {:presents :person :title "Friends" :props {:object {:type :object :required true}}
                 :sources {:known {:query '[:find ?k :in $ ?p :where [?p :person/knows ?k]] :inputs [[:prop :object]]}}
                 :commands {:greet {:doc "Greet them" :args [[:who :person]] :do [[:describe :who]]}}
                 :translators [{:from :person :gesture :select :command [:greet :object]}
                               {:from :person :gesture :menu :command [:inspect :object]
                                :when '[:find ?k . :in $ ?p :where [?k :person/knows ?p]]}]
                 :layout [:stack
                          [:list {:source :known}]
                          [:button {:command [:greet [:prop :object]] :label "Greet"}]]}
        ;; a view that is all of another's drawing, with a table of its own too
        wrapped {:presents :person :title "Wrapped" :order 70 :props {:object {:type :object :required true}}
                 :translators [{:from :person :gesture :describe :command [:open :object]}]
                 :layout [:person-friends {:object [:prop :object]}]}
        plain   {:presents :person :title "Card" :order 80 :props {:object {:type :object}}
                 :layout [:heading {:level 3} "a person"]}
        library {:person-friends friends :person-wrapped wrapped :person-card plain}
        doc     {:ui/title "People"
                 :ui/state {:who "ada"}
                 :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
                 :ui/commands {:pick {:doc "Show them" :args [[:who :person]] :do [[:set :who :who]]}
                               :greet {:doc "The document's own greeting" :args [[:who :person]] :do [[:set :who :who]]}}
                 :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
                 :ui/layout [:stack
                             [:table {:source :people}]
                             [:person-friends {:object "ada"}]
                             [:person-wrapped {:object "ada"}]
                             [:object-view {:object [:state :who] :view "person-friends"}]]}
        snap    {:db db :schema {}}
        table   (ui/table doc db library)
        env     {:table table :context "command" :tested {}}
        grace   {:type "person" :object "grace"}
        inside  (assoc grace :views ["person-friends"])
        winner  (fn [p g] (get (:t (first (interact/applicable env p g))) "command"))]
    (testing "a composite's :commands and :translators are checked as a document's are"
      (is (empty? (ui/check doc library)))
      (is (empty? (ui/check-composite [] :person-friends friends)))
      (is (= [[:translators 0 :command]]
             (map :path (ui/check-composite [] :v (assoc friends :translators [{:from :person :command [:pick :object]}]))))
          "a view's translator names one of its own commands or one every UI has, never a document's")
      (is (= [[:commands :greet :do 0]]
             (map :path (ui/check-composite [] :v (assoc-in friends [:commands :greet :do] [[:nope]])))))
      (is (= [[:commands :greet :key] [:commands :greet :menu]]
             (map :path (ui/check-composite [] :v (update-in friends [:commands :greet] assoc :key "g" :menu "Object"))))
          "a view's own command has no key and no place in the frame")
      (is (= [[:translators]] (map :path (ui/check-composite [] :v (assoc friends :translators {})))))
      (is (= [[:commands]] (map :path (ui/check-composite [] :v (assoc wrapped :commands [])))))
      (is (= 1 (count (ui/load-library {"person-friends" (pr-str friends) "bad" (pr-str (assoc friends :commands []))})))
          "a view whose table does not check is left out of the library"))
    (testing "the table a document's UI runs on gains them: the command under the view's name, the translators marked"
      (is (= "Greet them" (get-in table ["commands" "person-friends.greet" "doc"])))
      (is (= "The document's own greeting" (get-in table ["commands" "greet" "doc"])) "a document's by the same name is another command")
      (is (= [{"view" "person-friends" "command" ["person-friends.greet" "object"] "doc" "Greet them"}
              {"view" "person-friends" "command" ["inspect" "object"] "tested" true
               "doc" "Inspect: its views, and where they lead"}
              {"view" "person-wrapped" "command" ["open" "object"] "doc" "Open the page"}]
             (for [t (get table "translators") :when (get t "view")]
               (select-keys t ["view" "command" "tested" "doc"]))))
      (is (= (get (ui/table doc db) "translators")
             (vec (remove #(get % "view") (get table "translators"))))
          "after the document's and the global table's: their ids are what they were")
      (is (= (ui/table doc db) (ui/table doc db {:person-card plain})) "a view with no table of its own adds nothing"))
    (testing "a view's translator applies only inside the view, and there outranks the document's"
      (is (= ["pick" "object"] (winner grace "select")) "outside: the document's")
      (is (= ["person-friends.greet" "object"] (winner inside "select")) "inside: the view's")
      (is (= ["describe" "object"] (winner inside "describe")) "what the view does not say is as it was")
      (is (= ["open" "object"] (winner (assoc grace :views ["person-friends" "person-wrapped"]) "describe"))
          "a view around it says it")
      (is (= ["person-friends.greet" "object"] (winner (assoc grace :views ["person-friends" "person-wrapped"]) "select")))
      (is (= ["pick" "object"] (winner (assoc grace :views ["person-card"]) "select")) "another view's does not apply")
      (let [both (assoc-in table ["translators"]
                           (conj (get table "translators")
                                 {"id" 99 "view" "person-wrapped" "from" "person" "to" "command" "gesture" "select"
                                  "priority" 0 "command" ["open" "object"]}))
            win  (fn [views] (get (:t (first (interact/applicable (assoc env :table both) (assoc grace :views views) "select")))
                                  "command"))]
        (is (= ["person-friends.greet" "object"] (win ["person-friends" "person-wrapped"])) "of two views, the inner one's")
        (is (= ["open" "object"] (win ["person-wrapped" "person-friends"]))))
      (is (= ["pick" "object"]
             (get (:t (first (interact/applicable
                              (assoc env :table (assoc-in table ["translators" 0 "priority"] 5)) inside "select")))
                  "command"))
          "priority still comes first")
      (is (some #(= "Greet them" (:label %)) (interact/menu-items env inside)))
      (is (not-any? #(= "Greet them" (:label %)) (interact/menu-items env grace)))
      (is (= {:type "person" :object "grace" :views ["person-friends"] :json {"type" "person" "object" "grace" "views" ["person-friends"]}}
             (interact/presentation {"type" "person" "object" "grace" "views" ["person-friends"]}))
          "a pane's presentation says its views"))
    (testing "its tested translators are answered with the document's, by the same ids"
      (let [id (some #(when (and (get % "tested") (get % "view")) (get % "id")) (get table "translators"))]
        (is (= {(str id) {"grace" true}} (ui/applicable snap doc ["ada" "grace"] library)))
        (is (= {} (ui/applicable snap doc ["ada" "grace"])))
        (is (= [["inspect" "object"]]
               (for [{:keys [t]} (interact/applicable (assoc env :tested {(str id) {"grace" true}}) inside "menu")
                     :when (get t "view")]
                 (get t "command"))))))
    (testing "what the view draws says it is inside the view; a command its layout names is its own"
      (let [html (bare (:html (ui/render snap doc {:library library})))]
        (is (= 2 (count (re-seq #"<div data-scope=\"person-friends\" class=\"ui-stack\">" html)))
            "placed in the layout, and found by an :object-view")
        (is (= 1 (count (re-seq #"<div data-scope=\"person-friends person-wrapped\" class=\"ui-stack\">" html)))
            "a view that is all of another's drawing: both, the inner first")
        (is (= 3 (count (re-seq #"data-command=\"\[&quot;person-friends.greet&quot;,&quot;ada&quot;\]\"" html))))
        (is (str/includes? html ">Greet</button>"))
        (is (not (str/includes? (:html (ui/render snap (assoc doc :ui/layout [:person-card {:object "ada"}]) {:library library}))
                                "data-scope"))
            "a view with no table of its own is drawn as it was")
        (is (= html (str "<div class=\"ui-root\">" (bare (ui/record->html (:records (ui/render-records snap doc {:library library})))) "</div>"))
            "and the output records draw the same")))
    (testing "a pane has no elements to read: its presentations say the views they are in"
      (let [tree (ui/panes snap doc {:library library})
            kids (get-in tree ["root" "children"])
            item (fn [pane] (get-in pane ["children" 0 "items" 0]))]
        (is (= table (get tree "table")) "the pane tree's table is the same one")
        (is (nil? (get-in (nth kids 0) ["rows" 0 0 "views"])) "the document's own table: none")
        (is (= ["person-friends"] (get (or (get (item (nth kids 1)) "item") (item (nth kids 1))) "views")))
        (is (= ["person-friends" "person-wrapped"] (get (or (get (item (nth kids 2)) "item") (item (nth kids 2))) "views")))
        (is (= ["person-friends"] (get (or (get (item (get (nth kids 3) "pane")) "item") (item (get (nth kids 3) "pane"))) "views"))
            "in a view an :object-view found")
        (is (= ["person-friends.greet" "ada"]
               (get-in (nth kids 1) ["children" 1 "gadget" "activate"])))))
    (testing "designed as a document, a view's table is the document's; saved, the view's again"
      (let [as-doc (ui/view->doc :person-friends friends)]
        (is (= (:commands friends) (:ui/commands as-doc)))
        (is (= (:translators friends) (:ui/translators as-doc)))
        (is (empty? (ui/check as-doc library)))
        (is (= (select-keys friends [:commands :translators]) (select-keys (ui/doc->view as-doc) [:commands :translators])))
        (is (= [[:ui/commands :greet :keys]]
               (map :path (ui/check (assoc-in as-doc [:ui/commands :greet :keys] "cmd+g") library))))
        (is (empty? (ui/check (assoc-in as-doc [:ui/commands :greet :do] [[:set :elsewhere :who]]) library))
            "a slot it sets is the document's it is drawn in")
        (is (= [[:ui/types]] (map :path (ui/check (assoc as-doc :ui/types {:x {:isa :entity}}) library))))))))

(deftest a-view-is-handed-a-source-of-what-places-it
  (adapt!)
  (let [typed (d/db-with db [{:person/id "ada" :entity/isa "person"} {:person/id "grace" :entity/isa "person"}])
        snap  {:db typed :schema {}}
        ada   {:query '[:find ?e :where [?e :person/id "ada"]]}
        grace {:query '[:find ?e :where [?e :person/id "grace"]]}
        lib   {:names {:doc "the objects of a source it is handed, listed"
                       :props {:rows {:type :source :required true :doc "the objects"}}
                       :example {:rows ada}
                       :layout [:list {:source [:prop :rows]}]}
               :both  {:doc "its own people, and those it is handed"
                       :props {:rows {:type :source :doc "more people"}}
                       :sources {:mine grace}
                       :layout [:stack [:names {:rows :mine}] [:names {:rows [:prop :rows]}]]}}
        doc   {:ui/sources {:mine ada}
               :ui/layout [:stack [:both {:rows :mine}] [:names {:rows :mine}]]}
        {expanded :doc problems :problems} (ui/expand doc lib)
        names (fn [html] (map second (re-seq #">(Ada|Grace)<" html)))]
    (testing "a view's own source handed to a view inside it is the instance's copy, not the document's of the same name"
      (is (empty? problems))
      (is (empty? (ui/check doc lib)))
      (is (= [:stack
              [:stack [:list {:source :both.mine.1}] [:list {:source :mine}]]
              [:list {:source :mine}]]
             (:ui/layout expanded)))
      (is (= grace (get-in expanded [:ui/sources :both.mine.1])))
      (is (= ["Grace" "Ada" "Ada"] (names (:html (ui/render snap doc {:library lib}))))))
    (testing "handed a source there is none of, it is the document that is wrong"
      (is (= ["no source :nobody in :ui/sources"]
             (map :message (ui/check (assoc doc :ui/layout [:names {:rows :nobody}]) lib)))))
    (testing "designed as a document, the source it is handed is a source: its example"
      (let [as-doc (ui/view->doc :names (:names lib))]
        (is (= {:rows ada} (:ui/sources as-doc)))
        (is (= {} (:ui/state as-doc)))
        (is (= [:list {:source :rows}] (:ui/layout as-doc)))
        (is (empty? (ui/check as-doc lib)))
        (is (= ["Ada"] (names (:html (ui/render snap as-doc {:library lib})))))
        (is (= (:names lib) (dissoc (ui/doc->view as-doc) :title)) "saved, the prop again and its example")
        (is (= [[:ui/view :props :rows] [:ui/layout :list :source]]
               (map :path (ui/check (update as-doc :ui/sources dissoc :rows) lib)))
            "with no example it says what it lacks")))
    (testing "a view that hands it on keeps the prop, and its own sources"
      (let [both   (assoc (:both lib) :example {:rows ada})
            as-doc (ui/view->doc :both both)]
        (is (= [:stack [:names {:rows :mine}] [:names {:rows :rows}]] (:ui/layout as-doc)))
        (is (empty? (ui/check as-doc lib)))
        (is (= both (dissoc (ui/doc->view as-doc) :title)))))
    (testing "a view that :edits a kind of value, placed by name in another view, is handed one of that view's"
      (let [lib {:pick  {:doc "one of those it is handed" :edits "choice" :value :chosen
                         :props {:among {:type :source :required true}}
                         :sources {:chosen {:from :box :relation :value}}
                         :layout [:menu {:as :box :source [:prop :among]}]}
                 :sheet {:doc "a choice among its own people"
                         :sources {:people grace :got {:from :cover :relation :value}}
                         :layout [:stack [:pick {:as :cover :among :people}] [:list {:source :got}]]}}
            doc {:ui/layout [:sheet]}]
        (is (empty? (ui/check doc lib)))
        (is (= [:stack [:menu {:as :cover :source :sheet.people.1}] [:list {:source :sheet.got.1}]]
               (:ui/layout (:doc (ui/expand doc lib)))))))
    (testing "a source it is handed is not called what one of its own is"
      (is (= [[:both :props :mine]]
             (map :path (ui/check-composite [:both] :both (assoc-in (:both lib) [:props :mine] {:type :source}))))))))

(deftest plain-values-are-inspected-and-problems-are-data
  (adapt!)
  (let [library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:heading {:level 3} "a person"]}
                 :name-uses   {:presents :name :title "Who has it" :props {:object {:type :object}}
                               :sources {:who {:query '[:find ?p :in $ ?n :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                               :layout [:list {:source :who}]}
                 :long-name   {:presents :name :title "Long" :order 60 :props {:object {:type :object}}
                               :when '[:find ?n . :in $ ?n :where [(count ?n) ?c] [(> ?c 3)]]
                               :layout [:text "a long name"]}
                 :any-value   {:presents :value :title "Value" :order 90 :props {:object {:type :object}}
                               :layout [:text "some value"]}}
        doc     {:ui/title "Values" :ui/types {:name {:isa :value}}
                 :ui/state {:picked nil :loose nil :who nil}
                 :ui/slots {:picked {:type :name}}
                 :ui/layout [:stack
                             [:inspector {:slot :picked}]
                             [:inspector {:slot :loose}]
                             [:object-view {:value [:state :picked] :presents :name}]
                             [:object-view {:value "Ada" :presents :name :view "long-name" :empty "not long"}]
                             [:object-view {:object [:state :who] :view "nope"}]
                             [:inspector {:slot :who}]]}
        snap    {:db db :schema {}}
        draw    (fn [state] (:html (ui/render snap doc {:library library :state state})))
        kids    (fn [state] (get-in (ui/panes snap doc {:library library :state state}) ["root" "children"]))]
    (is (empty? (ui/check doc library)))
    (testing "a slot that holds a plain value is inspected through the views of the type the slot declares"
      (let [html (draw {:picked "=Grace"})
            [typed] (kids {:picked "=Grace"})]
        (is (str/includes? html "<div class=\"ui-inspector\" data-type=\"name\" data-ref=\"=Grace\">"))
        (is (str/includes? html "data-pt=\"name\" data-pobj=\"Grace\" data-pvalue=\"1\">Grace</span>"))
        (is (str/includes? html "href=\"/people/grace\"") "its view's query was given the value")
        (is (= ["name-uses" "long-name" "any-value"] (map #(get % "tag") (get-in typed ["inspecting" "views"])))
            "the type's views, then the value root's")
        (is (= {"object" "Grace" "type" "name" "value" true "text" "Grace"} (get-in typed ["inspecting" "object"])))
        (is (= ["name-uses" "any-value"] (map #(get % "tag") (get-in (first (kids {:picked "=Ada"})) ["inspecting" "views"])))
            "a view that says :when it applies is asked of the value")))
    (testing "a value in a slot that declares no type is a value, and has the value root's views"
      (is (= ["any-value"] (map #(get % "tag") (get-in (second (kids {:loose "=7"})) ["inspecting" "views"])))))
    (testing "an :object-view of a value, by the first view of its type or the one named"
      (is (str/includes? (draw {:picked "=Grace"}) "<p class=\"g-empty\">not long</p>"))
      (is (= "name-uses" (get (nth (kids {:picked "=Grace"}) 2) "view")))
      (is (nil? (get (nth (kids {}) 2) "object")) "nothing while the slot is empty"))
    (testing "what is wrong is data, not only a drawing"
      (is (= {"kind" "no-view" "ref" "=Ada" "view" "long-name" "message" "long-name is not a view of =Ada"}
             (get (nth (kids {}) 3) "problem")))
      (is (= "no-view" (get-in (nth (kids {:who "ada"}) 4) ["problem" "kind"])))
      (is (= {"kind" "missing" "ref" "nobody" "message" "nothing called nobody"}
             (get (nth (kids {:who "nobody"}) 4) "problem")
             (get-in (nth (kids {:who "nobody"}) 5) ["inspecting" "problem"])))
      (is (nil? (get-in (nth (kids {:who "ada"}) 5) ["inspecting" "problem"])))
      (is (str/includes? (draw {:who "nobody"}) "<span class=\"g-empty\">nothing called nobody</span>") "drawn as it was"))))

(deftest an-inspectors-hidden-views-are-not-worked-out
  (adapt!)
  (let [drawn   (atom [])
        _       (ui/register! :test-mark {:kind :text :doc "says it was drawn" :props {:name {:type :string}}
                                          :render (fn [_ {:keys [name]} _] (swap! drawn conj name) (str "<p>" name "</p>"))
                                          :pane (fn [_ {:keys [name]} _] (swap! drawn conj name) {})})
        library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:test-mark {:name "card"}]}
                 :person-line {:presents :person :title "Line" :order 60 :props {:object {:type :object}}
                               :layout [:test-mark {:name "line"}]}}
        doc     (fn [props] {:ui/title "I" :ui/state {:who "ada" :tab nil}
                             :ui/layout [:inspector (merge {:slot :who} props)]})
        snap    {:db db :schema {}}
        draw    (fn [props state] (reset! drawn []) (:html (ui/render snap (doc props) {:library library :state state})))
        pane    (fn [props state] (reset! drawn []) (get-in (ui/panes snap (doc props) {:library library :state state}) ["root" "inspecting"]))]
    (try
      (is (empty? (ui/check (doc {:tab :tab}) library)))
      (testing "with no slot for the tab, only the first view is worked out: another's panel comes empty and marked, and its tab is the command it was (ticket:c9519085)"
        (let [html (draw {} {})]
          (is (= ["card"] @drawn))
          (is (str/includes? html "<div class=\"ui-inspector\" data-type=\"person\" data-ref=\"ada\">") "it says which object: whoever draws another view asks for that one's")
          (is (str/includes? html "data-tab=\"person-card\"><a class=\"ui-design-link"))
          (is (str/includes? html "<div class=\"ui-tab-panel\" role=\"tabpanel\" data-tab=\"person-line\" hidden data-pending=\"1\"></div>"))
          (is (str/includes? html "data-command=\"[&quot;show-tab&quot;,&quot;person-card&quot;]\""))
          (is (str/includes? html "data-command=\"[&quot;show-tab&quot;,&quot;person-line&quot;]\""))))
      (testing "another view is drawn apart, when it is chosen: what its panel holds"
        (reset! drawn [])
        (let [{:keys [html]} (ui/view-drawing snap (doc {}) {:library library :state {}} "ada" "person-line" nil)]
          (is (= ["line"] @drawn) "and nothing else is worked out for it")
          (is (= (str "<a class=\"ui-design-link mono\" title=\"Open this view in the designer, on this object\""
                      " href=\"/ui/view:person-line?design=1&amp;object=ada\">✎ design this view</a><p>line</p>")
                 (bare html))))
        (is (= {"tag" "person-line" "title" "Line"
                "design" {"class" "push-button" "label" "design this view" "activate" ["design-view" "=person-line" "=ada"]}}
               (dissoc (:pane (ui/view-drawing snap (doc {}) {:library library :state {} :form :pane} "ada" "person-line" nil)) "pane"))
            "for a port, the view as the inspector's pane lists it")
        (is (nil? (ui/view-drawing snap (doc {}) {:library library :state {}} "ada" "no-such" nil)))
        (is (nil? (ui/view-drawing snap (doc {}) {:library library :state {}} "nobody" "person-line" nil))))
      (testing "with one, only the view shown is drawn; a tab is a command that puts its view in the slot"
        (let [html (draw {:tab :tab} {})]
          (is (= ["card"] @drawn))
          (is (str/includes? html "<button role=\"tab\" class=\"active\" aria-selected=\"true\" data-command=\"[&quot;set-slot&quot;,&quot;tab&quot;,&quot;=person-card&quot;]\""))
          (is (str/includes? html "data-command=\"[&quot;set-slot&quot;,&quot;tab&quot;,&quot;=person-line&quot;]\" title=\"\">Line</button>"))
          (is (= 1 (count (re-seq #"class=\"ui-tab-panel\"" html))))
          (is (not (str/includes? html "hidden"))))
        (draw {:tab :tab} {:tab "=person-line"})
        (is (= ["line"] @drawn))
        (draw {:tab :tab} {:tab "=no-such"})
        (is (= ["card"] @drawn) "a view it has not: the first"))
      (testing "a port is given the pane of the one shown, and a gadget for each tab"
        (let [p (pane {:tab :tab} {:tab "=person-line"})]
          (is (= ["line"] @drawn))
          (is (= 1 (get p "shown")))
          (is (= [false true] (map #(contains? % "pane") (get p "views"))))
          (is (= ["set-slot" "tab" "=person-card"] (get-in p ["tabs" 0 "activate"]))))
        (let [p (pane {} {})]
          (is (= ["card"] @drawn) "with no slot for the tab, only the first is worked out (ticket:aec13c06)")
          (is (= [true false] (map #(contains? % "pane") (get p "views"))))
          (is (= [nil {"object" "ada" "view" "person-line"}] (map #(get % "pending") (get p "views")))
              "another says what to ask for when its tab is chosen")
          (is (nil? (get p "tabs"))))
        (is (= [true true]
               (map #(contains? % "pane") (get-in (ui/panes snap (doc {}) {:library library :state {} :every-view? true})
                                                  ["root" "inspecting" "views"])))
            "a tree nothing can be asked of again has every view's"))
      (testing "a plain value's view says the type it is inspected as, and one left pending in a view with a table of its own says that view"
        (let [library (assoc library
                             :year-a {:presents :year :title "A" :props {:object {:type :object}} :layout [:text "a"]}
                             :year-b {:presents :year :title "B" :props {:object {:type :object}} :layout [:test-mark {:name "b"}]}
                             :holder {:title "Holder" :props {} :commands {:own {:doc "its own" :args [] :do [[:clear :who]]}}
                                      :layout [:inspector {:slot :who}]})
              doc     {:ui/title "I" :ui/types {:year {:isa :value}} :ui/slots {:y {:type :year}} :ui/state {:y "=1815" :who "ada"}
                       :ui/layout [:stack [:inspector {:slot :y}] [:holder]]}
              [year held] (get-in (ui/panes snap doc {:library library :state {}}) ["root" "children"])
              year-b  (get-in year ["inspecting" "views" 1])
              line    (second (get-in held ["inspecting" "views"]))]
          (is (= {"object" "=1815" "view" "year-b" "type" "year"} (get year-b "pending")))
          (is (= "test-mark" (get-in (ui/view-drawing snap doc {:library library :state {} :form :pane} "=1815" "year-b" :year) [:pane "pane" "tag"])))
          (is (= ["holder"] (get line "views")))
          (is (= [["holder"] nil]
                 (map #(get-in (ui/scoped-view {"pane" {"children" [{"object" "ada" "type" "person"}]}} %) ["pane" "children" 0 "views"])
                      [line {"pending" {}}]))
              "made since, its presentations are inside that view")))
      (testing "a view can be molded where it is: its gadget's command opens the designer on it, with the object in hand (ticket:2240f78f)"
        (let [p (pane {} {})]
          (is (= [{"class" "push-button" "label" "design this view" "activate" ["design-view" "=person-card" "=ada"]}
                  {"class" "push-button" "label" "design this view" "activate" ["design-view" "=person-line" "=ada"]}]
                 (map #(get % "design") (get p "views"))))
          (is (= {"unlisted" true "doc" "Design this view" "args" [["view" "any"] ["object" "any"]]
                  "do" [["design" "view" "object"]] "ops" ["design"]}
                 (get-in (ui/table {}) ["commands" "design-view"]))
              "only for a session that may design")))
      (testing "and a new view made of its kind of thing: the pane's gadget and the drawing's link name the same view, object and type (ticket:27b7c3fc)"
        (is (= {"class" "push-button" "label" "design a new view" "activate" ["new-view" "=person-view" "=ada" "=person"]}
               (get (pane {} {}) "new-view")
               (get (pane {:tab :tab} {}) "new-view")))
        (is (str/includes? (draw {} {}) "href=\"/ui/view:person-view?design=1&amp;object=ada&amp;presents=person&amp;first=prompt\">+ view</a>"))
        (is (= {"unlisted" true "doc" "Design a new view of this kind of thing"
                "args" [["view" "any"] ["object" "any"] ["type" "any"]]
                "do" [["design" "view" "object" "type"]] "ops" ["design"]}
               (get-in (ui/table {}) ["commands" "new-view"])))
        (is (nil? (get (pane {} {:who "nobody"}) "new-view")) "nothing to make a view of")
        (is (= "=person-view-2"
               (get-in (ui/panes snap (doc {}) {:library (assoc library :person-view {:layout [:text "x"]}) :state {}})
                       ["root" "inspecting" "new-view" "activate" 1]))
            "a name no component has"))
      (finally (swap! ui/registry dissoc :test-mark)))))

(deftest a-view-is-drawn-again-from-what-its-drawing-read
  ;; ticket:c9519085 — a view an inspector did not work out is drawn where it is
  ;; shown, from data: what the server's drawing of it read, and nothing else
  (adapt!)
  (let [asked   (atom [])
        _       (ui/register! :test-said {:kind :text :doc "what a capability says of an object"
                                          :needs #{:facts}
                                          :props {:object {:type :object}}
                                          :render (fn [{:keys [facts]} {:keys [object]} _]
                                                    (str "<p class=\"said\">" (get (facts object) "said") "</p>"))})
        library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:text "a person"]}
                 :person-knows {:presents :person :title "Knows" :order 60
                                :props {:object {:type :object :required true}}
                                :sources {:known {:query '[:find ?k ?n :in $ ?p :where [?p :person/knows ?k] [?k :person/name ?n]]
                                                  :inputs [[:prop :object]]}
                                          :broken {:query '[:find ?x :where [(nope ?x)]]}}
                                :layout [:stack
                                         [:table {:source :known :title "Known"}]
                                         [:table {:source :broken}]
                                         [:test-said {:object [:prop :object]}]]}}
        doc     {:ui/title "I" :ui/state {:who "ada"} :ui/layout [:inspector {:slot :who}]}
        snap    {:db db :schema {} :built "now"}
        given   {:facts (fn [ref] (swap! asked conj ref) {"said" (str "something of " ref)})}
        opts    (fn [given] (merge given {:library library :state {}}))
        direct  (:html (ui/view-drawing snap doc (opts given) "ada" "person-knows" nil))]
    (try
      (is (str/includes? direct "Grace"))
      (is (str/includes? direct "<p class=\"said\">something of ada</p>"))
      (is (str/includes? direct "query error"))
      (reset! asked [])
      (let [rec  (recording/recording snap given)
            html (:html (ui/view-drawing (:snapshot rec) doc (opts (:given rec)) "ada" "person-knows" nil))
            data (recording/data rec)
            ;; as it travels: JSON, and read again
            sent (clojure.data.json/read-str (clojure.data.json/write-str data))
            part (d/from-serializable (get-in sent ["snapshot" "db"]))
            {rdb :db rgiven :given} (cut/replay {:db part :answers (get sent "answers")
                                                 :calls (get sent "calls") :given (get sent "given")})]
        (is (= direct html) "recording changes nothing of the drawing")
        (is (= ["ada"] @asked))
        (is (= ["facts"] (get sent "given")))
        (is (nil? (get sent "problem")))
        (testing "drawn from the data, it is the same drawing — and neither the graph nor the capability is asked again"
          (reset! asked [])
          (is (= direct (:html (ui/view-drawing {:db rdb :schema {} :built "now"} doc (opts rgiven) "ada" "person-knows" nil))))
          (is (= [] @asked)))
        (testing "a query is answered by what the whole graph gave, never run over the part"
          (is (d/answering? rdb))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no answer to a query"
                                (d/q '[:find ?e :where [?e :person/name "Ada"]] rdb)))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no answer to the capability facts"
                                ((:facts rgiven) "grace"))))
        (testing "what is carried is what was read: the entities asked for, whole"
          (is (= "Ada" (:person/name (d/entity rdb (d/entid rdb [:person/id "ada"])))))
          (is (<= (count (d/datoms rdb :eavt)) (count (d/datoms db :eavt))))))
      (testing "what is not data is not carried: the recording says so, and the store answers with its drawing"
        (let [rec (recording/recording snap {:facts (fn [_] {"said" (fn [] 1)})})]
          (ui/view-drawing (:snapshot rec) doc (opts (:given rec)) "ada" "person-knows" nil)
          (is (string? (get (recording/data rec) "problem")))))
      (finally (swap! ui/registry dissoc :test-said)))))

(deftest a-value-that-says-its-kind-is-asked-for-through-the-view-that-edits-it
  (adapt!)
  (let [snap  {:db db :schema {}}
        ;; two views that edit a kind of value: prose in a box, rows in a grid
        lib   {:prose-editor {:doc "prose, in a box of several lines" :edits "prose" :title "Prose"
                              :props {:value {:type :string}}
                              :value :edited
                              :sources {:edited {:from :box :relation :value}}
                              :layout [:field {:as :box :lines 4 :value [:prop :value]}]}
               :rows-editor  {:doc "rows" :edits "rows" :title "Rows"
                              :props {:value {:type :string}}
                              :value :edited
                              :sources {:edited {:from :table :relation :value}}
                              :layout [:grid {:as :table :rows [:prop :value] :columns ["a" "b"]}]}}
        specs [["title" "any"] ["detail" "any" "prose"] ["more" "any" "prose"] ["rows" "any" "rows"] ["odd" "any" "no-such"]]
        held  {"detail" "as it was" "rows" "[[\"x\" \"y\"]]"}
        {:keys [doc args]} (ui/signature-view db nil specs held "File it" {:library lib})
        html  (:html (ui/render snap doc {:library lib}))]
    (testing "the document's commands may say the kind of a value"
      (let [doc (fn [args] {:ui/title "t" :ui/layout [:stack]
                            :ui/commands {:file {:doc "File" :args args :do [[:navigate :detail]]}}})]
        (is (empty? (ui/check (doc [[:detail :any "prose"]]) lib)))
        (is (seq (ui/check (doc [[:detail :entity "prose"]]) lib)) "only a value has a kind")
        (is (seq (ui/check (doc [[:detail :any :prose]]) lib)) "a kind is a string")
        (is (= [["detail" "any" "prose"]]
               (get-in (ui/table (doc [[:detail :any "prose"]]) db lib) ["commands" "file" "args"]))
            "and the table every port reads says it")))
    (testing "the view stands in the sheet in the field's place, named for the argument"
      (is (empty? (ui/check doc lib)))
      (is (= {"title" "arg-0/value" "detail" "arg-1/value" "more" "arg-2/value" "rows" "arg-3/value" "odd" "arg-4/value"} args))
      (is (str/includes? html "<textarea rows=\"4\" data-live=\"arg-2/value\"") "two of one kind, each under its own name")
      (is (str/includes? html "<span class=\"ui-label\">detail</span>"))
      (is (str/includes? html "class=\"ui-grid-value\" data-live=\"arg-3/value\""))
      (is (str/includes? html "<input type=\"text\" data-live=\"arg-0/value\"") "a value of no kind: a plain field")
      (is (str/includes? html "<input type=\"text\" data-live=\"arg-4/value\"") "a kind no view edits: a plain field"))
    (testing "with no library given, as before: a field for each"
      (is (= (ui/signature-view db nil (mapv #(vec (take 2 %)) specs) held "File it")
             (ui/signature-view db nil specs held "File it"))))
    (testing "a port's sheet holds the view as panes: a box, a grid"
      (let [tree    (ui/accept-panes snap lib :file {"detail" {"value" "as it was"} "rows" {"value" "[]"}} {:specs specs :doc "File it"})
            gadgets (->> (tree-seq coll? seq (get tree "root")) (filter map?) (keep #(get % "gadget")))
            by-live (into {} (for [g gadgets] [(get g "live") g]))]
        (is (= args (get tree "args")))
        (is (= ["text-area" "as it was"] ((juxt #(get % "class") #(get % "value")) (by-live "arg-1/value"))))
        (is (= "text-area" (get (by-live "arg-2/value") "class")))
        (is (= ["grid" "[]"] ((juxt #(get % "class") #(get % "value")) (by-live "arg-3/value"))))))
    (testing "the view by itself, for a port: its panes and where its value is read"
      (let [tree (ui/edit-panes snap lib "prose" "said" {})]
        (is (= "Prose" (get tree "title")))
        (is (= "box/value" (get tree "value")))
        (is (= "said" (->> (tree-seq coll? seq (get tree "root")) (filter map?) (keep #(get % "gadget")) first (#(get % "value"))))))
      (testing "a grid is a gadget of its own class: its columns, each row's cells as text, the rows as written"
        (let [tree (ui/edit-panes snap lib "rows" "[[\"x\" \"y\"] [\"z\"]]" {})]
          (is (= "table/value" (get tree "value")))
          (is (= {"class" "grid" "live" "table/value" "value" "[[\"x\" \"y\"] [\"z\"]]"
                  "columns" [{"name" "a"} {"name" "b"}] "rows" [["x" "y"] ["z" ""]]}
                 (get-in tree ["root" "gadget"])))))
      (testing "a view made of an HTML island holds nothing a port could read"
        (try
          (ui/register! :zz-island {:kind :island :doc "html only" :props {} :render (fn [_ _ _] "<div/>")})
          (is (nil? (ui/edit-panes snap (assoc lib :odd-editor {:doc "odd" :edits "odd" :title "Odd" :value :edited
                                                                :props {:value {:type :string}}
                                                                :sources {:edited {:from :box :relation :value}}
                                                                :layout [:stack [:field {:as :box}] [:zz-island]]})
                                    "odd" "x" {})))
          (finally (swap! ui/registry dissoc :zz-island))))
      (is (nil? (ui/edit-panes snap lib "no-such" nil {}))))
    (testing "an instance named in a document is read as any component that provides data"
      (let [doc {:ui/title "t"
                 :ui/sources {:said {:from :mine :relation :value}}
                 :ui/layout [:stack [:prose-editor {:as :mine :value "x"}] [:prose-editor {:as :yours}]]}
            html (:html (ui/render snap doc {:library lib}))]
        (is (empty? (ui/check doc lib)))
        (is (str/includes? html "<textarea rows=\"4\" data-live=\"mine/value\""))
        (is (str/includes? html "<textarea rows=\"4\" data-live=\"yours/value\""))
        (is (= "mine/value" (:value (ui/edit-view :prose-editor (:prose-editor lib) "x" :mine))))
        (is (seq (ui/check (assoc doc :ui/layout [:stack [:prose-editor {:as "mine"}]]) lib)) "a name is a keyword")))))

(deftest an-object-is-offered-the-moves-that-apply-where-it-stands
  ;; an attribute's moves are entities of the graph (the schema's :graph/moves); the
  ;; composite object-moves asks which go from what an object holds, and the :moves
  ;; gadget offers each as a button naming the change it makes
  (adapt!)
  (g/adapt! {:ident :person/id})
  (let [schema {":person/id"     {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":person/name"   {":graph/layer" "base"}
                ":person/note"   {":graph/layer" "base"}
                ":person/rank"   {":graph/layer" "base" ":graph/writable" true
                                  ":graph/moves" [{"from" "junior" "to" "senior" "label" "Promote"}
                                                  {"from" ["junior" "senior"] "to" "retired" "label" "Retire" "asks" ":person/note"}
                                                  {"from" "retired" "to" "junior"}]}
                ":attr/ident"    {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":attr/kind"     {":graph/layer" "base"}
                ":move/attribute" {":graph/layer" "base"}
                ":move/from"     {":graph/layer" "base"}
                ":move/to"       {":graph/layer" "base"}
                ":move/label"    {":graph/layer" "base"}
                ":move/asks"     {":graph/layer" "base"}
                ":move/doc"      {":graph/layer" "base"}
                ":move/order"    {":graph/layer" "base"}
                ":tx/source"     {":graph/layer" "base"}
                ":tx/label"      {":graph/layer" "base"}
                ":tx/file"       {":graph/layer" "base"}}
        db    (:db (g/build-db {:schema schema
                                :base [[{":person/id" "ada" ":person/name" "Ada" ":person/rank" "junior"}
                                        {":person/id" "grace" ":person/name" "Grace" ":person/rank" "retired"}
                                        {":person/id" "alan" ":person/name" "Alan"}]]}))
        snap  {:db db :schema schema}
        lib   (into {} (for [[n text] (builtin/components)] [(keyword n) (edn/read-string text)]))
        doc   {:ui/title "t" :ui/state {:who "ada"}
               :ui/layout [:stack [:object-moves {:object [:state :who]}]]}
        html  (fn [who] (:html (ui/render snap doc {:library lib :state {:who who}})))
        cmd   (fn [& xs] (str "data-command=\"" (ui/attr-json (vec xs)) "\""))]
    (testing "one entity per move, a list of values it goes from one each, in the order written"
      (is (= #{["junior" "senior" "Promote" 0] ["junior" "retired" "Retire" 1] ["senior" "retired" "Retire" 2]
               ["retired" "junior" "" 3]}
             (set (d/q '[:find ?f ?t ?l ?o :where [?m :move/attribute :person/rank] [?m :move/from ?f] [?m :move/to ?t]
                         [(get-else $ ?m :move/label "") ?l] [?m :move/order ?o]] db))))
      (is (= #{[:person/note]} (d/q '[:find ?a :where [?m :move/asks ?a]] db))))
    (testing "the document checks, and the moves that go from what the object holds are offered, in order"
      (is (empty? (ui/check doc lib)))
      (let [h (html "ada")]
        (is (str/includes? h "<div class=\"ui-moves\" role=\"group\" aria-label=\"Moves\">"))
        (is (str/includes? h (cmd "change" "ada" ":person/rank" "junior" "senior")))
        (is (str/includes? h (cmd "move" "ada" ":person/rank" "junior" "retired" ":person/note")))
        (is (< (str/index-of h "Promote") (str/index-of h "Retire…")) "a move that asks says so")
        (is (not (str/includes? h "&quot;retired&quot;,&quot;junior&quot;")) "one that does not apply is not offered")))
    (testing "another object, another value held: other moves"
      (let [h (html "grace")]
        (is (str/includes? h (cmd "change" "grace" ":person/rank" "retired" "junior")))
        (is (str/includes? h ">junior</button>") "a move with no label is called by the value it goes to")
        (is (not (str/includes? h "Promote"))))
      (is (not (str/includes? (html "alan") "ui-moves")) "an object that holds none of the values: nothing")
      (is (not (str/includes? (html nil) "ui-moves")) "and no object, nothing"))
    (testing "a port is told the same: a button's pane for each"
      (let [root  (get (ui/panes snap doc {:library lib :state {:who "ada"}}) "root")
            moves (->> (tree-seq coll? seq root) (filter #(and (map? %) (= "moves" (get % "tag")))) first)]
        (is (= ["button" "button"] (map #(get % "tag") (get moves "children"))))
        (is (= [["change" "ada" ":person/rank" "junior" "senior"] ["move" "ada" ":person/rank" "junior" "retired" ":person/note"]]
               (map #(get-in % ["gadget" "activate"]) (get moves "children"))))))
    (testing "drawn as a menu: it begins on what is held, an option that runs nothing, and each move is an option naming the command it runs"
      (let [doc  (assoc doc :ui/layout [:stack [:object-moves {:object [:state :who] :control "menu" :label "Rank"}]])
            h    (:html (ui/render snap doc {:library lib :state {:who "ada"}}))
            root (get (ui/panes snap doc {:library lib :state {:who "ada"}}) "root")
            menu (->> (tree-seq coll? seq root) (filter #(and (map? %) (= "moves" (get % "tag")))) first)
            [{l "label" g "gadget"} :as children] (get menu "children")
            promote (ui/attr-json ["change" "ada" ":person/rank" "junior" "senior"])
            table (ui/table {:ui/title "t" :ui/layout [:stack]} db {})
            run-chosen (get-in table ["commands" "run-chosen"])]
        (is (empty? (ui/check doc lib)))
        (is (not (str/includes? h "<button")) "no buttons")
        (is (str/includes? h "<span class=\"ui-label\">Rank</span>"))
        (is (str/includes? h (str "data-value-command=\"" (ui/attr-json ["run-chosen"]) "\" data-holds=\"1\"")))
        (is (str/includes? h "<option value=\"\" selected>junior</option>") "on what is held")
        (is (str/includes? h (str "<option value=\"" promote "\">Promote</option>")))
        (is (str/includes? h ">Retire…</option>"))
        (is (= 1 (count children)) "one menu for the one attribute")
        (is (= ["Rank" "option-pane" ["run-chosen"] ""] [l (get g "class") (get g "value-changed") (get g "value")]))
        (is (= [["" "junior"] [(json/write ["change" "ada" ":person/rank" "junior" "senior"]) "Promote"]
                [(json/write ["move" "ada" ":person/rank" "junior" "retired" ":person/note"]) "Retire…"]]
               (map (juxt #(get % "value") #(get % "text")) (get g "options"))))
        (testing "and the choice is the command it names, run in its place: none for what is held"
          (is (interact/runs? run-chosen))
          (is (= ["change" "ada" ":person/rank" "junior" "senior"]
                 (interact/chosen run-chosen [(json/write ["change" "ada" ":person/rank" "junior" "senior"])])))
          (is (nil? (interact/chosen run-chosen [""])))
          (is (nil? (interact/chosen run-chosen ["[not json"])))
          (is (not (interact/runs? (get-in table ["commands" "change"])))))
        (testing "unlabelled, a menu is called by the attribute's name"
          (let [doc (assoc doc :ui/layout [:stack [:object-moves {:object [:state :who] :control "menu"}]])]
            (is (str/includes? (:html (ui/render snap doc {:library lib :state {:who "ada"}})) "<span class=\"ui-label\">rank</span>"))))))
    (testing "the move command asks for the value its move asks for, as a value of that attribute"
      (let [move (get-in (ui/table {:ui/title "t" :ui/layout [:stack]} db {}) ["commands" "move"])]
        (is (= ["value" "any" {"of" "asks" "on" "object"}] (last (get move "args"))))
        (is (= [["change" "object" "attribute" "from" "to" "asks" "value"]] (get move "do")))
        (is (interact/needs-sheet? move ["ada" ":person/rank" "junior" "retired" ":person/note"]))))
    (testing "and asks in the sheet the framework's move-values makes: what the move does, over one field labelled with the attribute"
      (let [tree (-> (ui/accept-panes snap lib "move" {"object" {"value" "ada"} "attribute" {"value" ":person/rank"}
                                                     "from" {"value" "junior"} "to" {"value" "retired"} "asks" {"value" ":person/note"}}
                                      {})
                     clojure.data.json/write-str clojure.data.json/read-str)
            gadgets (->> (tree-seq coll? seq (get tree "root")) (filter map?) (keep #(get % "gadget")))
            texts   (->> (tree-seq coll? seq (get tree "root")) (filter #(and (map? %) (= "text" (get % "tag")))) (mapcat #(get % "text")))]
        (is (= "Make this move" (get tree "title")))
        (is (= {"value" "value-field/value"} (get tree "args")))
        (is (= ["text-area"] (map #(get % "class") gadgets)) "one field")
        (is (= ["Retire: "] texts) "what the move does, as the schema says")))))

(deftest a-value-of-an-attribute-is-asked-for-by-what-the-attribute-holds
  (adapt!)
  (g/adapt! {:ident :person/id})
  (let [schema {":person/id"    {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":person/name"  {":graph/layer" "base" ":graph/role" "title"}
                ":person/note"  {":graph/layer" "base" ":graph/role" "text"}
                ":person/rank"  {":graph/layer" "base" ":graph/values" ["junior" "senior" "retired"]}
                ":person/knows" {":db/valueType" ":db.type/ref" ":db/cardinality" ":db.cardinality/many" ":graph/layer" "base"}
                ":type/name"    {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":type/isa"     {":db/cardinality" ":db.cardinality/many" ":graph/layer" "base"}
                ":entity/isa"   {":db/cardinality" ":db.cardinality/many" ":graph/layer" "derived"}
                ":attr/ident"   {":db/unique" ":db.unique/identity" ":graph/layer" "base"}
                ":attr/kind"    {":graph/layer" "base"}
                ":attr/layer"   {":graph/layer" "base"}
                ":attr/role"    {":graph/layer" "base"}
                ":attr/values"  {":db/cardinality" ":db.cardinality/many" ":graph/layer" "base"}
                ":tx/source"    {":graph/layer" "base"}
                ":tx/label"     {":graph/layer" "base"}
                ":tx/file"      {":graph/layer" "base"}}
        db    (:db (g/build-db {:schema schema
                                :base [[{":type/name" "person"}
                                        {":person/id" "ada" ":person/name" "Ada" ":person/rank" "junior"}
                                        {":person/id" "grace" ":person/name" "Grace" ":person/rank" "senior"}]]}))
        db    (d/db-with db [{:person/id "ada" :person/knows [[:person/id "grace"]]}])
        snap  {:db db :schema {}}
        specs [["object" "any"] ["attribute" "any"] ["from" "any"] ["to" "any" {"of" "attribute"}]]
        sheet (fn [lib held & [opts]] (ui/signature-view db nil specs held "Change it" (merge {:library lib} opts)))
        html  (fn [lib held] (:html (ui/render snap (:doc (sheet lib held)) {:library lib})))
        ;; a view that edits prose — given, beside the value, what else the command has
        prose {:prose-editor {:doc "prose, in a box" :edits "text" :title "Prose"
                              :props {:value {:type :string} :attribute {:type :string} :object {:type :string}
                                      :from {:type :string}}
                              :value :edited
                              :sources {:edited {:from :box :relation :value}}
                              :layout [:stack
                                       [:label [:prop :attribute]]
                                       [:field {:as :box :lines 4 :value [:prop :from]}]]}}]
    (testing "what a value of an attribute is, read from the attribute as an entity"
      (is (= {:ident :person/rank :values? true :kinds ["choice" "value"]} (ui/attribute-kinds db ":person/rank")))
      (is (= {:ident :person/note :values? false :kinds ["text" "value"]} (ui/attribute-kinds db "person/note")))
      (is (= ["ref"] (:kinds (ui/attribute-kinds db :person/knows))))
      (is (nil? (ui/attribute-kinds db ":person/no-such")))
      (is (nil? (ui/attribute-kinds db nil)))
      (is (nil? (ui/attribute-kinds nil ":person/rank"))))
    (testing "the change command's new value is one of the attribute its argument names"
      (is (= ["to" "any" {"of" "attribute" "on" "object"}]
             (last (get-in (ui/table {:ui/title "t" :ui/layout [:stack]} db {}) ["commands" "change" "args"])))))
    (testing "a command may say so of a value, naming another of its arguments"
      (let [doc (fn [args] {:ui/title "t" :ui/layout [:stack]
                            :ui/commands {:put {:doc "Put" :args args :do [[:navigate :to]]}}})]
        (is (empty? (ui/check (doc [[:attribute :any] [:to :any {:of :attribute}]]) {})))
        (is (seq (ui/check (doc [[:attribute :any] [:to :any {:of :no-such}]]) {})) "an argument of the command")
        (is (seq (ui/check (doc [[:to :any {:of :to}]]) {})) "another one")
        (is (seq (ui/check (doc [[:attribute :any] [:to :entity {:of :attribute}]]) {})) "only a value")
        (is (seq (ui/check (doc [[:attribute :any] [:to :any {:of :attribute :more 1}]]) {})))
        (testing "and the argument that names the object holding it"
          (is (empty? (ui/check (doc [[:object :any] [:attribute :any] [:to :any {:of :attribute :on :object}]]) {})))
          (is (seq (ui/check (doc [[:attribute :any] [:to :any {:of :attribute :on :no-such}]]) {})))
          (is (seq (ui/check (doc [[:attribute :any] [:to :any {:of :attribute :on :attribute}]]) {})))
          (is (seq (ui/check (doc [[:object :any] [:to :any {:on :object}]]) {})) "not without the attribute"))))
    (testing "told which argument names the object, the sheet begins on what that object holds now"
      (let [specs [["object" "any"] ["attribute" "any"] ["from" "any"] ["to" "any" {"of" "attribute" "on" "object"}]]
            h     (fn [lib held] (:html (ui/render snap (:doc (ui/signature-view db nil specs held "Change it" {:library lib})) {:library lib})))]
        (is (str/includes? (h {} {"object" "grace" "attribute" ":person/rank"}) "<option value=\"senior\" selected>")
            "a menu: on the value held, which no argument gave")
        (is (str/includes? (h {} {"object" "grace" "attribute" ":person/rank" "to" "retired"}) "<option value=\"retired\" selected>")
            "what the command has for it comes first")
        (is (not (str/includes? (h {} {"object" "nobody" "attribute" ":person/rank"}) " selected>")) "no such object: the first")
        (is (str/includes? (h {} {"object" "ada" "attribute" ":person/name"}) "<input type=\"text\" data-live=\"arg-3/value\" value=\"Ada\"")
            "a field: the text held")
        (is (str/includes? (h {} {"object" "grace" "attribute" ":person/note"}) "<input type=\"text\" data-live=\"arg-3/value\" spellcheck")
            "nothing held: empty")
        (is (str/includes? (h {:ed {:doc "e" :edits "title" :props {:value {:type :string}} :value :edited
                                    :sources {:edited {:from :box :relation :value}}
                                    :layout [:field {:as :box :lines 2 :value [:prop :value]}]}}
                              {"object" "ada" "attribute" ":person/name"})
                           "<textarea rows=\"2\" data-live=\"arg-3/value\">Ada</textarea>")
            "a view that edits: given it as its value")
        (is (str/includes? (h {} {"object" "ada" "attribute" ":person/knows"}) "data-live=\"arg-3/value\" value=\"grace\"")
            "another object: its ref")
        (testing "the fields that decide how it is asked for say so, and no other"
          (let [page (h {} {"object" "ada"})]
            (is (str/includes? page "<input type=\"text\" data-live=\"arg-0/value\" value=\"ada\" data-decides=\"1\" data-value-command=\"[&quot;sheet-follow&quot;]\""))
            (is (str/includes? page "<input type=\"text\" data-live=\"arg-1/value\" data-decides=\"1\" data-value-command=\"[&quot;sheet-follow&quot;]\""))
            (is (= 2 (count (re-seq #"data-decides" page))))
            (is (contains? (get (ui/table {:ui/title "t" :ui/layout [:stack]} db {}) "commands") "sheet-follow")))
          (let [tree (ui/accept-panes snap {} :change {} {:specs specs :doc "Change it"})
                gadgets (->> (tree-seq coll? seq (get tree "root")) (filter map?) (keep #(get % "gadget")))]
            (is (= [true true nil nil] (map #(get % "decides") gadgets)) "a port is told the same")))))
    (testing "the schema lists the attribute's values: a menu of them, beginning on what the command has"
      (let [held {"object" "ada" "attribute" ":person/rank" "from" "junior" "to" "senior"}
            {:keys [doc args]} (sheet {} held)
            h    (html {} held)]
        (is (empty? (ui/check doc {})))
        (is (= "arg-3/value" (get args "to")))
        (is (str/includes? h "<select data-live=\"arg-3/value\">"))
        (is (= ["junior" "retired" "senior"] (map second (re-seq #"<option value=\"([^\"]+)\"" h))))
        (is (str/includes? h "<option value=\"senior\" selected>"))
        (is (str/includes? h "<span class=\"ui-label\">to</span>"))
        (is (str/includes? h "<input type=\"text\" data-live=\"arg-2/value\" value=\"junior\"") "the others are fields as before")
        (testing "and with nothing held it begins on the first"
          (is (not (str/includes? (html {} (dissoc held "to")) " selected>"))))))
    (testing "an attribute that lists none, and one the command does not name yet: a plain field"
      (is (str/includes? (html {} {"object" "ada" "attribute" ":person/name"}) "<input type=\"text\" data-live=\"arg-3/value\""))
      (is (str/includes? (html {} {"object" "ada"}) "<input type=\"text\" data-live=\"arg-3/value\""))
      (is (str/includes? (html {} {"object" "ada" "attribute" ":person/no-such"}) "<input type=\"text\" data-live=\"arg-3/value\"")))
    (testing "a view that edits what the attribute is for is found by the attribute's role, and given what else the command has"
      (let [held {"object" "ada" "attribute" ":person/note" "from" "as it stood"}
            {:keys [doc args]} (sheet prose held)
            h    (html prose held)]
        (is (empty? (ui/check doc prose)))
        (is (= "arg-3/value" (get args "to")))
        (is (str/includes? h "<textarea rows=\"4\" data-live=\"arg-3/value\">as it stood</textarea>"))
        (is (str/includes? h ":person/note") "the view was given the attribute")
        (is (= [:prose-editor {:attribute ":person/note" :object "ada" :from "as it stood" :as :arg-3}]
               (last (last (:ui/layout doc)))))))
    (testing "a view that edits a choice comes before the menu the framework makes"
      (let [lib {:pick {:doc "a choice" :edits "choice" :title "Pick"
                        :props {:value {:type :string}}
                        :value :edited
                        :sources {:edited {:from :box :relation :value}}
                        :layout [:field {:as :box :value [:prop :value]}]}}
            h   (html lib {"object" "ada" "attribute" ":person/rank" "to" "senior"})]
        (is (not (str/includes? h "<select")))
        (is (str/includes? h "<input type=\"text\" data-live=\"arg-3/value\" value=\"senior\""))))
    (testing "a port's sheet holds the same: the menu as a gadget, under the argument's name"
      (let [tree    (ui/accept-panes snap {} :change {"object" {"value" "ada"} "attribute" {"value" ":person/rank"} "from" "=junior"}
                                     {:specs specs :doc "Change it"})
            gadgets (->> (tree-seq coll? seq (get tree "root")) (filter map?) (keep #(get % "gadget")))
            menu    (first (filter #(= "arg-3/value" (get % "live")) gadgets))]
        (is (= "arg-3/value" (get-in tree ["args" "to"])))
        (is (= "option-pane" (get menu "class")))
        (is (= ["junior" "retired" "senior"] (map #(get % "value") (get menu "options"))))))))

(deftest a-value-is-edited-in-place-through-the-view-that-edits-its-kind
  (adapt!)
  (let [snap {:db db :schema {}}
        lib  {:rows-editor {:doc "rows" :edits "rows" :title "Rows"
                            :props {:value {:type :string}}
                            :value :edited
                            :sources {:edited {:from :table :relation :value}}
                            :layout [:grid {:as :table :rows [:prop :value] :columns ["a" "b"]}]}}
        doc  {:ui/title "t"
              :ui/state {:rows "=[[\"x\" \"y\"]]" :word "=hello" :other nil}
              :ui/layout [:stack
                          [:edit {:is "rows" :value [:state :rows] :command [:set-slot :rows] :label "Rows"}]
                          [:edit {:value [:state :word] :command [:set-slot :word]}]
                          [:edit {:is "no-such" :as :mine :value "as written" :command [:set-slot :other]}]]}
        opts {:library lib :state (:ui/state doc)}
        html (:html (ui/render snap doc opts))
        edits (fn [node] (->> (tree-seq coll? seq node) (filter #(and (map? %) (= "edit" (get % "tag"))))))]
    (testing "the node is made whole when the document is expanded: the view that edits the kind, named, in it"
      (is (empty? (ui/check doc lib)))
      (let [[_ a b c] (:ui/layout (:doc (ui/expand doc lib)))]
        (is (= "edit-1/value" (:live (second a))))
        (is (= [:grid {:as :edit-1 :rows [:state :rows] :columns ["a" "b"]}] (nth a 2)) "the view's own node holds the value, under the name")
        (is (= [:field {:as :edit-3 :value [:state :word]}] (nth b 2)) "no kind said: a field")
        (is (= [:edit {:is "no-such" :value "as written" :command [:set-slot :other] :live "mine/value"}
                [:field {:as :mine :value "as written"}]]
               c)
            "a kind no view edits: a field; a name of the document's own")
        (is (= (:doc (ui/expand doc lib)) (:doc (ui/expand (:doc (ui/expand doc lib)) lib))) "expanded again, it stays as it is")))
    (testing "the browser is told the live value and the command a new one runs"
      (is (str/includes? html (str "<div class=\"ui-edit\" data-edit-live=\"edit-1/value\" data-edit-command=\"[&quot;set-slot&quot;,&quot;rows&quot;]\">"
                                   "<span class=\"ui-label\">Rows</span><div class=\"ui-grid\">"
                                   "<input type=\"hidden\" class=\"ui-grid-value\" data-live=\"edit-1/value\" value=\"[[&quot;x&quot; &quot;y&quot;]]\"")))
      (is (str/includes? html (str "<div class=\"ui-edit\" data-edit-live=\"edit-3/value\" data-edit-command=\"[&quot;set-slot&quot;,&quot;word&quot;]\">"
                                   "<label class=\"ui-input ui-field\"><input type=\"text\" data-live=\"edit-3/value\" value=\"hello\"")))
      (is (str/includes? html "data-edit-live=\"mine/value\" data-edit-command=\"[&quot;set-slot&quot;,&quot;other&quot;]\"")))
    (testing "what the slot holds is what is shown: drawn again, the view begins on the new value"
      (is (str/includes? (:html (ui/render snap doc (assoc-in opts [:state :word] "=goodbye")))
                         "<input type=\"text\" data-live=\"edit-3/value\" value=\"goodbye\"")))
    (testing "a port is told the same: the name the value is held under, the command, the value as drawn"
      (let [tree (ui/panes snap doc opts)
            [a b c] (edits (get tree "root"))]
        (is (empty? (get tree "problems")))
        (is (= ["edit-1/value" ["set-slot" "rows"] "[[\"x\" \"y\"]]" "Rows"] (map a ["edits" "changed" "value" "label"])))
        (is (= {"class" "grid" "live" "edit-1/value" "value" "[[\"x\" \"y\"]]" "columns" [{"name" "a"} {"name" "b"}] "rows" [["x" "y"]]}
               (get-in a ["children" 0 "gadget"])))
        (is (= ["edit-3/value" ["set-slot" "word"] "hello"] (map b ["edits" "changed" "value"])))
        (is (= ["text-field" "edit-3/value" "hello"] (map (get-in b ["children" 0 "gadget"]) ["class" "live" "value"])))
        (is (= "mine/value" (get c "edits")))))
    (testing "its command is one of the table's, and it takes no kind that is not a string"
      (is (seq (ui/check (assoc doc :ui/layout [:edit {:value "x" :command [:no-such-command]}]) lib)))
      (is (seq (ui/check (assoc doc :ui/layout [:edit {:value "x"}]) lib)) "a command is required")
      (is (seq (ui/check (assoc doc :ui/layout [:edit {:is :rows :command [:set-slot :rows]}]) lib))))
    (testing "written with its view (one child, named): that child is the view, and what it holds the value (ticket:b1b723be)"
      (let [doc (assoc doc :ui/layout [:edit {:command [:set-slot :word]} [:field {:as :typed :value "w"}]])
            [_ props child] (:ui/layout (:doc (ui/expand doc lib)))
            h   (:html (ui/render snap doc opts))]
        (is (empty? (ui/check doc lib)))
        (is (= {:command [:set-slot :word] :live "typed/value" :bare true} props))
        (is (= [:field {:as :typed :value "w"}] child))
        (is (str/includes? h (str "<label class=\"ui-input ui-field\"><input type=\"text\" data-edit-live=\"typed/value\""
                                  " data-edit-command=\"[&quot;set-slot&quot;,&quot;word&quot;]\" data-live=\"typed/value\" value=\"w\""))
            "no wrapper: the element that holds the value carries the command")
        (is (not (str/includes? h "ui-edit\"")))
        (let [[e] (->> (tree-seq coll? seq (get (ui/panes snap doc opts) "root"))
                       (filter #(and (map? %) (= "edit" (get % "tag")))))]
          (is (= ["typed/value" ["set-slot" "word"]] (map e ["edits" "changed"])) "a port is told the same"))
        (is (= (:doc (ui/expand doc lib)) (:doc (ui/expand (:doc (ui/expand doc lib)) lib))) "expanded again, it stays as it is")))
    (testing "in a composite: each instance's own name"
      (let [lib (assoc lib :two {:doc "two" :props {} :layout [:stack [:edit {:command [:set-slot :word]}] [:edit {:command [:set-slot :word]}]]})
            doc (assoc doc :ui/layout [:stack [:two] [:two]])
            h   (:html (ui/render snap doc {:library lib :state (:ui/state doc)}))]
        (is (empty? (ui/check doc lib)))
        (is (= 4 (count (distinct (map second (re-seq #"data-edit-live=\"([^\"]+)\"" h)))))))))
  (testing "the component is one a port draws, and says what it is for"
    (is (not-any? #(= [:edit] (:path %)) (ui/check-components)))
    (is (= :container (:kind (@ui/registry :edit))))))

(deftest a-value-is-asked-for-by-an-acceptor-of-its-kind
  (adapt!)
  (let [snap {:db db :schema {}}
        files (ui/parse (slurp (clojure.java.io/resource "co/fwoar/moldable/app/ui/components/files-chooser.edn")))
        kinds (ui/parse (slurp (clojure.java.io/resource "co/fwoar/moldable/app/ui/components/kind-chooser.edn")))
        lib  {:files-chooser files
              :kind-chooser kinds
              ;; a view that accepts a command where it stands: its own button for it
              :giving {:doc "files given, with a note" :accepts :give :title "Give"
                       :props {}
                       :args {:files :chosen-files :note :why}
                       :sources {:chosen-files {:from :chosen :relation :value}
                                 :why          {:from :note :relation :value}}
                       :layout [:stack
                                [:acceptor {:type "files" :as :chosen :label "Files"}]
                                [:field {:as :note :label "note"}]
                                [:button {:command [:give]}]]}
              ;; and one that asks for the same in a sheet
              :give-values {:doc "a note" :accepts :give :title "Give" :props {}
                            :args {:note :why} :sources {:why {:from :note :relation :value}}
                            :layout [:field {:as :note}]}}
        doc  {:ui/title "t"
              :ui/commands {:give {:doc "Give files" :args [[:files :any "files"] [:note :any]] :do [[:set :note :note]]}}
              :ui/state {:note nil}
              :ui/layout [:stack [:giving]]}
        opts {:library lib :state (:ui/state doc)}
        html (:html (ui/render snap doc opts))]
    (testing "expanded, it is the view that edits its kind, named for it, holding nothing and running nothing"
      (is (empty? (ui/check doc lib)))
      (let [node (->> (tree-seq vector? seq (:ui/layout (:doc (ui/expand doc lib))))
                      (filter #(and (vector? %) (= :acceptor (first %)))) first)]
        (is (= [:acceptor {:type "files" :label "Files" :live "chosen/value"} [:files {:as :chosen}]] node))))
    (testing "drawn: the files gadget under its name, and the button told where the view holds the command's arguments"
      (is (str/includes? html "<div class=\"ui-acceptor\" data-acceptor-live=\"chosen/value\"><span class=\"ui-label\">Files</span><div class=\"ui-files\" data-files=\"chosen/value\">"))
      (is (str/includes? html "<input type=\"hidden\" data-live=\"chosen/value\" value=\"\" />"))
      (is (str/includes? html "data-follows=\"chosen/files\" data-rows=\"files\""))
      (is (str/includes? html (str "<button class=\"ui-button\" data-accept-command=\"[&quot;give&quot;]\""
                                   " data-accept-args=\"{&quot;files&quot;:&quot;chosen/value&quot;,&quot;note&quot;:&quot;note/value&quot;}\""
                                   " data-accept-clears=\"[&quot;chosen/value&quot;,&quot;note/value&quot;]\">give</button>"))))
    (testing "a port is told the same: what the acceptor's child holds what is chosen under, and each argument's place in order"
      (let [tree (ui/panes snap doc opts)
            nodes (->> (tree-seq coll? seq (get tree "root")) (filter map?))
            acceptor (first (filter #(= "acceptor" (get % "tag")) nodes))
            button (first (filter #(= "button" (get % "tag")) nodes))]
        (is (empty? (get tree "problems")))
        (is (= ["chosen/value" "files" "Files"] (map acceptor ["accepts" "kind" "label"])))
        (is (= {"class" "files" "label" "Drop files here" "button" "Choose files…"
                "live" "chosen/value" "list" "chosen/files" "said" "chosen/said"}
               (get-in acceptor ["children" 0 "gadget"])))
        (is (= [{"arg" "files" "live" "chosen/value"} {"arg" "note" "live" "note/value"}]
               (get-in button ["gadget" "accept"])))
        (is (= ["chosen/value" "note/value"] (get-in button ["gadget" "clears"]))
            "and which of them its acceptors and fields hold: what is cleared once the command is done")))
    (testing "a view with its own button for the command is no sheet's: the sheet is asked by the other"
      (is (= :give-values (first (ui/accepting lib :give)))))
    (testing "only a kind some view edits can be asked for: no field stands in for one"
      (let [bad (assoc doc :ui/layout [:acceptor {:type "no-such" :as :x}])]
        (is (= [[:ui/layout :acceptor :type]] (map :path (ui/check bad lib))))
        (is (str/includes? (:message (first (ui/check bad lib))) "no view accepts a value of the kind \"no-such\""))))
    (testing "its :type says it holds a kind that can be accepted: the designer offers the kind chooser for it"
      (is (= "accepted-kind" (get-in @ui/registry [:acceptor :props :type :is])))
      (is (= :kind-chooser (first (ui/editing lib "accepted-kind")))))
    (testing "written with a child, or said where it is read, the kind is still checked"
      (is (= [[:ui/layout :acceptor :type]]
             (map :path (ui/check (assoc doc :ui/layout [:acceptor {:type "nope"} [:field {:as :x}]]) lib))))
      (is (= [[:ui/layout :acceptor :type]]
             (map :path (ui/check (assoc doc :ui/layout [:acceptor {:type "nope" :live "x/value"}]) lib)))))
    (testing "a composite's own acceptors are checked whether or not a document places it"
      (let [bad {:doc "x" :layout [:stack [:acceptor {:type "nope" :as :q}]]}]
        (is (= [[:ui/components :bad :layout :acceptor :type]]
               (map :path (ui/check-composite [:ui/components :bad] :bad bad lib))))
        (is (= [[:ui/components :bad :layout :acceptor :type]]
               (map :path (ui/check (assoc doc :ui/components {:bad bad}) lib))))
        (is (= [[:ui/components :bad :layout :acceptor :type]]
               (map :path (ui/check (assoc doc :ui/components {:bad bad} :ui/layout [:stack [:bad]]) lib)))
            "placed, it is reported once: as the composite's")
        (is (empty? (ui/check-composite [:ui/components :handed] :handed
                                        {:doc "x" :props {:kind {:type :string}}
                                         :layout [:acceptor {:type [:prop :kind] :as :q}]} lib))
            "a kind it is handed is checked where an instance gives it")
        (is (empty? (ui/check-composite [:ui/components :giving] :giving (:giving lib) lib)))))
    (testing "two instances of a view made of views, named, each read their own: the nested view's nodes are named with the instance, and a field of the same name elsewhere is no one's"
      (let [lib2 (assoc lib
                        :about {:doc "a note" :layout [:field {:as :note :label "note"}]}
                        :giving2 (assoc (:giving lib) :layout [:stack
                                                               [:acceptor {:type "files" :as :chosen}]
                                                               [:about]
                                                               [:button {:command [:give]}]]))
            two  (assoc doc :ui/layout [:stack [:field {:as :note}] [:giving2 {:as :a}] [:giving2 {:as :b}]])
            exp  (:ui/layout (:doc (ui/expand two lib2)))
            nodes (filter vector? (tree-seq vector? seq exp))
            named (fn [tag] (keep #(when (= tag (first %)) (:as (second %))) nodes))]
        (is (empty? (ui/check two lib2)))
        (is (= [:note :a.note :b.note] (named :field)))
        (is (= [:a.chosen :b.chosen] (named :files)))
        (is (= [{"files" "a.chosen/value" "note" "a.note/value"} {"files" "b.chosen/value" "note" "b.note/value"}]
               (keep #(when (= :button (first %)) (:accept (second %))) nodes)))
        (is (= [["a.chosen/value" "a.note/value"] ["b.chosen/value" "b.note/value"]]
               (keep #(when (= :button (first %)) (:clears (second %))) nodes))
            "the field of a view composed in it is its own, to clear")))))

(deftest an-edit-reads-its-value-from-a-source
  (adapt!)
  (let [snap {:db db :schema {}}
        lib  {:text-box {:doc "text" :edits "words" :title "Words"
                         :props {:value {:type :string}}
                         :value :edited
                         :sources {:edited {:from :box :relation :value}}
                         :layout [:field {:as :box :value [:prop :value] :lines 3}]}
              ;; a view that reads one of its own sources as text
              :named {:doc "a name" :props {:object {:type :object}}
                      :sources {:name {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                      :layout [:field {:value [:source :name]}]}}
        doc  {:ui/title "t"
              :ui/state {:who "ada"}
              :ui/sources {:held {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]] :inputs [[:state :who]]}
                           :none {:query '[:find ?n :where [?p :person/id "zz"] [?p :person/name ?n]]}}
              :ui/layout [:stack
                          [:edit {:is "words" :current :held :command [:change [:state :who] ":person/name"]}]
                          [:edit {:current :held :command [:change [:state :who] ":person/name"]}]
                          [:edit {:as :empty :current :none :command [:change [:state :who] ":person/name"]}]
                          [:named {:object [:state :who]}]]}
        opts {:library lib :state (:ui/state doc)}
        html (fn [opts] (:html (ui/render snap doc opts)))
        edits (fn [node] (->> (tree-seq coll? seq node) (filter #(and (map? %) (= "edit" (get % "tag"))))))]
    (testing "expanded, the view's value is the source's first, to be read when it is drawn"
      (is (empty? (ui/check doc lib)))
      (let [[_ a b c] (:ui/layout (:doc (ui/expand doc lib)))]
        (is (= [:field {:as :edit-1 :value [:source :held] :lines 3}] (nth a 2)))
        (is (= [:field {:as :edit-3 :value [:source :held]}] (nth b 2)))
        (is (= [:field {:as :empty :value [:source :none]}] (nth c 2)))))
    (testing "drawn: what the query holds is shown, and the command is given it before the new value"
      (let [h (html opts)]
        (is (str/includes? h (str "<div class=\"ui-edit\" data-edit-live=\"edit-1/value\" data-edit-command=\""
                                  "[&quot;change&quot;,&quot;ada&quot;,&quot;:person/name&quot;,{&quot;value&quot;:&quot;Ada&quot;}]\">")))
        (is (str/includes? h "data-live=\"edit-1/value\""))
        (is (re-find #"<textarea[^>]*data-live=\"edit-1/value\"[^>]*>Ada</textarea>" h))
        (is (str/includes? h "<input type=\"text\" data-live=\"edit-3/value\" value=\"Ada\""))))
    (testing "an object that holds nothing: an empty view, and a change from the empty text (an argument the command has)"
      (let [h (html opts)]
        (is (str/includes? h (str "data-edit-live=\"empty/value\" data-edit-command=\""
                                  "[&quot;change&quot;,&quot;ada&quot;,&quot;:person/name&quot;,{&quot;value&quot;:&quot;&quot;}]\">")))
        (is (str/includes? h "<input type=\"text\" data-live=\"empty/value\" spellcheck"))
        (is (not (interact/needs-sheet? {"args" [["object" "any"] ["attribute" "any"] ["from" "any"] ["to" "any"]]}
                                        ["ada" ":person/name" {"value" ""} {"value" "x"}])))))
    (testing "it follows the object: another one in the slot, another value held and changed from"
      (let [h (html (assoc-in opts [:state :who] "grace"))]
        (is (str/includes? h "&quot;grace&quot;,&quot;:person/name&quot;,{&quot;value&quot;:&quot;Grace&quot;}]"))
        (is (str/includes? h "<input type=\"text\" data-live=\"edit-3/value\" value=\"Grace\""))))
    (testing "the records' drawing is the same, and is made again when the slot the source reads changes"
      (let [cache (ui/make-output-cache)
            drawn (fn [opts] (str "<div class=\"ui-root\">" (ui/record->html (:records (ui/render-records snap doc (assoc opts :cache cache)))) "</div>"))]
        (is (= (html opts) (drawn opts)))
        (is (= (html (assoc-in opts [:state :who] "grace")) (drawn (assoc-in opts [:state :who] "grace"))))
        (is (= (html opts) (drawn opts)))))
    (testing "a port is told the value held, and the command with it"
      (let [[a _ c] (edits (get (ui/panes snap doc opts) "root"))]
        (is (= ["edit-1/value" ["change" "ada" ":person/name" {"value" "Ada"}] "Ada"] (map a ["edits" "changed" "value"])))
        (is (= ["text-area" "edit-1/value" "Ada"] (map (get-in a ["children" 0 "gadget"]) ["class" "live" "value"])))
        (is (= ["change" "ada" ":person/name" {"value" ""}] (get c "changed")))
        (is (nil? (get c "value")))))
    (testing "text read from a source anywhere text is wanted; a composite's own source is its instance's"
      (is (re-find #"<label class=\"ui-input ui-field\"><input type=\"text\" value=\"Ada\"" (html opts)))
      (is (seq (ui/check (assoc doc :ui/layout [:field {:value [:source :no-such]}]) lib)) "a source of the document"))
    (testing "the source is one of the document's"
      (is (seq (ui/check (assoc doc :ui/layout [:edit {:current :no-such :command [:set-slot :who]}]) lib))))))

(deftest a-command-no-view-accepts-is-asked-for-by-its-signature
  (adapt!)
  (let [typed (d/db-with db [{:person/id "ada" :entity/isa "person"} {:person/id "grace" :entity/isa "person"}])
        snap  {:db typed :schema {}}
        specs [["who" "person"] ["word" "any"] ["when" "year"]]
        {:keys [title doc args]} (ui/signature-view typed {:ui/types {:year {:isa :value}}} specs {"word" "hello" "who" "ada"} "Note it")
        html  (:html (ui/render snap doc {}))
        tree  (ui/accept-panes snap {} :note {"word" {"value" "hello"}} {:specs specs :doc "Note it"})
        gadgets (map #(get % "gadget") (get-in tree ["root" "children"]))]
    (is (= "Note it" title (get tree "title")))
    (is (empty? (ui/check doc nil)))
    (is (= {"who" "arg-0/value" "word" "arg-1/value" "when" "arg-2/value"} args (get tree "args")))
    (testing "an object is a field that completes among the objects of its type, and accepts nothing else"
      (is (str/includes? html "<input type=\"text\" data-live=\"arg-0/value\" value=\"ada\" list=\"ui-options-arg-0-value\" data-strict=\"1\""))
      (is (str/includes? html "<datalist id=\"ui-options-arg-0-value\"><option value=\"ada\" label=\"Ada\"></option><option value=\"grace\" label=\"Grace\"></option></datalist>"))
      (is (= [{"value" "ada" "text" "Ada"} {"value" "grace" "text" "Grace"}] (get (first gadgets) "options")))
      (is (true? (get (first gadgets) "strict"))))
    (testing "a value — of type any, or of a type under the value root — is a plain field, holding what the command has"
      (is (str/includes? html "<input type=\"text\" data-live=\"arg-1/value\" value=\"hello\" spellcheck"))
      (is (not (str/includes? html "ui-options-arg-2")))
      (is (= "hello" (get (second gadgets) "value")))
      (is (nil? (get (nth gadgets 2) "options"))))
    (testing "a view that accepts the command still comes first, and with no signature given there is no sheet"
      (is (nil? (ui/accept-panes snap {} :note {} {}))))
    (testing "what was typed in a field that completes is one of its options, by value or by what one is called"
      (let [options [{"value" "ada" "text" "Ada"} {"value" "grace" "text" "Grace"} {"value" "g2" "text" "grace"}]]
        (is (= "ada" (interact/resolve-option options "ada") (interact/resolve-option options " ADA ")))
        (is (= "grace" (interact/resolve-option options "grace")) "its value first")
        (is (nil? (interact/resolve-option options "Grace ")) "called that by two: not settled")
        (is (nil? (interact/resolve-option options "nobody")))
        (is (nil? (interact/resolve-option options "")))))))

(deftest a-menu-over-a-long-source-is-a-field-that-is-searched
  ;; ticket:6a2d885c
  (adapt!)
  (let [many (d/db-with db (for [i (range 60)]
                             {:person/id (format "p%02d" i) :person/name (str "Person " (format "%02d" i))
                              :entity/isa "person"}))
        doc  {:ui/title "t"
              :ui/state {:who nil}
              :ui/sources {:people {:query '[:find ?e :where [?e :entity/isa "person"]]}
                           :one    {:query '[:find ?e :where [?e :person/id "p41"]]}
                           :read   {:from :pick :relation :value}
                           :read2  {:from :begun :relation :value}}
              :ui/layout [:stack
                          [:menu {:as :pick :source :people :label "who"}]
                          [:menu {:as :begun :source :people :initial :one}]
                          [:menu {:source :people :command [:set-slot :who]}]
                          [:menu {:source :people :current :one :command [:change "task:a" ":task/owner"]}]
                          [:table {:source :read}] [:table {:source :read2}]]}
        q    "[:find ?e :where [?e :entity/isa \"person\"]]"
        html (fn [db] (:html (ui/render {:db db :schema {}} doc {})))
        gadgets (fn [db] (->> (tree-seq coll? seq (get (ui/panes {:db db :schema {}} doc {}) "root"))
                              (filter map?) (keep #(get % "gadget")) vec))
        h    (html many)
        few  (d/db-with db [{:person/id "ada" :entity/isa "person"} {:person/id "grace" :entity/isa "person"}])]
    (is (empty? (ui/check doc nil)))
    (testing "a source of no more than a menu is sent with: a select of its rows, as it was"
      (is (= 4 (count (re-seq #"<select" (html few)))))
      (is (not (str/includes? (html few) "data-complete-q")))
      (is (= ["option-pane" "option-pane" "option-pane" "option-pane"] (map #(get % "class") (gadgets few)))))
    (testing "more: no select, but a field that completes among them and accepts nothing else — sent the first fifty"
      (is (not (str/includes? h "<select")))
      (is (= (* 4 interact/completion-limit) (count (re-seq #"<option " h))))
      (is (str/includes? h (str "<label class=\"ui-input ui-field\"><span class=\"ui-label\">who</span>"
                                "<input type=\"text\" data-live=\"pick/value\" list=\"ui-options-pick-value\" data-strict=\"1\""
                                " data-typing-command=\"[&quot;complete-field&quot;]\""
                                " data-complete-q=\"" (str/replace q "\"" "&quot;") "\" data-complete-in=\"[]\"")))
      (is (not (str/includes? h "Person 57")) "the rest are asked for as it is typed"))
    (testing "it begins empty — on its :initial where that is one of them, though it was not sent"
      (is (str/includes? h "<input type=\"text\" data-live=\"begun/value\" value=\"p41\" list=\"ui-options-begun-value\""))
      (is (str/includes? h "<td>p41</td>") "and provides what it begins on")
      (is (= 1 (count (re-seq #"<td>" h))) "one that begins empty provides nothing"))
    (testing "a menu that acts: its command is run with the choice, settled first (not with what was typed)"
      (is (str/includes? h (str "<input type=\"text\" value=\"\" list=\"ui-options-set-slot-who\" data-strict=\"1\""
                                " data-typing-command=\"[&quot;complete-field&quot;]\""
                                " data-complete-q=\"" (str/replace q "\"" "&quot;") "\" data-complete-in=\"[]\""
                                " data-choice-command=\"[&quot;set-slot&quot;,&quot;who&quot;]\"")))
      (is (not (str/includes? h "data-value-command")))
      (is (str/includes? h (str "<input type=\"text\" value=\"p41\" list=\"ui-options-change-task-a--task-owner-p41\" data-strict=\"1\""))
          "with :current it shows what is held, and the command is given it")
      (is (str/includes? h "data-choice-command=\"[&quot;change&quot;,&quot;task:a&quot;,&quot;:task/owner&quot;,&quot;p41&quot;]\"")))
    (testing "a port is told every option, that only they are accepted, and what to ask the store"
      (let [[a b c d] (gadgets many)]
        (is (= ["text-field" "text-field" "text-field" "text-field"] (map #(get % "class") [a b c d])))
        (is (= [60 true {"q" q "in" [] "total" 60} "pick/value" ""] (map #(% a) [#(count (get % "options")) #(get % "strict") #(get % "complete") #(get % "live") #(get % "value")])))
        (is (= "p41" (get b "value")))
        (is (= [["set-slot" "who"] nil true] (map c ["value-changed" "live" "strict"])))
        (is (= [["change" "task:a" ":task/owner" "p41"] "p41"] (map d ["value-changed" "value"])))))))

(deftest a-completing-field-searches-beyond-what-it-holds
  ;; ticket:c425d2f6
  (adapt!)
  (let [many  (d/db-with db (for [i (range 60)]
                              {:person/id (format "p%02d" i) :person/name (str "Person " (format "%02d" i) (when (= i 57) " Lovelace"))
                               :entity/isa "person"}))
        snap  {:db many :schema {}}
        specs [["who" "person"]]
        q     "[:find ?e :where [?e :entity/isa \"person\"]]"
        sheet (fn [db] (let [{:keys [doc]} (ui/signature-view db nil specs {} "Pick")]
                         [(:html (ui/render {:db db :schema {}} doc {}))
                          (get (first (get-in (ui/accept-panes {:db db :schema {}} {} :pick {} {:specs specs :doc "Pick"}) ["root" "children"])) "gadget")]))
        [html gadget] (sheet many)
        few   (d/db-with db [{:person/id "ada" :entity/isa "person"} {:person/id "grace" :entity/isa "person"}])
        [few-html few-gadget] (sheet few)]
    (testing "what fits what was typed: every word, in the value or what it is called; what it is, then what begins with it, first"
      (let [options [{"value" "ada" "text" "Ada Lovelace"} {"value" "grace" "text" "Grace Hopper"}
                     {"value" "lovelace-2" "text" "Another Lovelace"} {"value" "hop" "text" "Hopper"}]
            values  (fn [text] (mapv #(get % "value") (interact/matching-options options text)))]
        (is (= ["ada" "grace" "lovelace-2" "hop"] (values "") (values "  ")))
        (is (= ["lovelace-2" "ada"] (values "LOVELACE")) "one that begins with it (its value does) before one that holds it")
        (is (= ["lovelace-2"] (values "lovelace-")) "by its value too")
        (is (= ["hop" "grace"] (values "hopper")) "the one called exactly that first")
        (is (= ["grace"] (values "hopper grace")) "the words in any order")
        (is (= [] (values "nobody")))))
    (testing "a field whose source holds no more than it is sent with is as it was"
      (is (nil? (get few-gadget "complete")))
      (is (not (str/includes? few-html "data-complete-q")))
      (is (not (str/includes? few-html "data-typing-command"))))
    (testing "one whose source holds more comes with the first of them, and says what to ask for the rest"
      (is (= 60 (count (get gadget "options"))) "a port is still told them all")
      (is (= {"q" q "in" [] "total" 60} (get gadget "complete")))
      (is (= interact/completion-limit (count (re-seq #"<option " html))))
      (is (str/includes? html "<option value=\"p00\" label=\"Person 00\"></option>"))
      (is (not (str/includes? html "Person 57")))
      (is (str/includes? html (str "data-strict=\"1\" data-typing-command=\"[&quot;complete-field&quot;]\""
                                   " data-complete-q=\"" (str/replace q "\"" "&quot;") "\" data-complete-in=\"[]\"")))
      (is (empty? (ui/check-global-table)))
      (is (not (interact/listed? (get-in (ui/table {:ui/layout [:stack]} many {}) ["commands" "complete-field"])))))
    (testing "the store answers what fits, and settles what was typed among all of them (the graph function `options`)"
      (let [ask (fn [opts] (co.fwoar.moldable.api/graph-call snap "options" [q [] opts] nil))]
        (is (= {"options" [{"value" "p57" "text" "Person 57 Lovelace"}] "total" 1} (ask {"text" "lovelace"})))
        (is (= 60 (get (ask {"text" "person"}) "total")))
        (is (= interact/completion-limit (count (get (ask {"text" "person"}) "options"))))
        (is (= 3 (count (get (ask {"text" "person" "limit" 3}) "options"))))
        (is (= ["p50" "p51"] (map #(get % "value") (get (ask {"text" "p5" "limit" 2}) "options"))))
        (is (= "p57" (get (ask {"text" "person 57 lovelace" "resolve" true}) "value")) "by what exactly one is called")
        (is (= "p59" (get (ask {"text" "p59" "resolve" true}) "value")) "by its value, though it was never sent")
        (is (nil? (get (ask {"text" "person" "resolve" true}) "value")))
        (is (contains? (ask {"text" "nobody" "resolve" true}) "value"))
        (is (= {"options" [] "total" 0} (ask {"text" "nobody"})))
        (is (= {"options" [] "total" 0} (co.fwoar.moldable.api/graph-call snap "options" ["[:find ?e :where" [] {}] nil))
            "a query that cannot run offers nothing")))
    (testing "a type only the document declares is asked for by the view that accepts its supertype, given the document's types"
      (let [lib   {:a-person {:accepts {:type :person}
                              :props   {:label {:type :string}}
                              :sources {:people {:query '[:find ?e :where [?e :person/name]]}
                                        :picked {:from :chosen :relation :value}}
                              :value   :picked
                              :layout  [:menu {:as :chosen :source :people :label [:prop :label]}]}}
            ;; (the view's menu is over more than a menu holds: it too is a field —
            ;; ticket:6a2d885c — so the two are told apart by the name the value is held under)
            live  (fn [opts] (get-in (ui/accept-panes snap lib "" {} (merge {:specs [["who" "friend"]] :doc "Pick"} opts))
                                     ["root" "children" 0 "gadget" "live"]))]
        (is (= "arg-0/value" (live {})) "the server is not told the document: the default field")
        (is (= "arg-0.chosen/value" (live {:types {:ui/types {:friend {:isa :person}}}})))))))

(def ^:private a-person
  "A view that accepts a person: a menu of the people, read under the instance's name."
  {:accepts {:type :person}
   :props   {:label {:type :string} :value {:type :string} :type {:type :value}}
   :sources {:people {:query '[:find ?e :where [?e :person/name]]}
             :held   {:query '[:find ?r :in $ ?r] :inputs [[:prop :value]]}
             :picked {:from :chosen :relation :value}}
   :value   :picked
   :layout  [:menu {:as :chosen :source :people :label [:prop :label] :initial :held}]})

(deftest an-argument-is-asked-for-by-the-view-that-accepts-its-type
  (adapt!)
  (let [typed (d/db-with db [{:person/id "ada" :entity/isa "person"} {:person/id "grace" :entity/isa "person"}
                             {:type/name "poet" :type/isa "person"}])
        snap  {:db typed :schema {}}
        lib   {:a-person a-person}
        specs [["from" "person"] ["to" "poet"] ["word" "any"] ["thing" "entity"]]]
    (testing "the check: a type to accept, and the source that holds what was chosen"
      (is (empty? (ui/check-composite [] :a-person a-person)))
      (is (= :person (ui/accepted-type a-person)))
      (is (nil? (ui/accepted-type {:accepts :note})))
      (is (some #(= [:accepts] (:path %)) (ui/check-composite [] :x (assoc a-person :accepts {:type "person"}))))
      (is (some #(= [:value] (:path %)) (ui/check-composite [] :x (dissoc a-person :value))))
      (is (some #(= [:value] (:path %)) (ui/check-composite [] :x (assoc a-person :value :people)))
          "the source is a component's data")
      (is (some #(= [:args] (:path %)) (ui/check-composite [] :x (assoc a-person :args {:who :picked})))
          "a view that accepts a type gathers no command's arguments")
      (is (some #(= [:value] (:path %))
                (ui/check-composite [] :x {:accepts :note :value :v :sources {:v {:from :f :relation :value}}
                                           :layout [:field {:as :f}]}))
          "nor has a view that accepts a command a :value"))
    (testing "found by the argument's type, else the nearest supertype's; not for another type"
      (let [supers {:poet [:person]}]
        (is (= :a-person (first (ui/accepting-type lib supers :entity "person"))))
        (is (= :a-person (first (ui/accepting-type lib supers :entity "poet"))))
        (is (nil? (ui/accepting-type lib supers :entity "place")))
        (is (nil? (ui/accepting-type lib supers :entity "entity")))
        (is (nil? (ui/accepting-type {} supers :entity "person")))
        (is (= :near (first (ui/accepting-type (assoc lib :near (assoc a-person :accepts {:type :poet})) supers :entity "poet"))))
        (is (nil? (ui/accepting lib "person")) "it accepts no command of that name")
        (testing "a view that accepts a document's own command is found for that document, before one that accepts the name alone, and for no other (ticket:6c3b73bb)"
          (let [v    (fn [accepts] {:accepts accepts :args {:who :w} :sources {:w {:from :f :relation :value}}
                                    :layout [:field {:as :f}]})
                lib' {:start-here (v {:command :start :ui :tickets})
                      :start-any  (v :start)
                      :done-here  (v {:command :done :ui :tickets})}]
            (is (= :start-here (first (ui/accepting lib' "start" "tickets"))))
            (is (= :start-here (first (ui/accepting lib' :start :tickets))))
            (is (= :start-any (first (ui/accepting lib' "start" "review"))))
            (is (= :start-any (first (ui/accepting lib' "start"))))
            (is (= :done-here (first (ui/accepting lib' "done" "tickets"))))
            (is (nil? (ui/accepting lib' "done" "review")) "another document's done is another command")
            (is (nil? (ui/accepting lib' "done")))
            (is (empty? (ui/check-composite [:start-here] :start-here (:start-here lib'))))
            (is (seq (ui/check-composite [:x] :x (v {:command :start :of :tickets}))))
            (is (seq (ui/check-composite [:x] :x (v {:command "start"}))))))
        (is (nil? (ui/accepting lib nil)))
        (is (nil? (ui/accepting lib "")))))
    (let [{:keys [doc args]} (ui/signature-view typed nil specs {"from" "grace" "word" "hi"} "Send it" {:library lib})
          html (:html (ui/render snap doc {:library lib}))
          tree (ui/accept-panes snap lib "" {"from" "grace"} {:specs specs :doc "Send it"})
          gadgets (map #(get % "gadget") (get-in tree ["root" "children"]))]
      (testing "the sheet: the accepting view for each argument of the type, named for its argument"
        (is (empty? (ui/check doc lib)))
        (is (= {"from" "arg-0.chosen/value" "to" "arg-1.chosen/value" "word" "arg-2/value" "thing" "arg-3/value"}
               args (get tree "args")))
        (is (= [:a-person {:as :arg-0 :label "from" :type "person" :value "grace"}] (get-in doc [:ui/layout 1])))
        (is (= [:a-person {:as :arg-1 :label "to" :type "poet"}] (get-in doc [:ui/layout 2])))
        (is (= [:field {:as :arg-3 :label "thing" :source :arg-3-options :strict true}] (get-in doc [:ui/layout 4]))
            "no view accepts its type: the field that completes"))
      (testing "two arguments of one type are two live sources, each holding its own"
        (is (str/includes? html "data-live=\"arg-0.chosen/value\""))
        (is (str/includes? html "data-live=\"arg-1.chosen/value\""))
        (is (= ["arg-0.chosen/value" "arg-1.chosen/value" "arg-2/value" "arg-3/value"] (map #(get % "live") gadgets)))
        (is (= ["option-pane" "option-pane" "text-field" "text-field"] (map #(get % "class") gadgets)))
        (is (= "grace" (get (first gadgets) "value")) "what the command already has is chosen")
        (is (= "ada" (get (second gadgets) "value")))
        (is (= [{"value" "ada" "text" "Ada"} {"value" "grace" "text" "Grace"}] (get (first gadgets) "options"))
            "a menu of objects: each its ref, called by its title")))
    (testing "an instance's name is its nodes' names' beginning; one not named is as it was"
      (let [named   (:doc (ui/expand {:ui/layout [:stack [:a-person {:as :who}] [:a-person {:label "x"}]]} lib))
            sources (:ui/sources named)]
        (is (= :who.chosen (get-in named [:ui/layout 1 1 :as])))
        (is (= :chosen (get-in named [:ui/layout 2 1 :as])))
        (is (= #{:who.chosen :chosen} (set (keep :from (vals sources)))))
        (is (empty? (:problems (ui/expand {:ui/layout [:a-person {:as :who}]} lib))))
        (is (seq (:problems (ui/expand {:ui/layout [:a-person {:as "who"}]} lib))))))))

(deftest a-key-runs-the-same-command-on-every-port
  (let [table {"commands" {"refresh" {"key" "r"}
                           "Reverse" {"key" "R"}
                           "home"    {"keys" "Shift+Cmd+H"}
                           "help"    {"keys" "shift+h"}
                           "find"    {"keys" "ctrl+f"}
                           "plain"   {"doc" "no key"}}}]
    (is (= "cmd+shift+h" (interact/normalize-keys "Shift+Cmd+H") (ui/normalize-keys "command+shift+h")))
    (is (nil? (interact/normalize-keys "h")) "a chord has a modifier")
    (is (= "cmd+shift+h" (interact/key-chord "h" ["shift" "cmd"])))
    (testing "a bare character, while nothing is being typed into"
      (is (= "refresh" (interact/keyed-command table "r" [] false)))
      (is (= "Reverse" (interact/keyed-command table "R" [] false)))
      (is (nil? (interact/keyed-command table "r" [] true)))
      (is (nil? (interact/keyed-command table "x" [] false))))
    (testing "a chord, wherever the focus is — but one that holds only Shift not while typing"
      (is (= "home" (interact/keyed-command table "h" ["cmd" "shift"] true)))
      (is (= "find" (interact/keyed-command table "f" ["ctrl"] true)))
      (is (= "help" (interact/keyed-command table "h" ["shift"] false)))
      (is (nil? (interact/keyed-command table "h" ["shift"] true)))
      (is (nil? (interact/keyed-command table "h" ["cmd"] false)) "not the chord with fewer modifiers")
      (is (nil? (interact/keyed-command table "r" ["cmd"] false)) "a bare key is not a chord's"))))

(deftest a-key-that-types-nothing-is-named
  ;; facts#cfa487f0: Home, End, Page Up and Page Down page through what is read: a
  ;; command's :key names the key as KeyboardEvent.key does
  (let [table {"commands" {"scroll-page-down" {"key" "PageDown" "args" [] "do" [["scroll" "page-down"]]}
                           "scroll-top"       {"key" "Home"}
                           "refresh"          {"key" "r"}
                           "home"             {"keys" "cmd+shift+h"}
                           "insert"           {"key" "Insert"}}}]
    (is (= "scroll-page-down" (interact/keyed-command table "PageDown" [] false)))
    (is (nil? (interact/keyed-command table "PageDown" [] true)) "a key pressed in a field is the field's")
    (is (nil? (interact/keyed-command table "Insert" [] false)) "a key the framework does not name binds nothing")
    (is (= {"PageDown" "scroll-page-down" "Home" "scroll-top" "r" "refresh"} (interact/bare-keys table))
        "every bare key at once, as a native port's key monitor reads them; never a chord")
    (is (= "⇟" (interact/key-label {"key" "PageDown"} true)) "in Apple's signs")
    (is (= "PageDown" (interact/key-label {"key" "PageDown"} false)))
    (testing "the check takes a named key, and refuses another name"
      (let [doc (fn [k] {:ui/title "K" :ui/commands {:c {:doc "c" :args [] :do [[:scroll "top"]] :key k}}
                         :ui/layout [:stack]})
            key-problems (fn [k] (filter #(= :key (last (:path %))) (ui/check (doc k) nil)))]
        (is (empty? (key-problems "End")))
        (is (empty? (key-problems "e")))
        (is (seq (key-problems "Insert")))))))

(deftest the-designers-working-copy-is-relations-and-its-panes-are-drawn-from-them
  ;; ticket:7d1e1dc7: what POST /api/ui-draft answers, said as rows, and the outline and
  ;; the palette as pure functions of those rows (the designer's followers)
  (let [doc   {:ui/title "t" :ui/state {:who nil}
               :ui/sources {:people {:query '[:find ?p :where [?p :person/name]]}}
               :ui/layout [:stack [:heading {:title "People & <others>"}] [:row [:text "one"] [:list {:source :people}]]]}
        draft {"outline"  (ui/outline doc {})
               "problems" [{"path" [":ui/layout" ":nope"] "message" "no such component"}]
               "sources"  [{"name" "people" "query" "[:find ?p]" "inputs" ""}]
               "slots"    {"who" "nil"} "slot-types" {"who" "person"}}
        vocab [{"tag" ":stack" "kind" ":container" "doc" "one under another"}
               {"tag" ":text" "kind" ":text" "doc" "words"}
               {"tag" ":clock" "kind" ":island" "doc" "the \"time\""}
               {"tag" ":person-card" "kind" ":composite" "doc" "a card" "presents" ":person"}]
        rel   (designing/relations draft vocab [1 0])]
    (testing "the relations, each with the columns it says"
      (is (= #{:outline :components :problems :sources :slots :keys :types :node :fields :text :dug :attributes}
             (set (keys rel)) (set (keys designing/columns))))
      (is (= [:slots :node :dug :text] (take-last 4 designing/published)) "what a follower reads is published before what it follows")
      (is (every? (fn [[k rows]] (every? #(= (count (designing/columns k)) (count %)) rows)) rel))
      (is (= [["" false] ["0" false] ["1" false] ["1,0" true] ["1,1" false]]
             (mapv (juxt first last) (:outline rel)))
          "the layout's nodes, each before what it holds; the one selected marked")
      (is (= ["People & <others>" "one" ":people"] (remove str/blank? (map #(nth % 2) (:outline rel)))))
      (is (= [["stack" "container" "one under another"] ["text" "text" "words"] ["clock" "island" "the \"time\""]]
             (:components rel))
          "a view of a type is no component to place")
      (is (= [[":ui/layout :nope" "no such component"]] (:problems rel)))
      (is (= [["people" "[:find ?p]" ""]] (:sources rel)))
      (is (= [["who" "nil" "person" false nil]] (:slots rel)))
      (is (= [["who" "nil" "person" false "p:1"]] (:slots (designing/relations draft vocab nil {"who" "p:1"}))) "the object it is drawn on")
      (is (= [["entity"] ["person"]] (:types (designing/relations (assoc draft "table" {"types" {"person" ["entity"]}}) vocab nil))))
      (is (= [["commands" ""] ["translators" ""] ["types" ""]] (:keys rel)) "the interaction's parts, none written")
      (is (= "designer/outline" (designing/source :outline))))
    (testing "the outline: a tree, each row a gadget that selects its node; all but the root can be dragged"
      (let [html (designing/outline-html (:outline rel))]
        (is (str/starts-with? html (str "<ul class=\"ud-tree\"><li><div class=\"ud-row\" data-select=\"\""
                                        " data-command=\"[&quot;design-select&quot;,&quot;&quot;]\"><code>")))
        (is (str/includes? html (str "<li><div class=\"ud-row ud-selected\" data-select=\"1,0\""
                                     " data-command=\"[&quot;design-select&quot;,&quot;1,0&quot;]\" draggable=\"true\">")))
        (is (str/includes? html "<span>People &amp; &lt;others&gt;</span>"))
        (is (= 3 (count (re-seq #"<ul" html))) "the root's list, the stack's, the row's")
        (is (= (count (re-seq #"<ul" html)) (count (re-seq #"</ul>" html))))
        (is (= 5 (count (re-seq #"<li>" html)) (count (re-seq #"</li>" html))))
        (is (= "<p class=\"g-empty\">no layout</p>" (designing/outline-html [])))))
    (testing "the palette: by kind, each kind folding, each component a gadget that places it"
      (let [html (designing/palette-html (:components rel))]
        (is (= ["container" "text" "island"] (mapv second (re-seq #"<summary class=\"ud-kind mono\">(\w+) <span>1</span>" html))))
        (is (str/includes? html "<details class=\"ud-kinds\" open><summary class=\"ud-kind mono\">container"))
        (is (str/includes? html "<details class=\"ud-kinds\"><summary class=\"ud-kind mono\">island"))
        (is (str/includes? html (str "<button class=\"ud-comp\" draggable=\"true\" data-add=\"clock\""
                                     " data-command=\"[&quot;design-add&quot;,&quot;clock&quot;]\""
                                     " title=\"the &quot;time&quot;\">clock</button>")))))
    (testing "the panes drawn from the relations (ticket:a35ff427)"
      (is (= (str "<p class=\"g-empty\">Click a component on the canvas or in the outline. A palette click adds one.</p>"
                  "<h4>Problems</h4><ul class=\"ud-problems\"><li><code>:ui/layout :nope</code> — no such component</li></ul>")
             (designing/problems-html (:problems rel))))
      (is (= "<p class=\"g-empty\">Click a component on the canvas or in the outline. A palette click adds one.</p>"
             (designing/problems-html [])))
      (let [shown (designing/sources-html (:sources rel) "people")
            none  (designing/sources-html (:sources rel) nil)]
        (is (str/starts-with? shown (str "<div class=\"ud-list\"><button data-source=\"people\" data-command=\"[&quot;design-source&quot;,&quot;people&quot;]\" class=\"active\">people</button>"
                                         "<button data-source=\"\" data-command=\"[&quot;design-source&quot;,&quot;&quot;]\">＋ new</button></div>")))
        (is (str/includes? shown "<input id=\"ud-src-name\" data-live=\"name\" value=\"people\" readonly placeholder=\"works\" />"))
        (is (str/includes? shown ">[:find ?p]</textarea>"))
        (is (str/includes? shown " class=\"ud-primary\">Apply</button>"))
        (is (str/includes? shown "class=\"ud-danger\">remove</button>"))
        (is (str/includes? none "<input id=\"ud-src-name\" data-live=\"name\" value=\"\" placeholder=\"works\" />") "no source shown: a new one")
        (is (str/includes? none " class=\"ud-primary\">Add</button>"))
        (is (not (str/includes? none "remove</button>"))))
      (let [html (designing/state-html (:slots (designing/relations draft vocab nil {"who" "p:1"})) (:keys rel) ["entity" "person"])]
        (is (str/includes? html (str "<div class=\"ud-slot\"><code>who</code><input data-slot-value=\"who\" data-value-command=\"[&quot;design-slot-value&quot;,&quot;who&quot;]\""
                                     " value=\"nil\" placeholder=\"starts empty — or an object's id, or a value\" />")))
        (is (str/includes? html "<option value=\"\">holds anything</option><option value=\"entity\">entity</option><option value=\"person\" selected>person</option></select>"))
        (is (str/includes? html "drawn here on <code>p:1</code>, the object it was opened on") "drawn on another object than it keeps")
        (is (str/includes? html "<textarea data-key=\"types\" data-value-command=\"[&quot;design-key&quot;,&quot;types&quot;]\" rows=\"2\" spellcheck=\"false\"></textarea>")))
      (let [view (designing/slots-html [["object" "\"p:1\"" "person" true "p:1"]] [])]
        (is (str/includes? view "<code>object</code><input data-slot-value=\"object\"") "a view's object")
        (is (str/includes? view "<span class=\"ud-doc\">person</span>") "holds what the view presents: no choice")
        (is (not (str/includes? view "<select")))
        (is (not (str/includes? view "drawn here on")) "drawn on the object it keeps")))
    (testing "the working copy as a component, and a follower of each relation, drawn on a server as in the browser (ticket:a35ff427)"
      (let [doc  {:ui/title "chrome"
                  :ui/sources (into {} (for [r [:outline :components :problems :sources :slots :keys :types :kinds]]
                                         [r {:from :designer :relation r}]))
                  :ui/layout [:stack [:working-copy {:as :designer}]
                              [:design-outline {:source :outline :id "ud-outline"}]
                              [:design-palette {:source :components :id "ud-palette"}]
                              [:design-problems {:source :problems}]
                              [:design-sources {:source :sources :shown "people"}]
                              [:design-slots {:source :slots :types :types}]
                              [:design-keys {:source :keys}]
                              [:table {:source :kinds}]]}
            html (:html (ui/render {:db db :schema {}} doc {}))]
        (is (empty? (ui/check doc {})))
        (is (str/includes? html "data-behaviour=\"working-copy\" data-live=\"designer/outline\""))
        (is (str/includes? html (designing/follower-html {:id "ud-outline" :live "designer/outline" :kind "design-outline"} designing/outline-html []))
            "the outline's hook, as the designer writes it")
        (is (str/includes? html "<div id=\"ud-outline\" data-follows=\"designer/outline\" data-rows=\"design-outline\"></div>"))
        (is (str/includes? html "<div id=\"ud-palette\" data-follows=\"designer/components\" data-rows=\"design-palette\"></div>"))
        (is (str/includes? html "<div data-follows=\"designer/sources\" data-rows=\"design-sources\" data-shown=\"people\"></div>"))
        (is (str/includes? html "<div data-follows=\"designer/slots\" data-rows=\"design-slots\" data-types=\"designer/types\"></div>"))
        (is (str/includes? html ">container<") "the kinds, in the palette's order")
        (is (= {"follows" "designer/keys" "rows" "design-keys"}
               (->> (tree-seq coll? seq (get (ui/panes {:db db :schema {}} doc {}) "root"))
                    (filter #(and (map? %) (= "design-keys" (get % "tag"))))
                    first
                    (#(select-keys % ["follows" "rows"])))))))
    (testing "the last three panes from relations (ticket:100782d4): the node selected and its fields, what was dug, the text"
      (let [vocab (conj vocab {"tag" ":heading" "kind" ":text" "doc" "a heading"
                               "props" [{"name" ":title" "doc" "what it says" "required" true}
                                        {"name" ":id" "doc" "an id" "common" true}]})
            draft (assoc draft "fields" {"0" {"title" "<input id=\"ud-prop-title\" />" "id" "<input id=\"ud-prop-id\" />"}}
                               "editors" {})
            rel   (designing/relations draft vocab [0] nil {:source "{:ui/title \"t\"}"
                                                             :dig {:root "p:1" :root-title "Ada" :root-type "person"
                                                                   :steps [{"attr" ":person/born" "dir" "out" "title" "1815" "ref" "y"}]
                                                                   :data {"types" ["person"]
                                                                          "out" [{"attr" ":person/name" "doc" "a name" "count" 3 "values" ["Ada" {"ref" "p:2" "title" "Byron"}]}]
                                                                          "in" []}}})]
        (is (= [["0" "heading" "text" "a heading" ""]] (:node rel)))
        (is (= [["title" false true "<input id=\"ud-prop-title\" />"] ["id" true false "<input id=\"ud-prop-id\" />"]] (:fields rel)))
        (is (= [["{:ui/title \"t\"}"]] (:text rel)))
        (is (= [["p:1" "Ada" "person" ["person"] [[":person/born" "out" "1815"]] nil true]] (:dug rel)))
        (is (= [["out" ":person/name" "a name" 3 ["Ada" ["p:2" "Byron"]]]] (:attributes rel)))
        (is (= [[] []] ((juxt :node :fields) (designing/relations draft vocab nil))) "nothing selected")
        (let [html (designing/node-html (first (:node rel)) (:fields rel))]
          (is (str/starts-with? html "<h4><code>heading</code> <span class=\"mono ud-doc\">text</span></h4><p class=\"ud-doc\">a heading</p><label for=\"ud-text\">"))
          (is (str/includes? html "<details class=\"ud-common\"><summary>id and class</summary><input id=\"ud-prop-id\" /></details>"))
          (is (str/includes? html "<button data-out data-command=\"[&quot;design-move-out&quot;]\" disabled title=\"Move out of its container\">"))
          (is (str/includes? html "<button data-move=\"-1\" data-command=\"[&quot;design-move&quot;,-1]\" title=\"Move earlier\">")))
        (let [html (designing/dig-html (:dug rel) (:attributes rel) [["object" "\"p:1\"" "person" true nil]])]
          (is (str/includes? html "value=\"p:1\" /><datalist id=\"ud-dig-refs\"><option value=\"p:1\">object</option></datalist>"))
          (is (str/includes? html "<button class=\"ud-dig-go\" data-dig-go=\"p:2\" data-command=\"[&quot;design-dig-into&quot;,&quot;p:2&quot;,&quot;:person/name&quot;,&quot;out&quot;]\" data-dig-attr=\":person/name\" data-dig-dir=\"out\" title=\"dig into p:2\">Byron</button>"))
          (is (str/includes? html " <span class=\"ud-doc\">3</span>") "more values than shown")
          (is (str/includes? html "＋ this</button>") "the slot that holds where it began")
          (is (str/includes? html " → <code>:person/born</code> <button data-dig-back=\"1\""))
          (is (not (str/includes? html "Points at it"))))
        (is (str/includes? (designing/dig-html [[nil nil nil [] [] nil false]] [] []) "<datalist id=\"ud-dig-refs\"></datalist>") "nothing dug: the box to begin")
        (is (= (str "<textarea id=\"ud-edn\" data-live=\"document\" rows=\"28\" spellcheck=\"false\">{:ui/title &quot;t&quot;}</textarea>"
                    "<div class=\"ud-actions\"><button data-edn-apply data-accept-command=\"[&quot;design-edn-apply&quot;]\" class=\"ud-primary\">Apply</button></div>")
               (designing/edn-html (:text rel))))))
    (testing "the designer's frame is the framework's document `designer` (ticket:100782d4): drawn from the state the designer holds, each pane following its relation on the pane itself"
      (let [doc  (ui/parse (get (builtin/documents) "designer"))
            draw (fn [state] (:html (ui/render {:db db :schema {}} doc {:state state})))
            html (draw {:name "zz" :status "saved" :models {"models" [{"id" "a" "label" "A"} {"id" "b" "available" false}] "default" "a"}
                        :can-ask true :pane "node" :selected ""})]
        (is (empty? (ui/check doc {})))
        (is (true? (:ui/internal doc)))
        (is (ui/browser-only? doc {}) "a part of a browser tool: no port is given it")
        (is (not-any? #(ui/browser-only? (ui/parse %) {}) (vals (dissoc (builtin/documents) "designer")))
            "the framework's other documents are drawn natively")
        (is (str/includes? html "<div class=\"ud\" data-behaviour=\"working-copy\" data-live=\"designer/outline\"><div id=\"ud-proposal\"")
            "no head line: what is designed, how it stands and the request to a model are the toolbar's (facts#f8d3f2e8)")
        (is (not (str/includes? html "ud-ask")))
        (is (str/includes? html "<div id=\"ud-proposal\" class=\"ud-proposal\" hidden></div><div class=\"ud-body\"><aside class=\"ud-left\"><h3>Outline</h3><div id=\"ud-outline\" data-follows=\"designer/outline\" data-rows=\"design-outline\"></div><h3>Components</h3>"))
        (is (str/includes? html "<section class=\"ud-canvas\"><div id=\"ud-canvas\" class=\"ud-designing\"></div></section>"))
        (is (str/includes? html "<button data-pane=\"node\" data-command=\"[&quot;design-pane&quot;,&quot;node&quot;]\" class=\"active\">Component</button>"))
        (is (str/includes? html "<div id=\"ud-pane\" data-follows=\"designer/node\" data-rows=\"design-node\" data-fields=\"designer/fields\"></div>"))
        (let [html (draw {:pane "sources" :shown "people" :left false :right false :prompt-first true :trying true :status "1 problem" :bad true
                          :proposal {"commands" [["set-title" "X"]] "model" "m"} :asking true})]
          (is (str/includes? html "<div class=\"ud ud-prompt-first ud-no-left ud-no-right\""))
          (is (str/includes? html "<li>[&quot;set-title&quot;,&quot;X&quot;]</li>"))
          (is (str/includes? html "<div id=\"ud-canvas\" class=\"ud-proposed\">") "tried: no longer a picture")
          (is (str/includes? html "<div id=\"ud-pane\" data-follows=\"designer/sources\" data-rows=\"design-sources\" data-shown=\"people\"></div>")))
        (is (= {"follows" "designer/problems" "rows" "design-problems"} (designing/pane-follows "node" false nil #(str "designer/" (name %)))))
        (is (= {"follows" "designer/text" "rows" "design-edn"} (designing/pane-follows "edn" true nil #(str "designer/" (name %)))))))
    (testing "a follower drawn from rows: what the function draws, in its hook"
      (is (= (str "<div data-follows=\"designer/problems\" data-rows=\"design-problems\">" (designing/problems-html (:problems rel)) "</div>")
             (designing/follower-html {:live "designer/problems" :kind "design-problems"} designing/problems-html (:problems rel)))))
    (testing "a property's row (ticket:b1b723be): the pane's labelled row as it was drawn in the browser, the control holding the value under the :edit's live name in place of a command of its own"
      (is (= (str "<label for=\"ud-prop-title\"><code>title</code> * <span class=\"ud-doc\">a caption &amp; more</span></label>"
                  "<input id=\"ud-prop-title\" data-prop=\"title\" data-live=\"p/value\" type=\"text\" value=\"x &lt;y&gt;\" placeholder=\"\" />")
             (designing/property-html {:name "title" :doc "a caption & more" :required true :input "text" :value "x <y>" :live "p/value"})))
      (is (str/includes? (designing/property-html {:name "n" :input "number" :value "3"}) "type=\"number\" value=\"3\" placeholder=\"\" />"))
      (is (str/includes? (designing/property-html {:name "fill" :input "edn"}) "type=\"text\" value=\"\" placeholder=\"EDN\" />"))
      (is (= (str "<label for=\"ud-prop-view\"><code>view</code> <span class=\"ud-doc\"></span></label>"
                  "<select id=\"ud-prop-view\" data-prop=\"view\" data-live=\"v/value\"><option value=\"\">— the first of its type&#39;s —</option>"
                  "<option value=\"a\">a · person</option><option value=\"b\" selected>b · person</option></select>"
                  "<span class=\"ud-doc\">views of person, the type of its slot</span>")
             (designing/property-html {:name "view" :input "menu" :blank "— the first of its type's —" :chosen "b"
                                       :options [["a" "a · person"] ["b" "b · person"]] :note "views of person, the type of its slot"
                                       :live "v/value"})))
      (let [doc {:ui/title "t" :ui/commands {:put {:doc "put" :args [[:p :any] [:v :any]] :do [[:assign :p :v]]}}
                 :ui/layout [:edit {:command [:put "source"]}
                             [:property-field {:as :property-source :name "source" :input "menu" :blank "—"
                                               :options [["people" "people"]] :chosen "people"}]]}]
        (is (empty? (ui/check doc {})))
        (is (str/includes? (:html (ui/render {:db db :schema {}} doc {}))
                           (str "<div class=\"ui-root\"><label for=\"ud-prop-source\"><code>source</code> <span class=\"ud-doc\"></span></label>"
                                "<select id=\"ud-prop-source\" data-prop=\"source\" data-edit-live=\"property-source/value\""
                                " data-edit-command=\"[&quot;put&quot;,&quot;source&quot;]\" data-live=\"property-source/value\"><option value=\"\">—</option>"
                                "<option value=\"people\" selected>people</option></select></div>")))))))

(deftest a-toolbar-of-the-commands-in-force
  (adapt!)
  (let [doc   (ui/parse (str "{:ui/state {:picked nil}"
                             " :ui/sources {:in-force {:from :commands :relation :toolbar}}"
                             " :ui/commands {:tidy {:doc \"Tidy the picked away\" :args [] :keys \"cmd+shift+t\" :do [[:clear :picked]]"
                             "                      :toolbar \"desk\" :label \"Put Away\" :short-label \"Tidy\" :symbol \"tray\" :order 20}"
                             "               :sweep {:doc \"Sweep up\" :args [] :do [[:clear :picked]] :ops [\"edit\"]"
                             "                       :toolbar \"desk\" :label \"Sweep\" :symbol \"wind\" :order 10}"
                             "               :ask-it {:doc \"Ask\" :args [] :do [[:clear :picked]] :toolbar \"ask\" :symbol \"bubble\""
                             "                        :when {:query [:find ?p . :where [?p :person/id]] :enabled-by \"Add a person.\"}}"
                             "               :quiet {:doc \"Names no group\" :args [] :do [[:clear :picked]]}}"
                             " :ui/layout [:stack [:commands {:as :commands}] [:toolbar {:source :in-force :without [\"ask\"] :id \"bar\"}]]}"))
        lib   {:person-wave {:presents :person :props {:object {:type :object}}
                             :commands {:wave {:doc "Wave at them" :args [[:who :entity]] :do [[:describe :who]]}}
                             :layout [:stack]}}
        table (ui/table doc db lib)
        rows  (toolbar/rows table)
        names (fn [rows] (mapv first rows))]
    (is (empty? (ui/check doc lib)))
    (testing "what a bar holds is found in the table: the commands that name a group, by group then order, the frame's own last"
      (is (= ["ask-it" "sweep" "tidy" "command-palette"] (names rows)))
      (is (= ["tidy" "desk" "Tidy" "Tidy the picked away (⇧⌘T, or Ctrl+Shift+T)" "tray" false "⇧⌘T" "Ctrl+Shift+T" "button" "" false nil]
             (first (filter #(= "tidy" (first %)) rows)))
          "its short label, what it does and its chord both ways, its symbol; its key as each keyboard writes it (ticket:2fd723d8)")
      (is (= ["" ""] (subvec (first (filter #(= "sweep" (first %)) rows)) 6 8)) "no key: none said")
      (is (= (count toolbar/columns) (count (first rows))))
      (is (true? (nth (first (filter #(= "sweep" (first %)) rows)) 5)) "operations it needs: gated")
      (is (true? (nth (first (filter #(= "ask-it" (first %)) rows)) 5)) "a :when: gated")
      (is (= ["Commands" "Run a command by name (⇧⌘P, or Ctrl+Shift+P)"]
             (subvec (last rows) 2 4))))
    (testing "a view's own command takes no place in it — the test the palette leaves it out by"
      (let [t (assoc-in table ["commands" "person-wave.wave" "toolbar"] "desk")]
        (is (interact/of-view? (get-in t ["commands" "person-wave.wave"])))
        (is (= (names rows) (names (toolbar/rows t))))))
    (testing "a bar leaves out the groups its frame has another control for"
      (is (= ["sweep" "tidy" "command-palette"] (names (toolbar/kept rows ["ask"]))))
      (is (= rows (toolbar/kept rows nil)))
      (is (= ["sweep" "tidy"] (names (toolbar/kept rows nil ["desk"])))
          "and a bar in parts holds, in each, only the groups that part names (ticket:d58a77ee)")
      (is (= ["command-palette"] (names (toolbar/kept rows ["desk"] ["desk" "primary"])))))
    (testing "the items of a group are in one box, in the rows' order, for a stylesheet to set groups apart (ticket:d58a77ee)"
      (let [html (toolbar/items-html (toolbar/kept rows ["ask"]))]
        (is (= ["desk" "primary"] (mapv second (re-seq #"<span class=\"ui-toolbar-group\" role=\"group\" data-group=\"([^\"]*)\">" html))))
        (is (= 2 (count (re-seq #"</span>" html))))))
    (testing "a bar whose items keep their places: none says data-when-command or comes hidden — the command loop disables it"
      (let [html (toolbar/follower-html rows {"only" "desk" "idle" "disabled"})]
        (is (str/includes? html "data-key=\"sweep\" data-group=\"desk\" data-symbol=\"wind\" title=\"Sweep up\" data-command="))
        (is (not (str/includes? html "hidden")))
        (is (not (str/includes? html "data-when-command")))
        (is (not (str/includes? html "command-palette")))
        (is (= (toolbar/items-html (toolbar/kept rows ["ask"])) (toolbar/follower-html rows {"without" "ask"})))))
    (testing "drawn: each a gadget keyed by its command, there only where the command is enabled; a gated one comes hidden"
      (let [html (:html (ui/render {:db db :schema {}} doc {:library lib}))
            bar  (subs html (str/index-of html "<div id=\"bar\""))]
        (is (str/includes? html "data-behaviour=\"commands\" data-live=\"commands/toolbar\""))
        (is (str/starts-with? bar (str "<div id=\"bar\" class=\"ui-toolbar\" role=\"toolbar\" aria-label=\"Commands\""
                                       " data-follows=\"commands/toolbar\" data-rows=\"toolbar\" data-without=\"ask\">")))
        (is (str/includes? bar (str "<button type=\"button\" class=\"ui-toolbar-item\" data-key=\"sweep\" data-group=\"desk\""
                                    " data-symbol=\"wind\" hidden data-when-command=\"sweep\" title=\"Sweep up\""
                                    " data-command=\"[&quot;sweep&quot;]\">Sweep</button>")))
        (is (str/includes? bar (str "data-key=\"tidy\" data-group=\"desk\" data-symbol=\"tray\" data-when-command=\"tidy\""
                                    " data-chord-apple=\"⇧⌘T\" data-chord=\"Ctrl+Shift+T\" title="))
            "an item is drawn with its command's key, as each keyboard writes it: a stylesheet shows the reader's (ticket:2fd723d8)")
        (is (not (str/includes? (subs bar (str/index-of bar "data-key=\"sweep\"") (str/index-of bar "data-key=\"tidy\"")) "data-chord"))
            "one whose command has no key says none")
        (is (not (str/includes? bar "ask-it")))
        (is (< (str/index-of bar "data-key=\"sweep\"") (str/index-of bar "data-key=\"tidy\"")
               (str/index-of bar "data-key=\"command-palette\"")))
        (is (= (toolbar/items-html (toolbar/kept rows ["ask"]))
               (subs bar (inc (str/index-of bar ">")) (str/index-of bar "</div>")))
            "what the server draws is what the browser draws again from the rows")))
    (testing "drawn for a session that is known, an item is shown or hidden as its command stands (ticket:1951dea3)"
      (let [bar  (fn [ops] (let [html (binding [ui/*operations* ops] (:html (ui/render {:db db :schema {}} doc {:library lib})))]
                             (subs html (str/index-of html "<div id=\"bar\""))))
            item (fn [bar command] (let [at (str/index-of bar (str "data-key=\"" command "\""))]
                                     (subs bar at (str/index-of bar ">" at))))]
        (is (str/includes? (item (bar nil) "sweep") " hidden ") "not known: a gated item comes hidden")
        (is (str/includes? (item (bar ["read"]) "sweep") " hidden ") "the session lacks the operation")
        (is (not (str/includes? (item (bar ["read" "edit"]) "sweep") " hidden")) "it holds it: the item arrives shown")
        (is (str/includes? (item (bar ["read" "edit"]) "sweep") " data-when-command=\"sweep\"")
            "and still says whose sake it is there for: the command loop hides it again where the command stops applying")
        (is (not (str/includes? (item (bar ["read"]) "tidy") " hidden")) "no condition: there for everyone")))
    (testing "the marks: hidden or shown as asked, left where nothing is said"
      (let [el (fn [attrs] (str "<p><button" attrs " data-when-command=\"go\" title=\"a hidden thing\">x</button></p>"))]
        (is (= (el "") (ui/shown-html (el " hidden") (constantly false))))
        (is (= (el " hidden") (ui/shown-html (el "") (constantly true))))
        (is (= (el " hidden") (ui/shown-html (el " hidden") (constantly true))))
        (is (= (el "") (ui/shown-html (el "") (constantly false))) "a value that says hidden is not the attribute")
        (is (= (el " hidden") (ui/shown-html (el " hidden") (constantly nil))))
        (is (= "go" (let [seen (atom nil)] (ui/shown-html (el "") #(do (reset! seen %) nil)) @seen)))
        (is (= "<b hidden>x</b>" (ui/shown-html "<b hidden>x</b>" (constantly false))) "not there for a command's sake: left")))
    (testing "a port draws no bar: its toolbar is its platform's, made of the table"
      (let [panes (ui/panes {:db db :schema {}} doc {:library lib})
            found (filter #(= "toolbar" (get % "tag")) (tree-seq coll? #(if (map? %) (vals %) %) panes))]
        (is (= 1 (count found)))
        (is (not (contains? (first found) "items")))))))

;; A command is a presentation type (facts#5b8629b5): presented in a view chosen by the
;; place it is shown in, and a command may name its own (facts#35c82424). The designer's
;; bar is drawn as its own bar was (facts#b8c91b0a), its head line in it (facts#f8d3f2e8).
(deftest a-command-is-presented-by-place
  (adapt!)
  (let [held  {"name" "view · ticket-card" "status" "saved" "bad" false "can-ask" true "asking" false
               "models" {"models" [{"id" "a" "label" "A"} {"id" "b" "available" false}] "default" "a"}}
        table {"commands" copy/commands}
        rows  (toolbar/rows table held)
        names (mapv first rows)
        html  (toolbar/items-html rows)
        item  (fn [command] (let [at (str/index-of html (str "data-key=\"" command "\""))
                                  from (str/last-index-of html "<" at)]
                              (subs html from (inc (str/index-of html ">" at)))))]
    (testing "the views a command names, by place; a place's own where it names none"
      (is (= "segment" (command-views/view-of (get copy/commands "designer-undo") "toolbar")))
      (is (= "button" (command-views/view-of (get copy/commands "designer-save") "toolbar")))
      (is (= "item" (command-views/view-of (get copy/commands "designer-save") "menu")))
      (is (= #{"designer-try" "designer-design" "designer-full" "designer-hide-outline" "designer-show-outline"
               "designer-hide-properties" "designer-show-properties"}
             (command-views/toggles table))))
    (testing "the designer's bar, in the order its own bar had: what is designed, the history, trying, the request, the sides, the work"
      (is (= ["designer-about" "designer-redo" "designer-undo"]
             [(first names) (nth names 2) (nth names 1)])
          "groups by their :group-order")
      (is (= ["designer-about" "designer-undo" "designer-redo" "designer-try" "designer-design" "design-ask" "designer-full"]
             (subvec names 0 7)))
      (is (= ["designer-save" "designer-close"] (subvec names (- (count names) 2)))))
    (testing "segments joined, by their short labels; toggles pressed or not, each there only where it applies"
      (is (str/includes? html (str "<span class=\"ui-toolbar-segments\"><button type=\"button\" class=\"ui-toolbar-item\" data-key=\"designer-undo\""
                                   " data-group=\"design-edits\" data-view=\"segment\" data-symbol=\"arrow.uturn.backward\" hidden data-when-command=\"designer-undo\"")))
      (is (str/includes? html ">↶</button><button") "undo by its arrow, redo beside it")
      (is (str/includes? (item "designer-design") "aria-pressed=\"true\""))
      (is (str/includes? (item "designer-try") "aria-pressed=\"false\""))
      (is (str/includes? html "data-symbol=\"sidebar.left\" aria-pressed=\"true\" hidden data-when-command=\"designer-hide-outline\""))
      (is (str/includes? html ">outline</button>")))
    (testing "the head line is the bar's: what is designed and how it stands, then the request to a model"
      (is (str/includes? html (str "<span class=\"ui-toolbar-item ud-about\" data-key=\"designer-about\" data-view=\"design-status\" role=\"status\">"
                                   "<strong class=\"ud-name\">view · ticket-card</strong><span id=\"ud-status\" class=\"mono\">saved</span></span>")))
      (is (str/includes? html "<form id=\"ud-ask\" class=\"ui-toolbar-item ud-ask\" data-key=\"design-ask\" data-view=\"design-ask\" data-submit-command=\"[&quot;design-ask&quot;]\">"))
      (is (str/includes? html "<select id=\"ud-model\" data-live=\"model\" aria-label=\"Model\"><option value=\"a\" selected>A</option></select><button class=\"ud-primary\">Ask</button>")
          "a model not available is not offered")
      (let [html (toolbar/items-html (toolbar/rows table (assoc held "can-ask" false "status" "1 problem" "bad" true)))]
        (is (str/includes? html "<span id=\"ud-status\" class=\"mono ud-bad\">1 problem</span>"))
        (is (str/includes? html "disabled title=\"this session may not ask a model (the 'ask' operation)\">Ask</button>")))
      (is (= {"name" "view · ticket-card" "status" "saved" "bad" false} (nth (first rows) 11))
          "a custom view's row says what it reads: the bar is drawn again when that changes"))
    (testing "what is hidden: a toggle that does not apply (its twin stands in its place) and what the session may not run; the rest drawn disabled (facts#80164612)"
      (let [off #{"designer-undo" "designer-save" "designer-design" "designer-show-outline"}]
        (is (= #{"designer-design" "designer-show-outline"}
               (interact/hidden {:table table} off (command-views/toggles table))))))
    (testing "a view no port draws by itself, and none registered: drawn as a button"
      (let [t {"commands" {"x" {"doc" "X" "args" [] "do" [] "toolbar" "g" "symbol" "s" "views" {"toolbar" "nobody-has-this"} "icon" "★"}}}]
        (is (str/includes? (toolbar/items-html (toolbar/rows t)) "title=\"X\" data-command=\"[&quot;x&quot;]\"><span class=\"ui-toolbar-icon\" aria-hidden=\"true\">★</span>X</button>"))))
    (testing "the menu's and the palette's views"
      (is (= {"command" "designer-save" "title" "Save" "view" "item" "symbol" "square.and.arrow.down"}
             (command-views/menu-item "designer-save" (get copy/commands "designer-save"))))
      (is (= (str "<button type=\"button\" class=\"ui-palette-item\" data-palette-command=\"go\" aria-selected=\"true\""
                  " data-command=\"[&quot;palette-run&quot;,{&quot;value&quot;:&quot;go&quot;}]\"><span class=\"ui-palette-doc\">Go</span>"
                  "<span class=\"ui-palette-name mono\">go</span><kbd class=\"ui-palette-key mono\">G</kbd></button>")
             (views/presentation-html :palette-row {"command" "go" "doc" "Go" "key" "G"} {:selected? true}))))
    (testing "a document's command says its views, icon and group's place, checked"
      (let [doc (fn [c] (ui/parse (str "{:ui/state {:picked nil} :ui/commands {:go " c "} :ui/layout [:stack]}")))]
        (is (empty? (ui/check (doc "{:doc \"Go\" :args [] :do [[:clear :picked]] :toolbar \"g\" :symbol \"s\" :views {:toolbar :icon :menu :plain} :icon \"→\" :group-order 5 :pressed false}") {})))
        (is (seq (ui/check (doc "{:doc \"Go\" :args [] :do [[:clear :picked]] :views {:window :icon}}") {})))
        (is (seq (ui/check (doc "{:doc \"Go\" :args [] :do [[:clear :picked]] :group-order \"5\"}") {})))))))

(deftest every-command-by-name
  (adapt!)
  (let [doc   (ui/parse (str "{:ui/state {:picked nil}"
                             " :ui/commands {:pick {:doc \"Pick them\" :args [[:who :person]] :key \"p\" :do [[:set :picked :who]]}"
                             "               :tidy {:doc \"Tidy the picked away\" :args [] :keys \"cmd+shift+t\" :label \"Put Away\" :do [[:clear :picked]]}"
                             "               :mine {:doc \"A gadget's own\" :unlisted true :args [] :do [[:clear :picked]]}}"
                             " :ui/layout [:stack]}"))
        lib   {:person-wave {:presents :person :props {:object {:type :object}}
                             :commands {:wave {:doc "Wave at them" :args [[:who :entity]] :do [[:describe :who]]}}
                             :layout [:stack]}}
        table (ui/table doc db lib)
        names (fn [entries] (mapv #(get % "command") entries))]
    (testing "given the interaction's env, a command that is not enabled is not offered"
      (let [t' (-> table (assoc-in ["commands" "pick" "tested"] true)
                   (assoc-in ["commands" "tidy" "ops"] ["edit"]))
            in (fn [env] (set (names (interact/palette (assoc env :table t') "" false))))]
        (is (not (contains? (in {:tested {}}) "pick")))
        (is (contains? (in {:tested {"commands" {"pick" true}}}) "pick"))
        (is (contains? (in {:tested {}}) "tidy") "nothing says what the session may do")
        (is (not (contains? (in {:tested {} :ops ["read"]}) "tidy")))
        (is (contains? (in {:tested {} :ops ["read" "edit"]}) "tidy"))
        (is (contains? (set (names (interact/palette t' "" false))) "pick") "the table alone: the whole list")))
    (testing "a command says whether it is offered by name; a view's own says whose it is"
      (is (empty? (ui/check doc)))
      (is (some #(= [:ui/commands :mine :unlisted] (:path %))
                (ui/check (assoc-in doc [:ui/commands :mine :unlisted] "no"))))
      (is (true? (get-in table ["commands" "mine" "unlisted"])))
      (is (= "person-wave" (get-in table ["commands" "person-wave.wave" "view"])))
      (is (interact/listed? (get-in table ["commands" "pick"])))
      (is (not (interact/listed? (get-in table ["commands" "mine"]))))
      (is (not (interact/listed? (get-in table ["commands" "person-wave.wave"])))))
    (testing "the palette lists the commands offered by name, by what they do; not a gadget's, not a view's, not itself"
      (let [all (interact/palette table)]
        (is (= (sort-by str/lower-case (map #(get % "doc") all)) (map #(get % "doc") all)))
        (is (every? (set (names all)) ["pick" "tidy" "open" "describe" "inspect" "show-home"]))
        (is (not-any? (set (names all)) ["mine" "person-wave.wave" "command-palette" "palette-run" "palette-filter"
                                         "set-slot" "sheet-accept" "accept-name" "sort-view"]))
        (is (= {"command" "pick" "doc" "Pick them" "key" "p" "args" [["who" "person"]]}
               (first (filter #(= "pick" (get % "command")) all))))))
    (testing "what is typed narrows it: every word, in the name, what it does or its label; what begins with it comes first"
      (is (= ["pick"] (names (interact/palette table "pick them"))))
      (is (= ["tidy"] (names (interact/palette table "put aw"))) "by its label")
      (is (= ["tidy"] (names (interact/palette table "AWAY tidy"))) "the words in any order, case ignored")
      (is (= [] (names (interact/palette table "no such thing"))))
      (is (= ["explore" "show-graph" "show-home" "show-page" "show-ui"] (sort (take 5 (names (interact/palette table "show")))))
          "the name begins with it: before those that only hold it")
      (is (= "inspect" (first (names (interact/palette table "ins")))))
      (is (some #{"describe"} (names (interact/palette table "fact")))))
    (testing "a binding reads in the platform's signs"
      (is (= "⇧⌘T" (interact/key-label {"keys" "cmd+shift+t"} true)))
      (is (= "Ctrl+Shift+T" (interact/key-label {"keys" "Shift+Cmd+T"} false)))
      (is (= "⌥⌘D" (interact/key-label {"keys" "cmd+opt+d"} true)))
      (is (= "Ctrl+Alt+D" (interact/key-label {"keys" "cmd+opt+d"} false)))
      (is (= "p" (interact/key-label {"key" "p"} true)))
      (is (nil? (interact/key-label {} true)))
      (is (= "⇧⌘T" (get (first (interact/palette table "tidy" true)) "key")))
      (is (= "Ctrl+Shift+T" (get (first (interact/palette table "tidy")) "key"))))
    (testing "the palette's own command is in every table, on a chord of its own"
      (is (= "command-palette" (interact/keyed-command table "p" ["cmd" "shift"] true)))
      (is (empty? (ui/check-global-table))))
    (testing "a command may be bound to several chords (ticket:c033c876): each runs it, the first is the one shown"
      (is (= ["cmd+shift+p" "cmd+/"] (get-in table ["commands" "command-palette" "keys"])))
      (is (= "command-palette" (interact/keyed-command table "/" ["cmd"] true))
          "the chord a browser that keeps cmd+shift+p for itself lets through")
      (is (nil? (interact/keyed-command table "/" [] false)) "not the bare key")
      (is (= ["cmd+shift+t" "cmd+opt+t"] (interact/chords {"keys" ["Shift+Cmd+T" "opt+cmd+t" "t"]})))
      (is (= ["cmd+shift+t"] (interact/chords {"keys" "Shift+Cmd+T"})))
      (is (= [] (interact/chords {})))
      (is (= "⇧⌘T" (interact/key-label {"keys" ["cmd+shift+t" "cmd+/"]} true)))
      (let [two (assoc-in doc [:ui/commands :tidy :keys] ["cmd+shift+t" "cmd+opt+t"])]
        (is (empty? (ui/check two)))
        (is (some #(= [:ui/commands :tidy :keys] (:path %))
                  (ui/check (assoc-in doc [:ui/commands :tidy :keys] ["cmd+shift+t" "t"]))))
        (is (some #(= [:ui/commands :tidy :keys] (:path %))
                  (ui/check (assoc-in doc [:ui/commands :tidy :keys] []))))
        (is (seq (ui/check (assoc-in two [:ui/commands :pick :keys] "cmd+opt+t")))
            "two commands on one chord, though it is the second of one of them")))
    (testing "the arrow keys' selection (ticket:c033c876): from none, down is the first and up the last; round the ends"
      (is (= 0 (interact/palette-step 3 nil 1)))
      (is (= 2 (interact/palette-step 3 nil -1)))
      (is (= 1 (interact/palette-step 3 0 1)))
      (is (= 0 (interact/palette-step 3 2 1)))
      (is (= 2 (interact/palette-step 3 0 -1)))
      (is (nil? (interact/palette-step 0 nil 1)))
      (is (not (interact/listed? (get-in table ["commands" "palette-move"])))))))

(deftest the-history-of-presentations
  (let [table {"root" "entity" "value-root" "value"
               "types" {"person" ["agent"] "agent" ["entity"] "work" ["entity"] "year" ["value"]}}
        ada   {:type "person" :object "ada" :eid 1}
        book  {"type" "work" "object" "book"}
        y1815 {:type "year" :object "1815" :value? true}
        h     (-> [] (interact/remember ada) (interact/remember book) (interact/remember y1815))]
    (testing "what was pointed at is kept, the newest first; an object pointed at again moves up, once"
      (is (= [y1815 book ada] h))
      (is (= [ada y1815 book] (interact/remember h {:type "person" :object "ada" :eid 1})))
      (is (= h (interact/remember h nil)))
      (is (= h (interact/remember h {:type "person" :object ""})))
      (is (= interact/history-limit
             (count (reduce interact/remember [] (for [i (range 100)] {:type "person" :object (str "p" i)})))))
      (is (= "p99" (:object (first (reduce interact/remember [] (for [i (range 100)] {:type "person" :object (str "p" i)})))))))
    (testing "an argument is offered the last of them that can be of its type"
      (is (= ada (interact/default-object table h "person")))
      (is (= ada (interact/default-object table h "agent")) "by a supertype")
      (is (= book (interact/default-object table h "entity")) "the newest that fits")
      (is (= book (interact/default-object table h "work")) "as the history holds it: JSON-shaped here")
      (is (= y1815 (interact/default-object table h "year")))
      (is (= y1815 (interact/default-object table h "value")))
      (is (nil? (interact/default-object table h "any")) "a value typed is not an object pointed at")
      (is (nil? (interact/default-object table h "place")))
      (is (nil? (interact/default-object table [] "person"))))
    (testing "a command asked for in a sheet is proposed, for each object it lacks, the last pointed at that fits"
      (let [specs [["who" "person"] ["what" "work"] ["when" "year"] ["note" "any"] ["where" "place"]]]
        (is (= {"who" "ada" "what" "book"} (interact/default-args table h specs []))
            "an entity only: a value is typed, and nothing is proposed where nothing fits")
        (is (= {"what" "book"} (interact/default-args table h specs ["grace"])) "not what it already has")
        (is (= {} (interact/default-args table [] specs [])))))))

(deftest a-querys-inputs-go-with-it-to-the-explorer
  (adapt!)
  (let [doc  {:ui/title "Q" :ui/state {:q nil :in nil} :ui/layout [:query {:slot :q :inputs :in}]}
        q    "=[:find ?n :in $ ?p :where [?p :person/name ?n]]"
        ada  (d/entid db [:person/id "ada"])
        draw (fn [state] (:html (ui/render {:db db :schema {}} doc {:state state})))
        pane (fn [state] (get (ui/panes {:db db :schema {}} doc {:state state}) "root"))]
    (is (empty? (ui/check doc nil)))
    (is (= [] (ui/query-inputs nil) (ui/query-inputs "=") (ui/query-inputs "=not a vector")))
    (is (= [42 "egg"] (ui/query-inputs "=[42 \"egg\"]")))
    (testing "the query is run with what the slot holds"
      (is (str/includes? (draw {:q q :in (str "=[" ada "]")}) ">Ada<"))
      (is (str/includes? (draw {:q q :in (str "=[" ada "]")}) (str "<span class=\"ui-chip-value mono\">[" ada "]</span>")))
      (is (= [["Ada"]] (get-in (pane {:q q :in (str "=[" ada "]")}) ["answer" "rows"])))
      (is (= (str "[" ada "]") (get (pane {:q q :in (str "=[" ada "]")}) "inputs"))))
    (testing "with none it is as it was"
      (is (not (str/includes? (draw {:q "=[:find ?n :where [_ :person/name ?n]]"}) "ui-query-in")))
      (is (nil? (get (pane {:q "=[:find ?n :where [_ :person/name ?n]]"}) "inputs"))))
    (testing "the framework's own application carries them in the address"
      (is (= "/ui/query?q=%3D%5B%3Afind+%3Fe%5D&in=%3D%5B42+%22egg%22%5D"
             ((:explorer-href co.fwoar.moldable.objects/adapter) "[:find ?e]" ["42" "egg"] "table")))
      (is (= "/ui/query?q=%3D%5B%3Afind+%3Fe%5D"
             ((:explorer-href co.fwoar.moldable.objects/adapter) "[:find ?e]" [] "table"))))))

(deftest a-query-offers-its-views-and-the-applications-examples
  (adapt!)
  (let [doc     {:ui/title "Q" :ui/state {:q nil :in nil :view nil :preset nil :open nil}
                 :ui/layout [:stack
                             [:query {:slot :q :inputs :in :views :view :preset :preset}]
                             [:details {:summary "more" :slot :open} [:text "folded"]]]}
        presets [{"name" "Names" "q" "[:find ?n :where [_ :person/name ?n]]"}
                 {"name" "Named" "q" "[:find ?n :in $ ?p :where [?p :person/name ?n]]" "inputs" ["ada"] "view" "tree"}]
        ada     (d/entid db [:person/id "ada"])
        draw    (fn [state & [given]] (:html (ui/render {:db db :schema {}} doc (merge {:state state} given))))
        pane    (fn [state] (get-in (ui/panes {:db db :schema {}} doc {:state state :query-presets (constantly presets)})
                                    ["root" "children" 0]))]
    (is (empty? (ui/check doc nil)))
    (testing "without the application's examples it is the query and its views"
      (let [html (draw {})]
        (is (not (str/includes? html "ui-query-presets")))
        (is (str/includes? html "<div class=\"ui-tabs ui-query-views\" role=\"tablist\"><button role=\"tab\" class=\"active\""))
        (is (not (str/includes? html "ui-query-out")) "nothing written, nothing run")))
    (testing "with them, the first is shown and run while nothing is chosen or written"
      (let [html (draw {} {:query-presets (constantly presets)})]
        (is (str/includes? html "<option value=\"Names\" selected>Names</option>"))
        (is (str/includes? html "data-value-command=\"[&quot;query-preset&quot;,&quot;preset&quot;,&quot;q&quot;,&quot;in&quot;,&quot;view&quot;]\""))
        (is (str/includes? html ">Ada<"))
        (is (str/includes? html "data-q=\"[:find ?n :where [_ :person/name ?n]]\" data-in=\"[]\" data-view=\"table\""))))
    (testing "the one chosen is the query, its inputs and its view, each until its own slot holds another"
      (let [html (draw {:preset "=Named"} {:query-presets (constantly presets)})]
        (is (str/includes? html "<option value=\"Named\" selected>"))
        (is (str/includes? html "<button role=\"tab\" class=\"active\" aria-selected=\"true\" data-command=\"[&quot;set-slot&quot;,&quot;view&quot;,&quot;=tree&quot;]\">tree</button>"))
        (is (str/includes? html "<span class=\"ui-chip-value mono\">[&quot;ada&quot;]</span>")))
      (is (str/includes? (draw {:preset "=Named" :view "=graph"} {:query-presets (constantly presets)})
                         "data-view=\"graph\"") "a view chosen")
      (is (str/includes? (draw {:preset "=Named" :in (str "=[" ada "]")} {:query-presets (constantly presets)})
                         (str "data-in=\"[" ada "]\"")) "inputs given"))
    (testing "an example chosen empties the query's own slots"
      (is (= [["assign" "preset" "name"] ["unassign" "query"] ["unassign" "inputs"] ["unassign" "view"]]
             (get-in (ui/table {}) ["commands" "query-preset" "do"]))))
    (testing "an example is a query to start from: its box holds it, and Run holds what was run — the text, its inputs, its view — in their own slots, the example no longer"
      (is (str/includes? (draw {:preset "=Named"} {:query-presets (constantly presets)})
                         "<textarea class=\"ui-query-text mono\" spellcheck=\"false\" rows=\"6\">[:find ?n :in $ ?p :where [?p :person/name ?n]]</textarea>"))
      (is (str/includes? (draw {:preset "=Named"} {:query-presets (constantly presets)})
                         "data-submit-command=\"[&quot;query-run&quot;,&quot;q&quot;,&quot;preset&quot;,&quot;in&quot;,&quot;view&quot;,&quot;=[\\&quot;ada\\&quot;]&quot;,&quot;=tree&quot;]\""))
      (is (= [["unassign" "preset"] ["assign" "inputs" "given"] ["assign" "view" "shown"] ["assign" "query" "text"]]
             (get-in (ui/table {}) ["commands" "query-run" "do"])))
      (is (str/includes? (draw {} {:query-presets (constantly presets)})
                         "data-submit-command=\"[&quot;query-run&quot;,&quot;q&quot;,&quot;preset&quot;,&quot;in&quot;,&quot;view&quot;,&quot;&quot;,&quot;&quot;]\"")
          "the first, shown while nothing is chosen, gives no view and no inputs it does not have")
      (let [edited {:q "=[:find ?n :where [_ :person/name ?n]]" :view "=tree"}]
        (is (str/includes? (draw edited {:query-presets (constantly presets)}) "<option value=\"Names\" selected>")
            "a query that is an example's as it was: the menu says which")
        (is (not (str/includes? (draw (assoc edited :q "=[:find ?p :where [?p :person/name]]") {:query-presets (constantly presets)})
                                " selected>"))
            "one edited is no example's")))
    (testing "a port is told the same"
      (let [p (pane {})]
        (is (= "Names" (get-in p ["presets" "value"])))
        (is (= ["table" "graph" "timeline" "tree"] (mapv #(get % "label") (get p "views"))))
        (is (= [["Ada"]] (take 1 (get-in p ["answer" "rows"]))))))
    (testing "a fold opens where its slot holds anything"
      (is (not (str/includes? (draw {}) "<details class=\"ui-details\" open>")))
      (is (str/includes? (draw {:open "=1"}) "<details class=\"ui-details\" open>")))))

(deftest controls-regions-and-inspectors-are-panes-too
  (adapt!)
  (let [library {:person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:heading {:level 3} "a person"]}}
        doc {:ui/title "Controls"
             :ui/state {:who "ada" :word nil :path "ada|grace"}
             :ui/sources {:people {:query '[:find ?p :where [?p :person/name]]}
                          :names  {:query '[:find ?n :where [_ :person/name ?n]]}}
             :ui/layout [:region {:name "aside"}
                         [:input {:slot :word :label "Look for" :placeholder "a word"}]
                         [:choose {:source :people :slot :who :label "Who"}]
                         [:choose {:source :names :slot :word}]
                         [:inspector {:slot :who :title "Who"}]
                         [:columns {:slot :path}]]}
        out (ui/panes {:db db :schema {}} doc {:library library})
        [input choose names inspector columns] (get-in out ["root" "children"])]
    (testing "a region's children are panes, and the tree names its regions"
      (is (= ["aside"] (get out "regions")))
      (is (not-any? #(contains? % "html") (get-in out ["root" "children"]))))
    (testing "a text field: a gadget, its value-changed callback the command what is typed is given to, as a plain value"
      (is (= {"slot" "word" "label" "Look for"} (select-keys input ["slot" "label"])))
      (is (= {"class" "text-field" "value" "" "value-changed" ["set-slot" "word"] "plain" true "lines" 1 "placeholder" "a word"}
             (get input "gadget"))))
    (testing ":code true marks code/query/ref inputs and fields while prose omits it"
      (let [out (ui/panes {:db db :schema {}}
                          {:ui/title "Inputs"
                           :ui/state {:q nil}
                           :ui/layout [:stack
                                       [:input {:slot :q :label "Query" :code true}]
                                       [:field {:as :code-field :label "Code" :code true}]
                                       [:field {:as :prose-field :label "Note"}]]}
                          {:library library})
            [query-in code-f prose-f] (get-in out ["root" "children"])]
        (is (true? (get-in query-in ["gadget" "code"])))
        (is (true? (get-in code-f ["gadget" "code"])))
        (is (not (contains? (get prose-f "gadget") "code")))))
    (testing "a menu: its options as the HTML offers them, and the one chosen"
      (is (= [{"value" "ada" "text" "Ada"} {"value" "grace" "text" "Grace"}]
             (filter #(#{"ada" "grace"} (get % "value")) (get-in choose ["gadget" "options"]))))
      (is (= {"class" "option-pane" "value" "ada" "value-changed" ["set-slot" "who"] "none" ""}
             (dissoc (get choose "gadget") "options")))
      (is (every? #(clojure.string/starts-with? (get % "value") ui/value-mark) (get-in names ["gadget" "options"]))
          "plain values are offered marked as values")
      (is (not (contains? (get names "gadget") "value"))))
    (testing "an inspector: the object as data, and each view that presents its type as a pane"
      (let [{:strs [ref type object views]} (get inspector "inspecting")]
        (is (= ["ada" "person" "Ada"] [ref type (get object "title")]))
        (is (= {"tag" "person-card" "title" "Card"} (select-keys (first (filter #(= "person-card" (get % "tag")) views)) ["tag" "title"])))
        (is (= {"tag" "heading" "text" ["a person"]}
               (select-keys (get-in (first (filter #(= "person-card" (get % "tag")) views)) ["pane"]) ["tag" "text"]))))
      (is (= {"class" "push-button" "label" "clear" "activate" ["clear-slot" "who"]} (get inspector "clear"))))
    (testing "columns: a pane per object on the path, each with the gadget that closes it"
      (is (= [["ada" ["clear-slot" "path"]] ["grace" ["set-slot" "path" "ada"]]]
             (map (juxt #(get % "ref") #(get-in % ["close" "activate"])) (get columns "panes")))))
    (testing "an empty slot says what the component says while empty"
      (let [out (ui/panes {:db db :schema {}} doc {:library library :state {:who nil :path nil}})
            [_ _ _ inspector columns] (get-in out ["root" "children"])]
        (is (= "nothing to inspect yet" (get inspector "empty")))
        (is (= [] (get columns "panes")))
        (is (json-ready? out))))))

(deftest a-tree-is-also-a-pane
  (adapt!)
  (let [doc  {:ui/title "Tree"
              :ui/sources {:kin {:query '[:find ?k ?p :where [?p :person/knows ?k]]}}
              :ui/layout [:tree {:source :kin :title "Who knows whom"}]}
        pane (get (ui/panes {:db db :schema {}} doc {}) "root")
        p    (fn [id title] {"eid" (d/entid db [:person/id id]) "type" "person" "title" title "object" id "ns" "person"})]
    (testing "its nodes as data, the roots those no row makes a child, as the browser's tree"
      (is (= "Who knows whom" (get pane "title")))
      (is (nil? (get pane "html")))
      (is (= [{"item" (p "ada" "Ada") "children" [{"item" (p "grace" "Grace")}]}] (get pane "nodes")))))
  (testing "a node met again on its way down is a leaf, marked"
    (let [a {"eid" 1 "title" "A"} b {"eid" 2 "title" "B"} c {"eid" 3 "title" "C"}]
      (is (= [{"item" c "children" [{"item" a "children" [{"item" b "children" [{"item" a "cycle" true}]}]}]}]
             (ui/tree-nodes [[a c] [b a] [a b]])))
      (is (= [] (ui/tree-nodes [["text" a]])) "a row with no entity in it is no edge"))))

(deftest a-graph-and-a-timeline-are-also-panes
  (adapt!)
  (let [doc  {:ui/title "Views"
              :ui/sources {:kin   {:query '[:find ?p ?k :where [?p :person/knows ?k]]}
                           :years {:query '[:find ?p ?y :where [?p :person/name ?n] [(count ?n) ?y]]}
                           :names {:query '[:find ?n :where [_ :person/name ?n]]}}
              :ui/layout [:stack
                          [:graph {:source :kin :title "Who knows whom"}]
                          [:timeline {:source :years}]
                          [:graph {:source :names}]]}
        [graph timeline bare] (get-in (ui/panes {:db db :schema {}} doc {}) ["root" "children"])
        p    (fn [id title] {"eid" (d/entid db [:person/id id]) "type" "person" "title" title "object" id "ns" "person"})]
    (testing "a graph: its nodes laid out, as presentations, and its edges by node index"
      (is (= "Who knows whom" (get graph "title")))
      (is (nil? (get graph "html")))
      (is (= [(p "ada" "Ada") (p "grace" "Grace")] (mapv #(get % "item") (get graph "nodes"))))
      (is (every? #(and (number? (get % "x")) (number? (get % "y")) (pos? (get % "r"))) (get graph "nodes")))
      (is (= [{"s" 0 "t" 1 "label" ""}] (get graph "edges")))
      (is (= 380 (get graph "height"))))
    (testing "a timeline: its bars by start, each with its span as text, and its ticks"
      (is (= [[(p "ada" "Ada") 3 3 "3"] [(p "grace" "Grace") 5 5 "5"]]
             (mapv (juxt #(get % "item") #(get % "start") #(get % "end") #(get % "span")) (get timeline "items"))))
      (is (seq (get timeline "ticks"))))
    (testing "rows that cannot be drawn so say why"
      (is (string? (get bare "problem"))))))

(deftest the-graphs-editors-and-a-query-are-also-panes
  (adapt!)
  (let [snapshot {:db db :schema {}}
        given    {:schema (fn [] {"editable" true
                                  "attributes" [{"ident" ":person/name" "kind" "value" "layer" "base" "doc" "a name" "own" true}
                                                {"ident" ":person/knows" "kind" "ref" "many" true "layer" "base" "doc" ""}]})
                  :facts  (fn [ref] {"ref" ref "exists" true "editable" true "attributes" [":person/name"]
                                     "facts" [{"attr" ":person/name" "value" "Ada" "json" "Ada"}
                                              {"attr" ":person/id" "value" "ada" "json" "ada" "fixed" true}]})}
        doc      {:ui/title "Editors" :ui/state {:q "[:find ?n :where [_ :person/name ?n]]"}
                  :ui/layout [:stack [:schema {}] [:facts-of {:object "ada"}] [:query {:slot :q}]]}
        [schema facts query] (get-in (ui/panes snapshot doc given) ["root" "children"])]
    (testing "the schema: its attributes as rows, one that can be taken away with its button, and its forms"
      (is (= [":person/name" "a value" "one" "" "base" "a name"] (get-in schema ["rows" 0 "cells"])))
      (is (= ["schema-remove" ":person/name"] (get-in schema ["rows" 0 "remove" "activate"])))
      (is (nil? (get-in schema ["rows" 1 "remove"])) "an attribute not its own is not taken away here")
      (let [{:strs [fields send]} (get-in schema ["forms" 0])]
        (is (= ["ident" "kind" "many" "unique" "doc"] (mapv #(get % "field") fields)))
        (is (= "form:schema-set/ident" (get-in fields [0 "live"])) "each field holds what it is given, named for its form")
        (is (= "toggle-button" (get-in fields [2 "class"])))
        (is (= ["schema-set"] (get send "activate")))
        (is (= {"field" "many" "live" "form:schema-set/many" "value" false "toggle" true} (get-in send ["form" 2]))
            "the button says what it sends: each field, where it is held, and what it holds to begin with")))
    (testing "an object's facts: each that can be retracted with its button (one that follows from others cannot), and the form that asserts another"
      (is (= "ada" (get facts "ref")))
      (is (= ["fact-retract" "ada" ":person/name" "Ada"] (get-in facts ["rows" 0 "remove" "activate"])))
      (is (nil? (get-in facts ["rows" 1 "remove"])))
      (is (= ["fact-assert" "ada"] (get-in facts ["forms" 0 "send" "activate"]))))
    (testing "a query: its box, run by putting its text in the slot, and the answer as a view's pane"
      (is (= ["query-run" "q" "q" "q" "q" "" ""] (get-in query ["gadget" "value-changed"]))
          "(the slots it is not given named as the query's, which is given the text last)")
      (is (= "table" (get-in query ["answer" "tag"])))
      (is (= #{["Ada"] ["Grace"]} (set (get-in query ["answer" "rows"])))))
    (testing "a query that cannot be run says why, where its answer would be"
      (let [bad (get-in (ui/panes snapshot doc (assoc given :state {:q "[:find"})) ["root" "children" 2 "answer"])]
        (is (str/starts-with? (get bad "error") "query error"))))))

(deftest a-document-is-also-a-pane-tree
  (adapt!)
  (let [doc {:ui/title "People"
             :ui/state {:who nil}
             :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}
                          :count  {:query '[:find (count ?p) . :where [?p :person/name]]}
                          :known  {:query '[:find ?k :in $ ?p :where [?p :person/knows ?k]]
                                   :inputs [[:state :who]]}}
             :ui/commands {:pick {:doc "Show whom they know" :args [[:who :person]] :do [[:set :who :who]]}}
             :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
             :ui/layout [:stack {}
                         [:heading {:level 3} "Who" "knows"]
                         [:row {:ratio [1 2]}
                          [:table {:source :people :title "People" :columns ["person" nil]}]
                          [:list {:source :known}]]
                         [:stat {:source :count :label "people"}]
                         [:value {:slot :who}]
                         [:button {:command [:pick] :label "Pick"}]
                         [:markdown {:text "some *text*"}]]}
        snapshot {:db db :schema {}}
        tree (fn [state] (ui/panes snapshot doc {:state state}))
        {:strs [root title problems table] :as out} (tree {:who "ada"})
        [heading row stat value button md] (get root "children")
        [tbl lst] (get row "children")]
    (testing "the frame: its title, state and command table, and no problems"
      (is (= "People" title))
      (is (empty? problems))
      (is (= {"who" "ada"} (get out "state")))
      (is (= (ui/table doc db) table) "the command table is the one the browser runs on"))
    (testing "every pane says what it is, and where it is in the document's own layout"
      (is (= ["stack" "container" []] (mapv root ["tag" "kind" "path"])))
      (is (= [1 0] (get tbl "path")))
      (is (= {"level" 3 "text" ["Who" "knows"]} (select-keys heading ["level" "text"])))
      (is (= {"ratio" [1 2] "align" "top"} (select-keys row ["ratio" "align"]))))
    (testing "a view's pane carries its source and its rows as data: an entity as a presentation"
      (is (= "people" (get-in tbl ["source" "name"])))
      (is (= ["person" "name"] (get tbl "columns")) "a column is headed as :columns says, else by what the query says it is (a short variable: the attribute it is the value of)")
      (is (= #{{"eid" (d/entid db [:person/id "ada"]) "type" "person" "title" "Ada" "object" "ada" "ns" "person"}}
             (set (filter #(= "ada" (get % "object")) (map first (get tbl "rows"))))))
      (is (= [{"item" {"eid" (d/entid db [:person/id "grace"]) "type" "person" "title" "Grace" "object" "grace" "ns" "person"}}]
             (get lst "items")))
      (is (= [{"slot" "who" "value" "ada" "title" "Ada"}] (get lst "slots")) "the slot the source reads, as a view's heading shows it")
      (is (= {"value" 2 "label" "people"} (select-keys stat ["value" "label"]))))
    (testing "controls: what a slot holds, as a presentation; a button's command"
      (is (= "ada" (get value "value")))
      (is (= "Ada" (get-in value ["presentation" "title"])))
      (is (= ["clear-slot" "who"] (get-in value ["clear" "activate"])))
      (is (= {"class" "push-button" "activate" ["pick"] "label" "Pick"} (get button "gadget"))))
    (testing "a source still waiting for its slot says so instead of rows"
      (let [lst (get-in (tree {}) ["root" "children" 1 "children" 1])]
        (is (= ["who"] (get lst "waiting")))
        (is (not (contains? lst "items")))))
    (testing "a piece of Markdown text is a document, as a page's is"
      (is (nil? (get md "html")))
      (is (= ["p" {} "some " ["em" {} "text"]] (nth (get md "doc") 2))))
    (testing "a page's Markdown is its document, as data a port draws: the tree, keyword-free"
      (let [doc  {:ui/title "t" :ui/state {:who "ada"} :ui/layout [:markdown {:object [:state :who]}]}
            text {"ada" "# Ada\n\nShe *wrote* [notes](https://example.org).\n\n- [x] 1843\n"}
            pane (get (ui/panes snapshot doc {:text text}) "root")
            [tag attrs & blocks] (get pane "doc")]
        (is (= "ada" (get pane "object")))
        (is (not (contains? pane "html")))
        (is (= "doc" tag))
        (is (map? attrs))
        (is (= [["h" {"id" "ada" "level" 1 "raw" " Ada"
                      "presentation" {"type" "heading" "object" "ada" "value" true "prose" true "title" "Ada"}} "Ada"]
                ["p" {} "She " ["em" {} "wrote"] " "
                 ["a" {"href" "https://example.org"
                       "presentation" {"type" "link" "object" "https://example.org" "value" true "title" "notes"}}
                  "notes"] "."]]
               (take 2 blocks))
            "each part a reader can act on carries what it presents")
        (is (= "ul" (first (nth blocks 2))))
        (is (= {"object" "ada" "waiting" true}
               (select-keys (get (ui/panes snapshot doc {:text {}}) "root") ["object" "waiting" "doc"]))
            "a page whose text is not at hand waits")))
    (testing "it is JSON-ready, and the same however often it is made"
      (is (json-ready? out))
      (is (= out (tree {:who "ada"})))
      (is (= out (clojure.data.json/read-str (clojure.data.json/write-str out)))))
    (testing "a document with problems has no root, only the problems"
      (let [bad (ui/panes snapshot {:ui/title "t" :ui/layout [:table {}]})]
        (is (nil? (get bad "root")))
        (is (seq (get bad "problems")))))))

(deftest output-record-uids-and-cache-keys
  (adapt!)
  (let [library {:card {:props   {:who {:type :object}}
                        :sources {:works {:query '[:find ?w :in $ ?p :where [?w :work/author ?p]]
                                          :inputs [[:prop :who]]}}
                        :layout  [:stack
                                  [:text "Header"]
                                  [:table {:source :works}]]}}
        doc     {:ui/title "Deps"
                 :ui/state {:a "ada" :b nil :q nil}
                 :ui/sources {:people  {:query '[:find ?p :where [?p :person/name]]}
                              :opt     {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                                        :inputs [[:optional [:state :b]]]}
                              :by-q    {:query [:state :q]}
                              :sections {:from :body :relation :sections}}
                 :ui/layout [:stack
                             [:heading "Fixed title"]
                             [:card {:who [:state :a]}]
                             [:list {:source :opt}]
                             [:table {:source :by-q}]
                             [:markdown {:as :body :object [:state :a]}]
                             [:list {:source :sections}]]}
        expanded (:ui/layout (:doc (ui/expand doc library)))
        [_ _ [heading card opt-list q-table md-body toc]] (ui/node-parts expanded)
        uids    (for [n (filter vector? (tree-seq vector? #(filter vector? (drop (if (map? (second %)) 2 1) %)) expanded))]
                  (ui/record-uid n))]
    (testing "every expanded node receives a unique record uid while keeping composite :ui/path"
      (is (= "root" (ui/record-uid expanded)))
      (is (every? some? uids))
      (is (= (count uids) (count (distinct uids))))
      (is (= [1] (:ui/path (meta card)))))
    (testing "dependencies capture :state slots across composites, :optional, :query [:state], and :from providers"
      (is (= #{} (:slots (ui/record-deps heading))))
      (is (= #{:a} (:slots (ui/record-deps card))))
      (is (= #{:b} (:slots (ui/record-deps opt-list))))
      (is (= #{:q} (:slots (ui/record-deps q-table))))
      (is (= #{:a} (:slots (ui/record-deps md-body))))
      (is (= #{:a} (:slots (ui/record-deps toc))) ":from consumer inherits provider slots")
      (is (= #{:a :b :q} (:slots (ui/record-deps expanded)))))
    (testing "cache-key stays stable across unrelated slot changes and invalidates on read slots or new snapshot"
      (let [env-a {:snapshot {:db db :built "t1"} :state {:a "ada" :b "x" :q nil} :design? false}
            env-b {:snapshot {:db db :built "t1"} :state {:a "ada" :b "y" :q "[:find]"} :design? false}
            db2   (d/db-with db [{:db/id -1 :person/id "new" :person/name "New"}])
            env-c {:snapshot {:db db2 :built "t2"} :state {:a "ada" :b "x" :q nil} :design? false}]
        (is (= (ui/cache-key env-a heading) (ui/cache-key env-b heading)))
        (is (= (ui/cache-key env-a card) (ui/cache-key env-b card)))
        (is (not= (ui/cache-key env-a opt-list) (ui/cache-key env-b opt-list)))
        (is (not= (ui/cache-key env-a card) (ui/cache-key env-c card)))
        (is (nil? (ui/cache-key (assoc env-a :design? true) card)))))))

(deftest a-slot-takes-an-object-typed-plainly
  ;; in the designer's State pane a person types an object's id as it is; EDN is read where it is written as EDN
  (let [doc  {:ui/title "T" :ui/layout [:stack]}
        slot (fn [text] (get-in (ui/edit doc nil ["set-slot" "s" text]) [:ui/state :s]))]
    (is (= "composer:mozart" (slot "composer:mozart")) "an id is the id, not a symbol nothing matches")
    (is (= "composer:mozart" (slot " composer:mozart ")))
    (is (= "composer:mozart" (slot "\"composer:mozart\"")) "in quotes it is the same string")
    (is (= "example-author" (slot "example-author")))
    (is (= 1815 (slot "1815")))
    (is (= true (slot "true")))
    (is (nil? (slot "nil")))
    (is (nil? (slot "")))
    (is (= :k (slot ":k")))
    (is (= [1 2] (slot "[1 2]")))
    (is (= "two words" (slot "two words")))
    (is (thrown? clojure.lang.ExceptionInfo (slot "[1 2")) "what is written as EDN and is not readable is still refused")))

(deftest the-route-table-is-read-on-the-server-too
  ;; one table, read both ways and on both sides: an address to its command, a command to its address
  (let [r     (fn [sym] @(requiring-resolve (symbol "co.fwoar.moldable.routes" (name sym))))
        table ((r 'compile-routes) [["/" "show-home"]
                                    ["/ui" "show-ui" {:name ""}]
                                    ["/ui/{name*}" "show-ui"]
                                    ["/about" "show-page" {:page "about-us" :history "replace"}]
                                    ["/ann:{id}" "show-annotation"]
                                    ["/{page*}" "show-page"]])]
    (is (= {:command "show-home" :params {}} ((r 'match) table "/")))
    (is (= {:command "show-ui" :params {"name" ""}} ((r 'match) table "/ui")))
    (is (= {:command "show-ui" :params {"name" "a/b"}} ((r 'match) table "/ui/a/b")) "{name*} is the rest of the path")
    (is (= {:command "show-page" :params {"page" "about-us"}} ((r 'match) table "/about")) "a row fixes an argument")
    (is (= {:command "show-annotation" :params {"id" "x"}} ((r 'match) table "/ann:x")))
    (is (= {:command "show-page" :params {"page" "source:a/b.txt"}} ((r 'match) table "/source:a/b.txt")))
    (is (nil? ((r 'match) ((r 'compile-routes) [["/" "show-home"]]) "/nowhere")))
    (is (= {:path "/ui/a/b%20c" :history nil} ((r 'path-for) table "show-ui" {"name" "a/b c"})))
    (is (= {:path "/about" :history "replace"} ((r 'path-for) table "show-page" {"page" "about-us"})))
    (is (= {:path "/source:x/y" :history nil} ((r 'path-for) table "show-page" {"page" "source:x/y"})) "a namespace's colon is left as it is")
    (testing "a screen with an address of its own is shown there, though a row that catches any name comes first (facts#65006850)"
      (let [rows  [["/" "show-home"]
                   ["/graph" "show-ui" {:name "graph"}]
                   ["/ui" "show-ui" {:name ""}]
                   ["/ui/{name*}" "show-ui"]
                   ["/m/ingest" "show-ui" {:name "ingest"}]
                   ["/m/tickets" "show-ui" {:name "tickets"}]
                   ["/{page*}" "show-page"]]
            t     ((r 'compile-routes) rows)]
        (is (= "/m/tickets" (:path ((r 'path-for) t "show-ui" {"name" "tickets"}))))
        (is (= "/ui/browse" (:path ((r 'path-for) t "show-ui" {"name" "browse"}))))
        (is (= "/ui" (:path ((r 'path-for) t "show-ui" {"name" ""}))))
        ;; both ways: every row's own address is the one its screen is shown at
        (doseq [addr ["/" "/graph" "/ui" "/ui/browse" "/m/ingest" "/m/tickets" "/index"]]
          (let [{:keys [command params]} ((r 'match) t addr)]
            (is (= addr (:path ((r 'path-for) t command params))) addr)))
        (testing "what is shown is called by the row of what the address runs, not by the pattern it fits (facts#71a7880d, facts#e641ca8b)"
          (is (= "route:tickets" ((r 'own) t "/ui/tickets")) "a typed or old /ui/tickets shows Tickets, and is called so")
          (is (= "route:ingest" ((r 'own) t "/ui/ingest")))
          (is (= "route:graph" ((r 'own) t "/ui/graph")))
          (is (= "route:tickets" ((r 'own) t "/m/tickets")))
          (is (nil? ((r 'own) t "/ui/browse")) "a UI with no address of its own")
          (is (= {:command "show-ui" :params {"name" "tickets"}} ((r 'match) t "/ui/tickets")) "and it runs what it always ran"))))
    (testing "a row is chosen by its specificity, not by where it is written: routedux's precedence (facts#e641ca8b)"
      ;; "/user/me/update", "/user/me", "/user/me/:view", "/user/:id/update", "/user/:id/:view" —
      ;; exact segments over parameters, left to right; the table written in the reverse order
      (let [t ((r 'compile-routes) [["/user/{id}/{view}" "id-view"]
                                    ["/user/{id}/update" "id-update"]
                                    ["/user/me/{view}" "me-view"]
                                    ["/user/me" "me"]
                                    ["/user/me/update" "me-update"]
                                    ["/{page*}" "page"]])]
        (is (= ["me-update" "me" "me-view" "id-update" "id-view" "page" "page"]
               (map #(:command ((r 'match) t %)) ["/user/me/update" "/user/me" "/user/me/x" "/user/7/update" "/user/7/x" "/user/7" "/elsewhere"])))
        (is (= {"id" "7" "view" "x"} (:params ((r 'match) t "/user/7/x"))))
        (is (= ["me-update" "me" "me-view" "id-update" "id-view" "page"]
               (map :command (sort-by #((r 'specificity) % :address []) (r 'compare-specificity) t)))
            "the table in precedence order")
        (is (= ["/" "/{a}" "/{a*}"]
               (map (comp #(apply str (map (fn [p] (if (string? p) p (str "{" (:param p) (when (:rest? p) "*") "}"))) %)) :parts)
                    (sort-by #((r 'specificity) % :address []) (r 'compare-specificity)
                             ((r 'compile-routes) [["/{a*}" "c"] ["/{a}" "c"] ["/" "c"]]))))
            "an exact segment over a parameter, a parameter over the rest of the path")
        (is (= "id-view" (:command ((r 'match) ((r 'compile-routes) [["/user/{id}/{view}" "id-view"] ["/user/{id}/{v*}" "id-rest"]]) "/user/7/x")))
            "a parameter over the rest of the path, wherever it is written")
        (is (= "first" (:command ((r 'match) ((r 'compile-routes) [["/a/{x}" "first"] ["/a/{y}" "second"]]) "/a/b")))
            "of rows equally specific, the first written")))
    (testing "building an address reads the same measure: the row that fixes an argument over one that catches it (routedux's pathForAction)"
      (let [t ((r 'compile-routes) [["/user/{id}" "load-user"] ["/user/me" "load-user" {:id "42"}]])]
        (is (= "/user/me" (:path ((r 'path-for) t "load-user" {"id" "42"}))) "the current user is at /user/me")
        (is (= "/user/7" (:path ((r 'path-for) t "load-user" {"id" "7"}))))
        (is (= {:command "load-user" :params {"id" "42"}} ((r 'match) t "/user/me")) "and /user/me reads back to it")
        (is (= "/user/7" (:path ((r 'path-for) ((r 'compile-routes) [["/{id*}" "load-user"] ["/user/{id}" "load-user"]]) "load-user" {"id" "7"})))
            "a parameter over the rest of the path")
        (is (= "/u/7/x" (:path ((r 'path-for) ((r 'compile-routes) [["/u/{id}" "show"] ["/u/{id}/{tab}" "show"]]) "show" {"id" "7" "tab" "x"})))
            "a row that carries every argument over one that drops one")))
    (is (= [["/" "show-home"]]
           ((r 'of-document) {:ui/layout [:region {:name "shell"} [:main [:router {:as :route :routes [["/" "show-home"]]}]]]})))
    (is (nil? ((r 'of-document) {:ui/layout [:stack [:text "no router"]]})))))

(deftest providers-are-activated-by-the-environment
  ;; the framework's own providers are plugins on its classpath; which are loaded is
  ;; decided by an environment passed in (an entry point's), never read here
  (let [ids (fn [] (set (map :id (models/providers))))]
    (is (= [["anthropic" "ANTHROPIC_API_KEY is not set"] ["openrouter" "OPENROUTER_API_KEY is not set"]]
           (mapv (juxt :name :inactive) (models/activate! {}))))
    (is (= #{} (ids)) "with no key, none: the framework has no provider of a local server's")
    (is (= {"default" "" "models" []} (models/catalog)) "and no model to offer")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the openrouter provider is not active: OPENROUTER_API_KEY is not set"
                          (models/chat-stream {:api-base "https://openrouter.ai/api" :model "m" :messages []} (fn [_])))
        "a model of a provider that is not active is refused, not sent to the default")
    (models/activate! {"OPENROUTER_API_KEY" "k" "ANTHROPIC_API_KEY" ""})
    (is (= #{"openrouter"} (ids)) "an empty variable is no key")
    (is (= "openrouter" (:id (models/provider-for {:api-base "https://openrouter.ai/api"}))))
    (models/activate! {"ANTHROPIC_API_KEY" "k"})
    (is (= #{"anthropic"} (ids)) "what was active without its key is dropped")
    (is (= ["claude-haiku-5-5" ["claude-haiku-5-5" "claude-sonnet-5-5" "claude-opus-5-5"]]
           [(get (models/catalog) "default") (mapv #(get % "id") (get (models/catalog) "models"))])
        "the models a picker offers: Anthropic's, Haiku chosen to begin with")
    (is (= "anthropic" (:id (models/provider-for {:api-base "https://api.anthropic.com"}))))
    (models/activate! {})))

(deftest plugins-are-loaded-from-files
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory "moldable-plugins" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (fn [n text] (spit (clojure.java.io/file dir n) text))]
    (try
      (file "a_model.clj"
            (str "(ns plugins.a-model (:require [co.fwoar.moldable.models :as models]))\n"
                 "(models/provider! \"zz-echo\" {:api? (fn [b] (= b \"echo://\"))\n"
                 "  :chat-stream (fn [opts on-delta] (on-delta [\"content\" (str \"echo \" (:model opts))]))\n"
                 "  :detect-model (fn [_ _] \"echo-1\")})\n"
                 "(models/provider! \"zz-fallback\" {:default true :chat-stream (fn [_ on-delta] (on-delta [\"content\" \"fallback\"]))})\n"))
      (file "b_page.cljs" "(ns plugins.b-page)\n(js/console.log \"in the page\")\n")
      (file "c_both.cljc"
            (str "(ns plugins.c-both (:require [co.fwoar.moldable.ui :as ui]))\n"
                 "(ui/register! :zz-both {:kind :control :doc \"both sides\" :props {}\n"
                 "  :render (fn [_ _ _] #?(:clj \"<i>server</i>\" :cljs \"<i>browser</i>\"))})\n"))
      (file "d_broken.clj" "(ns plugins.d-broken)\n(throw (ex-info \"boom\" {}))\n")
      (file "notes.txt" "not a plugin")
      (let [err     (java.io.StringWriter.)
            results (binding [*err* err] (plugin/load-dir! dir #{"reserved"}))]
        (testing "a .clj runs in the server, a .cljs in the browser, a .cljc in both"
          (is (= ["a_model" "b_page" "c_both" "d_broken"] (mapv :name results)))
          (is (= [nil true true nil] (mapv :browser? results)))
          (is (= [false false false true] (mapv #(boolean (:error %)) results)))
          (is (re-find #"d_broken.*did not load: boom" (str err)))
          (is (= [["b_page" :missing] ["c_both" :missing]] (mapv (juxt :name :state) (plugin/browser-plugins dir))))
          (is (= [] (plugin/browser-scripts dir "/plugins")) "a plugin that is not compiled is not a script yet"))
        (testing "a browser plugin's bundle is beside it, and says what it was compiled from"
          (let [src (clojure.java.io/file dir "b_page.cljs")]
            (spit (plugin/bundle-file src) (str (plugin/stamp-line (slurp src)) "\nconsole.log(1)\n"))
            (is (= :current (plugin/bundle-state src)))
            (is (= [{"name" "b_page" "script" "/plugins/b_page.js"}] (plugin/browser-scripts dir "/plugins")))
            (is (= "b_page.js" (.getName (plugin/bundle dir "b_page"))))
            (is (nil? (plugin/bundle dir "../b_page")))
            (is (nil? (plugin/bundle dir "c_both")))
            (spit src "(ns plugins.b-page)\n(js/console.log \"changed\")\n")
            (is (= :stale (plugin/bundle-state src)) "edited since: stale, and still what the page is given")
            (is (= 1 (count (plugin/browser-scripts dir "/plugins"))))))
        (testing "a model plugin's provider speaks for what it claims, and a default for the rest"
          (is (= "zz-echo" (:id (models/provider-for {:api-base "echo://"}))))
          (is (= "a_model" (:plugin (models/provider-for {:api-base "echo://"}))))
          (is (= "zz-fallback" (:id (models/provider-for {:api-base "http://elsewhere"}))))
          (is (= "echo m1" (models/chat-once "echo://" "m1" "" [])))
          (is (= "echo echo-1" (models/chat-once "echo://" nil "" [])) "an unnamed model is the provider's to detect")
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown model provider 'nope'"
                                (models/provider-for {:provider "nope"}))))
        (testing "a both-sides plugin's component is drawn by the server"
          (is (str/includes? (:html (ui/render {:db db :schema {}} {:ui/title "t" :ui/layout [:zz-both {}]})) "<i>server</i>")))
        (testing "loading again replaces a plugin's own registrations; another's are refused"
          (file "a_model.clj" "(ns plugins.a-model)\n")
          (file "e_thief.clj" "(ns plugins.e-thief (:require [co.fwoar.moldable.models :as models]))\n(models/provider! \"zz-fallback\" {:chat-stream (fn [_ _])})\n")
          (file "zz_first.clj" "(ns plugins.zz-first (:require [co.fwoar.moldable.models :as models]))\n(models/provider! \"zz-fallback\" {:default true :chat-stream (fn [_ _])})\n")
          (let [err (java.io.StringWriter.)]
            (binding [*err* err] (plugin/load-dir! dir))
            (is (nil? (models/provider-for {:api-base "echo://" :provider nil})) "the plugin that no longer registers them has none")
            (is (= "e_thief" (:plugin (first (filter #(= "zz-fallback" (:id %)) (models/providers)))))
                "what a plugin gave up, the first to ask may take")
            (is (re-find #"the provider zz-fallback belongs to the plugin e_thief; the plugin zz_first may not replace it" (str err))))))
      (finally
        (doseq [n ["a_model" "c_both" "d_broken" "e_thief" "zz_first"]] (plugin/forget! n))
        (doseq [f (reverse (file-seq dir))] (.delete ^java.io.File f))))))

(deftest a-documents-parts-are-presentations
  (let [text (str "# Top\n\n## A part\n\nSee [the site](https://example.org).\n\n"
                  "```clojure\n(+ 1 2)\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n- [out](http://x.y)\n")
        html (:html (ui/markdown-page text))]
    (testing "in the HTML: the element drawn for each part carries its presentation, as the command loop reads one"
      (is (str/includes? html "<h2 data-pt=\"heading\" data-pobj=\"a-part\" data-pvalue=\"1\" data-pprose=\"1\" id=\"a-part\">"))
      (is (str/includes? html "<pre data-pt=\"code-block\" data-pobj=\"(+ 1 2)\" data-pvalue=\"1\" data-pprose=\"1\"><code"))
      (is (str/includes? html "<table data-pt=\"markdown-table\" data-pobj=\"a · b\" data-pvalue=\"1\" data-pprose=\"1\">"))
      (is (str/includes? html "<a data-pt=\"link\" data-pobj=\"https://example.org\" data-pvalue=\"1\" href="))
      (is (str/includes? html "<li><a data-pt=\"link\" data-pobj=\"http://x.y\"") "in a tight list too"))
    (testing "what a gesture on each does is the table's: the types are the framework's, under value"
      (let [t (ui/table {})
            by (fn [type g] (some #(when (and (= type (get % "from")) (= g (get % "gesture"))) (get % "command"))
                                  (get t "translators")))]
        (is (= ["value"] (get-in t ["types" "heading"])))
        ;; nothing in the text being read moves on a click: a heading's place is linked to
        ;; from its menu (selecting text in it is never taken for a gesture)
        (is (nil? (by "heading" "select")))
        (is (= ["copy-link" "object"] (by "heading" "menu")))
        (is (= ["copy-text" "object"] (by "code-block" "menu")))
        (is (= ["open-link" "object"] (by "link" "select")))))
    (testing "a code block in a language drawn as something else is not a code block"
      (is (nil? (markdown-presentations/presentation
                 {:languages #{"datalog"}} [:pre {:info "datalog"} "[:find ?x]"]))))))

;; A piece of text a slot holds (an answer) is drawn as text written into the layout
;; is: in HTML, and as the document tree a native port draws.
(deftest text-a-slot-holds-is-drawn
  (let [db  (d/empty-db)
        doc {:ui/title "t" :ui/state {:t ""} :ui/layout [:markdown {:text [:state :t]}]}]
    (is (empty? (:problems (ui/check doc))) "a string prop may be [:state slot]")
    (is (str/includes? (:html (ui/render {:db db :schema {}} doc {:state {:t "=*so* it is"}})) "<em>so</em> it is"))
    (let [root (get (ui/panes {:db db :schema {}} doc {:state {:t "=*so* it is"}}) "root")]
      (is (nil? (get root "html")) "not an island")
      (is (= ["p" {} ["em" {} "so"] " it is"] (nth (get root "doc") 2))))))

(deftest command-table-validates-effect-arities-toolbar-symbols-and-shortcut-uniqueness
  (is (empty? (ui/check-global-table)) "the global command table has no arity or shortcut collisions")
  (testing "effect arity mismatches, renamed :explore, and missing :toolbar :symbol are reported"
    (let [ps (ui/check {:ui/title "t"
                        :ui/state {:x nil}
                        :ui/commands {:bad-arity {:doc "Bad" :args [[:x :any]]
                                                  :do [[:moldable/explore :x :x]]}
                                      :old-exp   {:doc "Old" :args [[:x :any]]
                                                  :do [[:explore :x]]}
                                      :no-symbol {:doc "Bar" :args [] :toolbar "primary"
                                                  :do [[:explain]]}
                                      :empty-id  {:doc "Bad id" :args [] :id ""
                                                  :do [[:explain]]}
                                      :empty-sl  {:doc "Bad short label" :args [] :short-label ""
                                                  :do [[:explain]]}
                                      :dup-keys  {:doc "Dup" :args [] :keys "Shift+Cmd+H"
                                                  :do [[:explain]]}}
                        :ui/layout [:stack]})]
      (is (some #(str/includes? (:message %) "effect :moldable/explore takes 1 argument(s), got 2") ps))
      (is (some #(str/includes? (:message %) "effect :explore was renamed to :moldable/explore") ps))
      (is (some #(str/includes? (:message %) "a :toolbar command must name an icon in :symbol") ps))
      (is (some #(and (= [:ui/commands :empty-id :id] (:path %))
                      (= "must be a non-empty string" (:message %))) ps))
      (is (some #(and (= [:ui/commands :empty-sl :short-label] (:path %))
                      (= "must be a non-empty string" (:message %))) ps))
      (is (some #(str/includes? (:message %) "duplicate shortcut cmd+shift+h") ps))))
  (testing "designer prompts list effects from effect-specs and do not name [:explore"
    (let [msgs (prompt/messages {:db db :schema {}} {:ui/title "t" :ui/layout [:stack]} {} {:request "hi"})
          all  (str/join "\n" (map #(get % "content") msgs))]
      (is (str/includes? all "## Command effects (for :do in :ui/commands)"))
      (is (str/includes? all "[:moldable/explore arg1]"))
      (is (not (str/includes? all "[:explore ")))))
  (testing "namespaced effect keywords and command chrome metadata survive ui/table serialization"
    (is (= [["moldable/explore" "object"]]
           (get-in (ui/table {}) ["commands" "explore" "do"])))
    (let [t (ui/table {:ui/commands {:custom {:doc "Custom" :args [] :id "app.custom"
                                              :label "Custom Action" :short-label "Custom"
                                              :toolbar "primary" :symbol "star"
                                              :do [[:explain]]}}})]
      (is (= "app.custom" (get-in t ["commands" "custom" "id"])))
      (is (= "Custom" (get-in t ["commands" "custom" "short-label"]))))))

(deftest components-require-pane-data-unless-marked-island-and-share-prepare-model
  (is (empty? (ui/check-components)) "every framework component has pane data or is :kind :island")
  (is (= #{}
         (set (for [[tag {:keys [kind]}] @ui/registry :when (= :island kind)] tag)))
      "none of the framework's own is HTML only (:import and :grid are gadgets: ticket:2240f78f)")
  (testing "register! derives :render and :pane from one :prepare model, and check-components catches missing pane data"
    (try
      (ui/register! :zz-missing-pane {:kind :control :doc "bad" :props {} :render (fn [_ _ _] "<div/>")})
      (is (some #(and (= [:zz-missing-pane] (:path %))
                      (str/includes? (:message %) "mark :kind :island"))
                (ui/check-components)))
      (ui/register! :zz-island {:kind :island :doc "ok" :props {} :render (fn [_ _ _] "<div class=\"zz\"/>")})
      (swap! ui/registry dissoc :zz-missing-pane)
      (is (empty? (ui/check-components)))
      (let [calls (atom 0)]
        (ui/register! :zz-prepared
          {:kind :control
           :doc "shared model"
           :props {:label {:type :string}}
           :prepare (fn [_ {:keys [label]} _]
                      (swap! calls inc)
                      {"heading" (str/upper-case (or label "none"))})
           :html (fn [{:strs [heading]} _ _ _]
                   (str "<h4>" heading "</h4>"))})
        (let [doc {:ui/title "t" :ui/layout [:zz-prepared {:label "hi"}]}
              snap {:db (d/empty-db) :schema {}}
              rendered (ui/render snap doc {})
              paned    (ui/panes snap doc {})]
          (is (str/includes? (:html rendered) "<h4>HI</h4>"))
          (is (= "HI" (get-in paned ["root" "heading"])))
          (is (nil? (get-in paned ["root" "html"])))
          (is (= 2 @calls) "once for render, once for panes")))
      (finally
        (swap! ui/registry dissoc :zz-missing-pane :zz-island :zz-prepared))))
  (testing ":dialog emits native sheet pane data"
    (let [doc  {:ui/title "t" :ui/state {:open "yes"}
                :ui/layout [:dialog {:slot :open :title "Details"} [:text "inside"]]}
          root (get (ui/panes {:db (d/empty-db) :schema {}} doc {}) "root")]
      (is (= true (get root "open")))
      (is (= "Details" (get root "title")))
      (is (= ["clear-slot" "open"] (get-in root ["close" "activate"])))
      (is (= ["inside"] (get-in root ["children" 0 "text"]))))))




(deftest text-is-written-or-read-from-a-source
  (adapt!)
  (let [doc      (fn [layout] {:ui/title "t"
                               :ui/state {:s nil}
                               :ui/sources {:names  {:query '[:find [?n ...] :where [_ :person/name ?n]]}
                                            :people {:query '[:find ?p :where [?p :person/name]]}
                                            :none   {:query '[:find ?n :where [_ :person/nothing ?n]]}
                                            :ids    {:query '[:find ?v :in $ ?x :where [?x :person/id ?v]] :inputs ["ada"]}}
                               :ui/layout layout})
        snapshot {:db db :schema {}}
        draw     (fn [layout] (:html (ui/render snapshot (doc layout) {})))
        pane     (fn [layout] (get (ui/panes snapshot (doc layout) {}) "root"))]
    (testing "a heading: what is written, then the source's first column"
      (is (str/includes? (draw [:heading {:source :people}]) "<h2>Ada Grace</h2>") "an entity as its title")
      (is (str/includes? (draw [:heading {:level 3 :source :people} "Who:"]) "<h3>Who: Ada Grace</h3>"))
      (is (= ["Who:" "Ada" "Grace"] (get (pane [:heading {:source :people} "Who:"]) "text")) "a port is given the same text")
      (is (str/includes? (draw [:heading {:source :ids}]) "<h2>ada</h2>") "a string is itself, though it names an entity")
      (is (str/includes? (draw [:heading {:source :none} "Nobody"]) "<h2>Nobody</h2>") "an empty source adds nothing"))
    (testing "text: a paragraph per value"
      (is (str/includes? (draw [:text {:source :names}]) "<p>Ada</p><p>Grace</p>"))
      (is (= ["Ada" "Grace"] (get (pane [:text {:source :names}]) "text")))
      (is (= ["plain"] (get (pane [:text "plain"]) "text")) "written alone, as it was"))
    (testing "Markdown: the source's values drawn, after any text written"
      (is (str/includes? (draw [:markdown {:source :names}]) "<p>Ada</p>\n<p>Grace</p>"))
      (is (str/includes? (draw [:markdown {:text "# Hi" :source :names}]) "Grace"))
      (is (some? (get (pane [:markdown {:source :names}]) "doc")) "a port is given the document")
      (is (str/includes? (draw [:markdown {:source :none}]) "no results") "a source that holds nothing says so, as a list does")
      (is (= "no results" (get (pane [:markdown {:source :none}]) "empty")))
      (is (str/includes? (draw [:markdown {:text "only *this*"}]) "<p>only <em>this</em></p>")))
    (testing "a text or menu component runs its source's query once per draw"
      (let [orig co.fwoar.moldable.graph/execute
            runs (atom 0)]
        (with-redefs [co.fwoar.moldable.graph/execute (fn [& args] (swap! runs inc) (apply orig args))]
          (draw [:heading {:source :people}])
          (is (= 1 @runs))
          (reset! runs 0)
          (pane [:text {:source :names}])
          (is (= 1 @runs))
          (reset! runs 0)
          (draw [:choose {:source :names :slot :s}])
          (is (= 1 @runs)))))))

(deftest a-link-is-written-or-read-and-a-fold-says-how-many
  (adapt!)
  (let [doc  (fn [layout] {:ui/title "t"
                           :ui/sources {:where {:query '[:find ?to ?n :where [?p :person/id ?id] [?p :person/name ?n] [(str "/people/" ?id) ?to]]}
                                        :one   {:query '[:find ?to ?n :where [?p :person/id "ada"] [?p :person/id ?id] [?p :person/name ?n] [(str "/people/" ?id) ?to]]}
                                        :bare  {:query '[:find ?to :where [?p :person/id "ada"] [?p :person/id ?id] [(str "/people/" ?id) ?to]]}
                                        :none  {:query '[:find ?to ?n :where [?p :person/nothing ?to] [?p :person/name ?n]]}
                                        :count {:query '[:find (count ?p) . :where [?p :person/name]]}
                                        :zero  {:query '[:find (count ?p) . :where [?p :person/nothing]]}}
                           :ui/layout layout})
        snap {:db db :schema {}}
        draw (fn [layout] (:html (ui/render snap (doc layout) {})))
        pane (fn [layout] (get (ui/panes snap (doc layout) {}) "root"))]
    (testing "a link read from a source: its address, then what it says"
      (is (empty? (ui/check (doc [:link {:source :one}]) {})) "it need not be given an address")
      (is (str/includes? (draw [:link {:source :one}]) "<a class=\"ui-link\" href=\"/people/ada\">Ada</a>"))
      (is (str/includes? (draw [:link {:source :bare}]) "<a class=\"ui-link\" href=\"/people/ada\">/people/ada</a>") "the address, where the row says no more")
      (is (str/includes? (draw [:link {:source :one :label "her"}]) "<a class=\"ui-link\" href=\"/people/ada\">her</a>"))
      (is (= {"tag" "link" "address" "/people/ada" "label" "Ada"}
             (select-keys (pane [:link {:source :one}]) ["tag" "address" "label" "links"]))
          "a port is given one link as it is given one written"))
    (testing "a link for each row, and none where there is no row"
      (is (str/includes? (draw [:link {:source :where}])
                         "<a class=\"ui-link\" href=\"/people/ada\">Ada</a>, <a class=\"ui-link\" href=\"/people/grace\">Grace</a>"))
      (is (= [{"address" "/people/ada" "label" "Ada"} {"address" "/people/grace" "label" "Grace"}]
             (get (pane [:link {:source :where}]) "links")))
      (is (not (str/includes? (draw [:link {:source :none}]) "ui-link")))
      (is (= "" (get (pane [:link {:source :none}]) "address"))))
    (testing "what folds says how many it folds away, from a source"
      (is (str/includes? (draw [:details {:summary "People" :source :count} [:text "in"]])
                         "<details class=\"ui-details\"><summary>People (2)</summary>"))
      (is (= "People (2)" (get (pane [:details {:summary "People" :source :count} [:text "in"]]) "summary")))
      (is (str/includes? (draw [:details {:summary "People" :source :zero} [:text "in"]]) "<summary>People</summary>")
          "nothing counted: the line as written"))))

(deftest a-label-is-a-short-text-written-or-read
  (adapt!)
  (let [doc  (fn [layout] {:ui/title "t"
                           :ui/sources {:people {:query '[:find ?p :where [?p :person/name]]}}
                           :ui/layout layout})
        snap {:db db :schema {}}]
    (is (str/includes? (:html (ui/render snap (doc [:label "Who"]) {})) "<span class=\"ui-label\">Who</span>"))
    (is (str/includes? (:html (ui/render snap (doc [:label {:source :people} "Who:"]) {}))
                       "<span class=\"ui-label\">Who: Ada Grace</span>"))
    (is (= {"tag" "label" "kind" "text" "text" ["Who:" "Ada" "Grace"]}
           (select-keys (get (ui/panes snap (doc [:label {:source :people} "Who:"]) {}) "root") ["tag" "kind" "text"])))))

(deftest interact-command-argument-helpers
  (let [specs [["page" "entity"] ["note" "any"]]
        pres  {:object "example-concept" :type "concept" :el :dom-node}
        cmd   {"args" specs "sheet" false}]
    (is (= pres (interact/bound-arg {"object" pres} "entity" "object")) "preserves browser presentation with :el")
    (is (= {:object "hello" :value? true :eid nil} (interact/bound-arg {} "any" "=hello")))
    (is (= {:object "hello" :value? true :eid nil} (interact/bound-arg {} "any" {"value" "hello"})))
    (is (true? (interact/needs-sheet? cmd ["example-concept"])))
    (is (false? (interact/needs-sheet? cmd ["example-concept" "=hi"])))
    (is (= {"page" "example-concept"} (interact/supplied-args specs ["example-concept"])))
    (is (= {"page" "example-concept" "note" {"value" "m"}}
           (interact/supplied-args specs (interact/named-args {"object" pres "target" {:object "m" :value? true}}
                                                              ["object" "target"])))
        "a sheet shows what a name stands for, not the name")
    (is (= ["ann" "example-concept" {"value" "note text"}]
           (interact/accepted-command specs "ann" ["example-concept"] {"page" "  " "note" "note text"})))
    (is (= "a=1&b=two%20words" (interact/state-query {"b" "two words" "c" nil "a" "1"})))
    (is (= "ticket=ticket:4c33258d" (interact/state-query {"ticket" "ticket:4c33258d"}))
        "a namespace's colon stays as it is")
    (is (= {"ticket" "ticket:4c33258d"} (interact/parse-query "ticket=ticket:4c33258d")))
    (is (= {"a" "1" "b" "two words"} (interact/parse-query "a=1&b=two+words")))))

(deftest html-draw-avoids-pane-only-work-and-keeps-facts-of-and-field-markup
  (adapt!)
  (testing ":field writes data-live= before value= in HTML"
    (let [doc  {:ui/title "f"
                :ui/layout [:field {:as :note :value "hello" :placeholder "note"}]}
          html (:html (ui/render {:db db :schema {}} doc {}))]
      (is (str/includes? html "<input type=\"text\" data-live=\"note/value\" value=\"hello\" placeholder=\"note\" spellcheck=\"false\" autocomplete=\"off\" />"))))
  (testing ":facts-of value field omits spellcheck=\"false\" as form-html did not before 88b013ae"
    (let [doc  {:ui/title "f"
                :ui/layout [:facts-of {:object "ada"}]}
          html (:html (ui/render {:db db :schema {:person/name {:db/valueType :db.type/string :graph/layer :llm}}}
                                 doc
                                 {:facts (fn [held]
                                           {"ref" held
                                            "exists" true
                                            "editable" true
                                            "attributes" [":person/name"]
                                            "facts" []})}))]
      (is (str/includes? html "<input type=\"text\" data-field=\"value\" autocomplete=\"off\">"))))
  (testing ":value skips :presentation on HTML draw while panes still emits presentation"
    (let [doc     {:ui/title "v" :ui/state {:x "ada"} :ui/layout [:value {:slot :x}]}
          doc-str {:ui/title "v" :ui/state {:x "=raw"} :ui/layout [:value {:slot :x}]}
          p-calls (atom 0)]
      (is (nil? (get-in (ui/panes {:db db :schema {}} doc-str {}) ["root" "presentation"])))
      (is (str/includes? (:html (ui/render {:db db :schema {}} doc-str {})) "raw"))
      (let [orig views/presentation]
        (with-redefs [views/presentation
                      (fn [& args] (swap! p-calls inc) (apply orig args))]
          (reset! p-calls 0)
          (let [html (:html (ui/render {:db db :schema {}} doc {}))]
            (is (str/includes? html "data-pt=\"person\""))
            (is (zero? @p-calls) "HTML draw does not build native presentation map"))
          (let [paned (ui/panes {:db db :schema {}} doc {})]
            (is (map? (get-in paned ["root" "presentation"])))
            (is (pos? @p-calls) "panes realizes native presentation map")))))))

(deftest a-slot-holds-a-sequence
  (adapt!)
  (let [doc  {:ui/title "Drill" :ui/state {:path nil :who nil}
              :ui/slots {:path {:type [:person]}}
              :ui/sources {:people {:query '[:find ?p :where [?p :person/name]]}}
              :ui/commands {:drill {:doc "Open in the next pane" :args [[:object :entity]] :do [[:drill :path :object]]}}
              :ui/layout [:stack [:choose {:source :people :slot :path}] [:columns {:slot :path}]]}
        snap {:db db :schema {}}
        html (fn [doc state] (:html (ui/render snap doc {:state state})))
        tree (fn [doc state] (ui/panes snap doc {:state state}))]
    (testing "the one rule a sequence is written by, in an address"
      (is (= ["a" "b" "c"] (interact/path-refs "a|b|c")) "an address written before the rule reads as it did")
      (is (= ["a|b" "c"] (interact/path-refs "a\\|b|c")) "a ref that holds a | is one ref")
      (is (= ["a\\" "b"] (interact/path-refs "a\\\\|b")))
      (is (= ["a\\b"] (interact/path-refs "a\\b")) "a \\ before anything else is itself")
      (is (= ["a" "b"] (interact/path-refs "|a||b|")))
      (is (= [] (interact/path-refs nil)))
      (is (= ["a" "b"] (interact/path-refs ["a" "" "b"])) "a vector is the refs already")
      (is (= "a|b" (interact/path-text ["a" "b"])))
      (doseq [refs [["a|b" "c"] ["a\\" "|" "\\|"] ["x\\\\|y"] ["plain"]]]
        (is (= refs (interact/path-refs (interact/path-text refs))) "what is written is read back")))
    (testing "the slot says so, and is checked"
      (is (empty? (ui/check doc nil)))
      (is (= {:path :person} (ui/sequence-slots doc)))
      (is (= {} (ui/slot-types doc)) "it holds no one object")
      (is (= 1 (count (ui/check (assoc doc :ui/slots {:path {:type [:person :year]}}) nil))))
      (is (= 1 (count (ui/check (assoc doc :ui/slots {:path {:type ["person"]}}) nil))))
      (is (= [[:ui/layout :stack 1 :columns :slot]]
             (map :path (ui/check (assoc doc :ui/slots {:path {:type :person}}) nil)))
          "a drill-down's slot that says it holds one object is refused")
      (is (empty? (ui/check (dissoc doc :ui/slots) nil)) "a slot that says nothing is as it was"))
    (testing "in the state it is a vector, however it came; nil while empty"
      (is (= ["ada" "grace"] (:path (ui/state doc {:path "ada|grace"}))))
      (is (= ["ada" "grace"] (:path (ui/state doc {:path ["ada" "grace"]}))))
      (is (= ["a|b"] (:path (ui/state doc {:path "a\\|b"}))))
      (is (nil? (:path (ui/state doc {:path ""}))))
      (is (nil? (:path (ui/state doc {}))))
      (is (= ["ada"] (:path (ui/state (assoc-in doc [:ui/state :path] "ada") {}))) "the document's own beginning too")
      (is (= "ada|grace" (:path (ui/state (dissoc doc :ui/slots) {:path "ada|grace"}))) "a slot that says nothing holds what it was given")
      (is (= ["ada" "grace"] (get-in (tree doc {:path "ada|grace"}) ["state" "path"])) "a port is told the vector"))
    (testing "it is drawn the same from the text and from the vector, declared or not"
      (let [h (html doc {:path "ada|grace"})]
        (is (= 2 (count (re-seq #"class=\"ui-pane\"" h))))
        (is (= h (html doc {:path ["ada" "grace"]})))
        (is (= h (html (dissoc doc :ui/slots) {:path "ada|grace"})))
        (is (= h (html (dissoc doc :ui/slots) {:path ["ada" "grace"]})))
        (is (str/includes? h "data-command=\"[&quot;set-slot&quot;,&quot;path&quot;,&quot;ada&quot;]\"") "closing the second pane puts the path up to it back"))
      (is (= (get-in (tree doc {:path "ada|grace"}) ["root" "children"])
             (get-in (tree (dissoc doc :ui/slots) {:path ["ada" "grace"]}) ["root" "children"]))))
    (testing "a component that knows one value is handed the path's text: a path of one object is that object"
      (is (str/includes? (html doc {:path ["ada"]}) "<option value=\"ada\" selected"))
      (is (= (html doc {:path "ada"}) (html doc {:path ["ada"]})))
      (is (not (str/includes? (html doc {:path ["ada" "grace"]}) " selected"))))
    (testing "a drill extends it as a vector, from either"
      (is (= ["a"] (interact/drill nil nil "a")))
      (is (= ["a" "b"] (interact/drill "a" 0 "b")))
      (is (= ["a" "b" "c"] (interact/drill ["a" "b"] 1 "c")))
      (is (= ["a|b" "c"] (interact/drill ["a|b"] 0 "c")) "a ref that holds a | is not split")
      (is (= ["a|b"] (interact/drill ["a|b" "c"] 1 "a|b")) "and is found again, to rewind to")
      (is (nil? (interact/drill ["a" "b"] 0 "b"))))
    (testing "and it goes in the address by the rule, an empty one not at all"
      (is (= "path=a|b" (str/replace (interact/state-query {"path" ["a" "b"]}) "%7C" "|")))
      (is (= (interact/state-query {"path" "a|b"}) (interact/state-query {"path" ["a" "b"]})) "as the text always was")
      (is (= ["a|b" "c"] (interact/path-refs (get (interact/parse-query (interact/state-query {"path" ["a|b" "c"]})) "path"))))
      (is (= "" (interact/state-query {"path" []}))))
    (testing "the designer says it: a type in brackets"
      (let [plain (dissoc doc :ui/slots)
            typed (ui/edit plain nil ["set-slot-type" "path" "[person]"])]
        (is (= {:path {:type [:person]}} (:ui/slots typed)))
        (is (= {:path {:type :person}} (:ui/slots (ui/edit typed nil ["set-slot-type" "path" "person"]))))
        (is (= {:path {:type [:agent]}} (:ui/slots (ui/edit typed nil ["set-slot-type" "path" "[:agent]"]))))
        (is (not (contains? (ui/edit typed nil ["set-slot-type" "path" ""]) :ui/slots)))))))

(deftest a-slot-says-what-it-holds
  (let [doc {:ui/title "t"
             :ui/state {:who nil :word nil}
             :ui/slots {:who {:type :person :doc "the person picked"}}
             :ui/layout [:stack [:object-view {:object [:state :who] :view "person-card"}]]}
        library {:person-card {:presents :person :props {:object {:type :object :required true}} :layout [:stack]}
                 :thing-card  {:presents :entity :props {:object {:type :object :required true}} :layout [:stack]}
                 :year-card   {:presents :year :props {:object {:type :object :required true}} :layout [:stack]}}
        said    (fn [doc] (mapv :message (ui/check doc library)))]
    (testing "its presentation type, where the document says; a view's object, what the view presents"
      (is (= {:who :person} (ui/slot-types doc)))
      (is (= {} (ui/slot-types (dissoc doc :ui/slots))))
      (is (= {:object :person} (ui/slot-types {:ui/view {:presents :person} :ui/state {:object nil}})))
      (is (= {:object :person :who :person}
             (ui/slot-types (assoc doc :ui/view {:presents :person})))))
    (testing "a declaration is checked"
      (is (empty? (said doc)))
      (is (= ["no slot :nobody in :ui/state"] (said (assoc doc :ui/slots {:nobody {:type :person}}))))
      (is (= 1 (count (said (assoc doc :ui/slots {:who :person})))))
      (is (= 1 (count (said (assoc doc :ui/slots {:who {:type "person"}})))))
      (is (= 1 (count (said (assoc doc :ui/slots {:who {:type :person :many true}})))))
      (is (= 1 (count (said (assoc doc :ui/slots [:who]))))))
    (testing "one type fits another where one is the other, or above it"
      (let [supers {:author [:person] :person [:agent]}]
        (is (ui/types-fit? supers :entity :person :person))
        (is (ui/types-fit? supers :entity :author :person) "a view of an author may show what a slot of people holds")
        (is (ui/types-fit? supers :entity :agent :author))
        (is (ui/types-fit? supers :entity :entity :author) "what shows anything fits")
        (is (not (ui/types-fit? supers :entity :author :year)))))
    (testing "a view named for a slot that holds something else is a problem"
      (is (empty? (ui/misfit-views doc library db)))
      (is (empty? (ui/misfit-views (assoc-in doc [:ui/layout 1 1 :view] "thing-card") library db)))
      (is (empty? (ui/misfit-views (-> doc (dissoc :ui/slots) (assoc-in [:ui/layout 1 1 :view] "year-card")) library db))
          "a slot that does not say holds anything")
      (is (= ["the view year-card presents :year, but the slot :who holds :person"]
             (mapv :message (ui/misfit-views (assoc-in doc [:ui/layout 1 1 :view] "year-card") library db)))))
    (testing "the designer says it with a command, and takes it back"
      (let [typed (ui/edit (dissoc doc :ui/slots) library ["set-slot-type" "who" "person"])]
        (is (= {:who {:type :person}} (:ui/slots typed)))
        (is (= {:who {:type :agent}} (:ui/slots (ui/edit typed library ["set-slot-type" "who" ":agent"]))))
        (is (not (contains? (ui/edit typed library ["set-slot-type" "who" ""]) :ui/slots)))
        (is (not (contains? (ui/edit typed library ["remove-slot" "who"]) :ui/slots)) "a slot removed takes its type with it")
        (is (thrown? Exception (ui/edit doc library ["set-slot-type" "nobody" "person"])))))))

(deftest updating-output-caching-in-render-and-panes
  (adapt!)
  (let [doc {:ui/title "Redisplay"
             :ui/state {:a "ada" :b "grace"}
             :ui/sources {:qa {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :a]]]}
                          :qb {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :b]]]}}
             :ui/layout [:stack
                         [:table {:source :qa :title "A"}]
                         [:table {:source :qb :title "B"}]
                         [:region {:name "aside"} [:label {:source :qa} "Side:"]]]}
        snap {:db db :schema {}}
        cache (ui/make-output-cache)]
    (testing "cached render and panes match uncached output identically across slot updates and preserve regions"
      (doseq [st [{:a "ada" :b "grace"}
                  {:a "ada" :b "ada"}
                  {:a "ada" :b "ada"}
                  {:a "grace" :b "ada"}]]
        (let [stats-h (atom {})
              stats-p (atom {})
              uncached-h (ui/render snap doc {:state st})
              cached-h   (ui/render snap doc {:state st :cache cache :stats stats-h})
              uncached-p (ui/panes snap doc {:state st})
              cached-p   (ui/panes snap doc {:state st :cache cache :stats stats-p})]
          (is (= uncached-h cached-h))
          (is (= uncached-p cached-p)))))
    (testing "unchanged subtrees skip query execution and survive intermediate root cache hits"
      (let [c     (ui/make-output-cache)
            orig  co.fwoar.moldable.graph/execute
            runs  (atom 0)
            s1    (atom {})
            s2    (atom {})
            s3    (atom {})
            s4    (atom {})]
        (with-redefs [co.fwoar.moldable.graph/execute
                      (fn [& args] (swap! runs inc) (apply orig args))]
          ;; Step 1 (cold): runs both :qa and :qb (wait: :region also renders :qa, total 3)
          (ui/render snap doc {:state {:a "ada" :b "grace"} :cache c :stats s1})
          (is (= 3 @runs))
          (is (zero? (:hits @s1 0)))
          ;; Step 2 (only :b changes): :qa table AND :region [:qa] hit cache -> only 1 query runs (:qb)
          (reset! runs 0)
          (ui/render snap doc {:state {:a "ada" :b "ada"} :cache c :stats s2})
          (is (= 1 @runs))
          (is (= 2 (:hits @s2)))
          ;; Step 3 (no change): root hits -> 0 queries run
          (reset! runs 0)
          (ui/render snap doc {:state {:a "ada" :b "ada"} :cache c :stats s3})
          (is (= 0 @runs))
          (is (= 1 (:hits @s3)))
          ;; Step 4 (only :a changes): :qb STILL hits because carry-descendants! retained it across Step 3's root hit
          (reset! runs 0)
          (ui/render snap doc {:state {:a "grace" :b "ada"} :cache c :stats s4})
          (is (= 2 @runs))
          (is (= 1 (:hits @s4 0)) "unchanged :qb subtree stays cached after root hit"))))
    (testing "snapshot changes invalidate cached subtrees"
      (let [c     (ui/make-output-cache)
            orig  co.fwoar.moldable.graph/execute
            runs  (atom 0)
            db2   (d/db-with db [{:db/id [:person/id "ada"] :person/name "Ada Lovelace"}])
            snap2 {:db db2 :schema {}}]
        (with-redefs [co.fwoar.moldable.graph/execute
                      (fn [& args] (swap! runs inc) (apply orig args))]
          (let [h1 (:html (ui/render snap doc {:cache c}))
                _  (reset! runs 0)
                h2 (:html (ui/render snap2 doc {:cache c}))]
            (is (= 3 @runs))
            (is (not= h1 h2))
            (is (str/includes? h2 "Ada Lovelace"))))))
    (testing "version-gated capabilities (:text) bypass cache unless :cap-version is supplied"
      (let [c    (ui/make-output-cache)
            md   {:ui/title "M" :ui/layout [:markdown {:object "ada"}]}
            calls (atom 0)
            text-fn (fn [ref] (swap! calls inc) (str "# Heading for " ref))
            s-nil (atom {})
            s-v1a (atom {})
            s-v1b (atom {})
            s-v2  (atom {})]
        (ui/render snap md {:text text-fn :cache c :stats s-nil})
        (ui/render snap md {:text text-fn :cache c :stats s-nil})
        (is (= 2 @calls) "nil :cap-version never caches :text")
        (is (zero? (:hits @s-nil 0)))
        (reset! calls 0)
        (ui/render snap md {:text text-fn :cache c :cap-version 1 :stats s-v1a})
        (ui/render snap md {:text text-fn :cache c :cap-version 1 :stats s-v1b})
        (is (= 1 @calls) "non-nil :cap-version caches :text across draws")
        (is (= 1 (:hits @s-v1b 0)))
        (is (str/includes? (:html (ui/render snap md {:text text-fn :cache c :cap-version 2 :stats s-v2})) "Heading"))
        (is (= 2 @calls) "bumped :cap-version invalidates :text cache")))
    (testing "an application's capability that says its answers arrive is gated the same way"
      (ui/capability! :zz-arriving "(fn []) -> something whoever draws fetches"
                      (fn [env] (fn [] (when-let [f (:zz-arriving (:given env))] (f))))
                      {:arrives? true})
      (ui/register! :zz-arrival {:kind :island :doc "what arrived" :props {} :needs #{:zz-arriving}
                                 :render (fn [{:keys [zz-arriving]} _ _] (str "<p>" (or (zz-arriving) "nothing yet") "</p>"))})
      (try
        (let [c     (ui/make-output-cache)
              d     {:ui/title "A" :ui/layout [:zz-arrival]}
              calls (atom 0)
              held  (atom nil)
              f     (fn [] (swap! calls inc) @held)]
          (ui/render snap d {:zz-arriving f :cache c})
          (ui/render snap d {:zz-arriving f :cache c})
          (is (= 2 @calls) "no :cap-version: never kept")
          (reset! calls 0)
          (is (str/includes? (:html (ui/render snap d {:zz-arriving f :cache c :cap-version 0})) "nothing yet"))
          (ui/render snap d {:zz-arriving f :cache c :cap-version 0})
          (is (= 1 @calls) "kept while the drawing holds the same answers")
          (reset! held "arrived")
          (is (str/includes? (:html (ui/render snap d {:zz-arriving f :cache c :cap-version 1})) "arrived")
              "what was drawn before it arrived is not what is shown after")
          (testing "and so is a view an inspector finds: the inspector does not name what its views need"
            (let [c2  (ui/make-output-cache)
                  lib {:zz-arrival-view {:presents :entity :title "Arrival" :order 1
                                         :props {:object {:type :object :required true}}
                                         :layout [:zz-arrival]}}
                  ins {:ui/title "I" :ui/state {:o "ada"} :ui/layout [:inspector {:slot :o}]}]
              (reset! held nil)
              (is (str/includes? (:html (ui/render snap ins {:zz-arriving f :cache c2 :library lib :cap-version 0})) "nothing yet"))
              (reset! held "arrived")
              (is (str/includes? (:html (ui/render snap ins {:zz-arriving f :cache c2 :library lib :cap-version 1})) "arrived")))))
        (finally (swap! ui/registry dissoc :zz-arrival)
                 (swap! ui/capabilities dissoc :zz-arriving))))))

(deftest a-pane-tree-leaves-out-the-panes-its-caller-holds
  (adapt!)
  (let [doc {:ui/title "Rec"
             :ui/state {:a "ada" :b "grace"}
             :ui/sources {:qa {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :a]]]}
                          :qb {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :b]]]}}
             :ui/layout [:stack
                         [:row
                          [:table {:source :qa :title "A"}]
                          [:table {:source :qb :title "B"}]]
                         [:region {:name "aside"} [:label {:source :qa} "Side:"]]]}
        snap   {:db db :schema {}}
        cache  (ui/make-output-cache)
        plain  (fn plain [x] ; a tree without what only a record says
                 (cond (map? x)    (into {} (for [[k v] (dissoc x "uid" "token")] [k (plain v)]))
                       (vector? x) (mapv plain x)
                       :else x))
        held   (fn held [x acc] ; {uid [token pane]} of every pane in a tree
                 (cond (map? x)    (reduce #(held %2 %1)
                                           (if (get x "token") (assoc acc (get x "uid") [(get x "token") x]) acc)
                                           (vals (dissoc x "props")))
                       (vector? x) (reduce #(held %2 %1) acc x)
                       :else acc))
        put    (fn put [x has] ; each pane left out put back
                 (cond (and (map? x) (get x "reuse")) (second (has (get x "uid")))
                       (map? x)    (into {} (for [[k v] x] [k (put v has)]))
                       (vector? x) (mapv #(put % has) x)
                       :else x))]
    (testing "asked for no tokens, a tree says none (and is the tree it always was)"
      (let [t (ui/panes snap doc {:cache cache})]
        (is (empty? (held (get t "root") {})))
        (testing "with them, it is the same tree, each pane saying its uid and token"
          (let [r (ui/panes snap doc {:cache cache :known-tokens {}})]
            (is (= (get t "root") (plain (get r "root"))))
            (is (= "root" (get-in r ["root" "uid"])))
            (is (string? (get-in r ["root" "token"])))
            (is (= ["aside"] (get r "regions")))))
        (testing "and the tree with none is still what the cache gives one asked for with none"
          (is (= t (ui/panes snap doc {:cache cache}))))))
    (testing "a pane the caller holds is left out, wherever it is; one that changed is sent"
      (let [r1    (ui/panes snap doc {:cache cache :known-tokens {}})
            has   (held (get r1 "root") {})
            known (into {} (for [[uid [tok]] has] [uid tok]))
            r2    (ui/panes snap doc {:state {:b "ada"} :cache cache :known-tokens known})
            kids  (get-in r2 ["root" "children"])]
        (is (nil? (get-in r2 ["root" "reuse"])) "the root reads :b through its row")
        (is (= {"reuse" true} (select-keys (get-in kids [0 "children" 0]) ["reuse" "tag"])) "the table of :a")
        (is (= "table" (get-in kids [0 "children" 1 "tag"])) "the table of :b is drawn again")
        (is (true? (get-in kids [1 "reuse"])) "the region")
        (is (= ["aside"] (get r2 "regions")) "a region left out is still named")
        (is (= (get (ui/panes snap doc {:state {:b "ada"}}) "root")
               (plain (put (get r2 "root") has)))
            "what was left out put back, it is the tree drawn whole")
        (testing "nothing changed: the whole tree is one the caller holds"
          (is (= {"uid" "root" "token" (get known "root") "reuse" true}
                 (get (ui/panes snap doc {:cache cache :known-tokens known}) "root"))))
        (testing "a token the server would not give is not believed"
          (is (nil? (get-in (ui/panes snap doc {:cache cache :known-tokens (assoc known "root" "0:0")})
                            ["root" "reuse"]))))))))

(deftest render-records-and-incremental-reuse
  (adapt!)
  (let [doc {:ui/title "Rec"
             :ui/state {:a "ada" :b "grace"}
             :ui/sources {:qa {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :a]]]}
                          :qb {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :b]]]}}
             :ui/layout [:stack
                         [:row
                          [:table {:source :qa :title "A"}]
                          [:table {:source :qb :title "B"}]]
                         [:region {:name "aside"} [:label {:source :qa} "Side:"]]]}
        snap  {:db db :schema {}}
        cache (ui/make-output-cache)
        wrap  #(str "<div class=\"ui-root\">" % "</div>")
        collect-html (fn collect [rec acc]
                       (let [acc (if-let [t (get rec "token")]
                                   (assoc acc [(get rec "uid") t] (ui/record->html rec (fn [u k] (get acc [u k]))))
                                   acc)]
                         (reduce #(collect %2 %1) acc (get rec "children"))))]
    (testing "render-records reconstructs byte-identical HTML and emits reuse stubs for known tokens"
      (let [r1    (ui/render-records snap doc {:state {:a "ada" :b "grace"} :cache cache})
            full1 (:html (ui/render snap doc {:state {:a "ada" :b "grace"}}))
            by-uk (collect-html (:records r1) {})]
        (is (= full1 (wrap (ui/record->html (:records r1)))))
        (is (= (:regions (ui/render snap doc {:state {:a "ada" :b "grace"}})) (:regions r1)))
        (let [known (into {} (map (fn [[[u t] _]] [u t]) by-uk))
              orig  co.fwoar.moldable.graph/execute
              runs  (atom 0)]
          (with-redefs [co.fwoar.moldable.graph/execute (fn [& args] (swap! runs inc) (apply orig args))]
            ;; Only :b changes -> "0.0" (:qa table) and "1" (:region) emit reuse stubs, only 1 query runs!
            (let [r2     (ui/render-records snap doc {:state {:a "ada" :b "ada"} :cache cache :known-tokens known})
                  kids   (get-in r2 [:records "children"])
                  row-ch (get-in kids [0 "children"])]
              (is (= 1 @runs))
              (is (true? (get-in row-ch [0 "reuse"])))
              (is (true? (get-in kids [1 "reuse"])))
              (is (not (get-in row-ch [1 "reuse"])))
              (is (= (:html (ui/render snap doc {:state {:a "ada" :b "ada"}}))
                     (wrap (ui/record->html (:records r2) (fn [u k] (get by-uk [u k]))))))
              (is (= (:regions (ui/render snap doc {:state {:a "ada" :b "ada"}}))
                     (:regions r2))))
            ;; Unchanged root returns root-level reuse stub immediately with 0 queries
            (reset! runs 0)
            (let [r2    (ui/render-records snap doc {:state {:a "ada" :b "ada"} :cache cache})
                  known2 (into {} (map (fn [[[u t] _]] [u t]) (collect-html (:records r2) by-uk)))
                  r3    (ui/render-records snap doc {:state {:a "ada" :b "ada"} :cache cache :known-tokens known2})]
              (is (= 0 @runs))
              (is (true? (get-in r3 [:records "reuse"])))
              (is (= (:html (ui/render snap doc {:state {:a "ada" :b "ada"}}))
                     (wrap (ui/record->html (:records r3) (fn [u k] (get (collect-html (:records r2) by-uk) [u k])))))))))))))

;; ticket:950f4105 — the cache is shared by every client of a document, so what it keeps
;; of a record says nothing of what one client held when it was drawn
(deftest a-pane-kept-is-not-answered-with-the-nodes-html
  ;; (ticket:4013b1a2) a component that makes its pane may take a child's pane and draw
  ;; the same child: kept under one name, the HTML drawn last was given as the child's
  ;; pane the next time the child was kept and what holds it was made again
  (adapt!)
  (try
    (ui/register! :zz-both {:kind :container :doc "its children's panes, and what they draw"
                            :props {:object {:type :object}}
                            :render (fn [{:keys [draw]} _ children] (apply str (map draw children)))
                            :pane (fn [{:keys [draw pane]} _ children]
                                    {"children" (mapv pane children) "drawn" (mapv draw children)})})
    (let [snap  {:db db :schema {}}
          doc   {:ui/title "t" :ui/state {:who nil}
                 :ui/layout [:zz-both {:object [:state :who]} [:text "one"] [:heading "two"]]}
          tree  (fn [opts who] (get (ui/panes snap doc (assoc opts :state {:who who})) "root"))
          cache (ui/make-output-cache)]
      (is (every? map? (get (tree {} "ada") "children")))
      (is (every? string? (get (tree {} "ada") "drawn")))
      ;; (the slot the container reads changes each time: it is made again, its children kept)
      (doseq [who ["ada" "grace" "ada" "alan"]]
        (is (= (tree {} who) (tree {:cache cache} who)) (str "the tree kept is the tree made, for " who))))
    (finally (swap! ui/registry dissoc :zz-both))))

(deftest a-cached-record-holds-no-clients-stubs
  (adapt!)
  (let [doc   {:ui/title "Rec"
               :ui/state {:a "ada" :b "grace"}
               :ui/sources {:qa {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                                 :inputs [[:object [:state :a]]]}
                            :qb {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                                 :inputs [[:object [:state :b]]]}}
               :ui/layout [:stack
                           [:row
                            [:table {:source :qa :title "A"}]
                            [:table {:source :qb :title "B"}]]
                           [:region {:name "aside"} [:label {:source :qa} "Side:"]]]}
        snap  {:db db :schema {}}
        cache (ui/make-output-cache)
        wrap  #(str "<div class=\"ui-root\">" % "</div>")
        tokens (fn tokens [rec] (cond-> (into {} (map tokens) (get rec "children"))
                                  (get rec "token") (assoc (get rec "uid") (get rec "token"))))
        stubs  (fn stubs [rec] (if (get rec "reuse") [(get rec "uid")] (mapcat stubs (get rec "children"))))
        moved  {:a "ada" :b "ada"}
        full   (:html (ui/render snap doc {:state moved}))
        ;; one client draws, then draws again holding what it was sent: its parents are
        ;; drawn anew around the stubs of what it holds
        mine   (tokens (:records (ui/render-records snap doc {:state {:a "ada" :b "grace"} :cache cache})))
        again  (:records (ui/render-records snap doc {:state moved :cache cache :known-tokens mine}))]
    (is (seq (stubs again)) "the first client is sent stubs for what it holds")
    (testing "a client that holds nothing is sent nothing to reuse"
      (let [{:keys [records regions]} (ui/render-records snap doc {:state moved :cache cache})]
        (is (empty? (stubs records)))
        (is (= full (wrap (ui/record->html records))))
        (is (= (:regions (ui/render snap doc {:state moved})) regions))))
    (testing "a client that holds something else is sent stubs for that alone"
      (let [theirs  {"0.0" (get mine "0.0")}
            records (:records (ui/render-records snap doc {:state moved :cache cache :known-tokens theirs}))]
        (is (= ["0.0"] (stubs records)))))
    (testing "and the first client, asking again, is still sent its own"
      (let [held    (merge mine (tokens again))
            records (:records (ui/render-records snap doc {:state moved :cache cache :known-tokens held}))]
        (is (true? (get records "reuse")))))))

(deftest clim-incremental-redisplay-conformance-and-benchmark
  (adapt!)
  (let [doc {:ui/title "CLIM Benchmark Dashboard"
             :ui/state {:a "ada" :b "grace" :c "ada" :d "grace"}
             :ui/sources {:sa {:query '[:find ?n ?y :in $ ?p :where [?p :person/name ?n] [?p :person/born ?y]]
                               :inputs [[:object [:state :a]]]}
                          :sb {:query '[:find ?n ?y :in $ ?p :where [?p :person/name ?n] [?p :person/born ?y]]
                               :inputs [[:object [:state :b]]]}
                          :sc {:query '[:find ?w ?y :in $ ?p :where [?w :work/author ?p] [?w :work/year ?y]]
                               :inputs [[:object [:state :c]]]}
                          :sd {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]]
                               :inputs [[:object [:state :d]]]}}
             :ui/layout [:stack
                         [:row
                          [:table {:source :sa :title "Panel A"}]
                          [:table {:source :sb :title "Panel B"}]]
                         [:row
                          [:list {:source :sc}]
                          [:stat {:source :sd :label "Name"}]]
                         [:region {:name "summary"} [:label {:source :sa} "Summary:"]]]}
        snap  {:db db :schema {}}
        cache (ui/make-output-cache)
        wrap  #(str "<div class=\"ui-root\">" % "</div>")
        collect-html (fn collect [rec acc]
                       (let [acc (if-let [t (get rec "token")]
                                   (assoc acc [(get rec "uid") t]
                                          (ui/record->html rec (fn [u k] (get acc [u k]))))
                                   acc)]
                         (reduce #(collect %2 %1) acc (get rec "children"))))
        init-state {:a "ada" :b "grace" :c "ada" :d "grace"}
        r0         (ui/render-records snap doc {:state init-state :cache cache})
        _          (ui/panes snap doc {:state init-state :cache cache})
        steps      (vec (for [i (range 24)]
                          (let [slot (nth [:a :b :c :d] (mod i 4))
                                val  (if (even? (quot i 4)) "grace" "ada")]
                            [slot val])))]
    (testing "24 single-slot redisplays match uncached render, panes, and records with <35% query runs"
      (let [orig        co.fwoar.moldable.graph/execute
            runs-cached (atom 0)
            runs-fresh  (atom 0)
            by-uk       (atom (collect-html (:records r0) {}))
            state       (atom init-state)]
        (doseq [[slot val] steps]
          (let [st         (swap! state assoc slot val)
                known      (into {} (map (fn [[[u t] _]] [u t]) @by-uk))
                uncached-r (with-redefs [co.fwoar.moldable.graph/execute
                                         (fn [& args] (swap! runs-fresh inc) (apply orig args))]
                             (ui/render snap doc {:state st}))
                uncached-p (ui/panes snap doc {:state st})
                cached-rec (with-redefs [co.fwoar.moldable.graph/execute
                                         (fn [& args] (swap! runs-cached inc) (apply orig args))]
                             (ui/render-records snap doc {:state st :cache cache :known-tokens known}))
                cached-r   (ui/render snap doc {:state st :cache cache})
                cached-p   (ui/panes snap doc {:state st :cache cache})]
            (is (= (:html uncached-r) (:html cached-r)))
            (is (= (:regions uncached-r) (:regions cached-r)))
            (is (= uncached-p cached-p))
            (is (= (:html uncached-r)
                   (wrap (ui/record->html (:records cached-rec)
                                          (fn [u k] (get @by-uk [u k]))))))
            (swap! by-uk #(collect-html (:records cached-rec) %))))
        (is (< @runs-cached (* 0.35 @runs-fresh))
            (format "expected cached query runs (%d) < 35%% of uncached (%d)"
                    @runs-cached @runs-fresh))))
    (testing "benchmark: cached incremental redisplay outperforms uncached full redraw"
      (let [bench-cache (ui/make-output-cache)
            _      (ui/render snap doc {:state init-state :cache bench-cache})
            _      (dotimes [_ 8]
                     (ui/render snap doc {:state (assoc init-state :b "ada") :cache bench-cache})
                     (ui/render snap doc {:state (assoc init-state :b "grace") :cache bench-cache}))
            iters  48
            states (mapv (fn [i] (assoc init-state :b (if (even? i) "ada" "grace")))
                         (range iters))
            t0     (System/nanoTime)
            _      (doseq [st states]
                     (ui/render snap doc {:state st}))
            t1     (System/nanoTime)
            _      (doseq [st states]
                     (ui/render snap doc {:state st :cache bench-cache}))
            t2     (System/nanoTime)
            uncached-ns (- t1 t0)
            cached-ns   (- t2 t1)]
        (is (pos? cached-ns))
        (is (<= cached-ns uncached-ns)
            (format "expected cached (%d ns) <= uncached (%d ns)" cached-ns uncached-ns))))))

(deftest an-or-branch-of-tests-only-is-refused
  ;; datascript filters by such a branch; Datahike drops an or-join's tests without an
  ;; error and fails on a plain or's (ticket:65dab61e), so `check` refuses both
  (let [doc      (fn [where]
                   {:ui/title "Shows"
                    :ui/state {:venue nil}
                    :ui/sources {:shows {:query (into '[:find ?s ?v :in $ ?chosen :where [?s :show/venue ?v]] where)
                                         :inputs [[:optional [:state :venue]]]}}
                    :ui/layout [:table {:source :shows}]})
        problems (fn [where] (filter #(= [:ui/sources :shows :query] (:path %)) (ui/check (doc where) nil)))]
    (is (= 2 (count (problems '[(or-join [?v ?chosen] [(nil? ?chosen)] [(= ?v ?chosen)])]))))
    (is (= 2 (count (problems '[(or [(nil? ?chosen)] [(= ?v ?chosen)])]))))
    (is (= 1 (count (problems '[(not-join [?v] (or [?v :venue/closed true] (not [?v :venue/open true])))])))
        "found however deep; a negation binds nothing")
    (is (empty? (problems '[[(nil? ?chosen) ?none] [(= ?v ?chosen) ?same] [(or ?none ?same)]]))
        "the portable form: each test's result bound, the two combined")
    (is (empty? (problems '[(or-join [?v ?chosen] (and [?v :venue/in ?chosen] [(some? ?chosen)]) [?chosen :venue/in ?v])]))
        "a branch that binds by a pattern may test too")
    (is (empty? (problems '[(or [?v :venue/open true] (open ?v))])) "a rule's call binds")))

(deftest a-button-acts-on-what-a-slot-holds
  ;; an argument of a button's command written [:state slot] is what the slot holds when
  ;; the button is drawn — so a view's button acts on the object the view presents
  (let [doc  {:ui/title "Task"
              :ui/state {:task nil}
              :ui/layout [:button {:command [:change [:state :task] ":task/status" "open" "doing"] :label "Start"}]}
        html (fn [state] (:html (ui/render {:db (d/empty-db) :schema {}} doc {:state state})))]
    (is (empty? (ui/check doc nil)))
    (is (str/includes? (html {:task "task:a"})
                       "data-command=\"[&quot;change&quot;,&quot;task:a&quot;,"))
    (is (str/includes? (html {}) "[&quot;change&quot;,null,") "an empty slot gives the command nothing to act on")))

(deftest a-command-says-when-it-is-enabled
  ;; ticket:47c5e005: the operations the session must hold, and a query over the state
  (adapt!)
  (let [doc {:ui/title "People"
             :ui/state {:who nil}
             :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
             :ui/commands {:pick   {:doc "Choose" :args [[:who :person]] :do [[:set :who :who]]}
                           :rename {:doc "Rename" :args [] :do [[:clear :who]] :ops ["edit"] :key "r"}
                           ;; only where the one chosen knows somebody
                           :visit  {:doc "Visit whom they know" :args [] :do [[:clear :who]]
                                    :when {:enabled-by "Choose someone who knows another." :query '[:find ?k . :in $ ?p :where [?p :person/knows ?k]]
                                           :inputs [[:state :who]]}}
                           :always {:doc "Any time" :args [] :do [[:clear :who]]
                                    :when {:query '[:find ?p . :where [?p :person/name "Ada"]] :enabled-by "Add Ada."}}}
             :ui/translators [{:from :person :gesture :select :command [:pick :object]}
                              {:from :person :gesture :menu :command [:rename]}
                              {:from :person :gesture :menu :command [:visit]}]
             :ui/layout [:table {:source :people}]}
        snap {:db db :schema {}}
        table (ui/table doc db)
        ada   {:type "person" :object "ada"}
        menu  (fn [env] (set (map #(first (get-in % [:t "command"])) (interact/menu-items env ada))))]
    (testing "the document checks; a malformed :ops or :when is a problem, as is a slot it has not"
      (is (empty? (ui/check doc nil)))
      (is (= [[:ui/commands :rename :ops]]
             (map :path (ui/check (assoc-in doc [:ui/commands :rename :ops] "edit") nil))))
      (is (= [[:ui/commands :visit :when]]
             (map :path (ui/check (assoc-in doc [:ui/commands :visit :when] "sometimes") nil))))
      (is (= [[:ui/commands :visit :when :inputs]]
             (map :path (ui/check (assoc-in doc [:ui/commands :visit :when :inputs] [[:state :nobody]]) nil)))))
    (testing "the table says what a command needs, and keeps its query"
      (is (= ["edit"] (get-in table ["commands" "rename" "ops"])))
      (is (true? (get-in table ["commands" "visit" "tested"])))
      (is (not (contains? (get-in table ["commands" "visit"]) "when")) "the query stays on the server")
      (is (not (contains? table "ops")) "what the session may do is not said unless the application says it")
      (is (= ["ask" "read"] (get (binding [ui/*operations* ["read" "ask"]] (ui/table doc db)) "ops"))))
    (testing "a :when is answered for a state: a query over what the slots hold"
      (is (= {"always" true} (ui/enabled-commands snap doc {})) "an empty slot: it does not apply")
      (is (= {"always" true "visit" true} (ui/enabled-commands snap doc {:who "ada"})))
      (is (= {"always" true "visit" true} (ui/enabled-commands snap doc {"who" "ada"})) "a state as a port sends it")
      (is (= {"always" true} (ui/enabled-commands snap doc {:who "grace"})) "Grace knows nobody")
      (is (= {"commands" {"always" true "visit" true}} (ui/applicable snap doc [] nil {"who" "ada"}))
          "answered where the tested translators are")
      (is (= {} (ui/applicable snap doc ["ada"] nil)) "and not where no state is given")
      (is (= {"commands" {"always" true "visit" true}} (get (ui/panes snap doc {:state {:who "ada"}}) "tested"))
          "a drawing comes with the answer for its state"))
    (testing "every port asks the one predicate"
      (let [env (fn [ops tested] (cond-> {:table (cond-> table ops (assoc "ops" ops)) :context "command" :tested tested}))]
        (is (interact/enabled? (env nil {}) "rename") "where the session's operations are not said, nothing is held back")
        (is (interact/enabled? (env ["read" "edit"] {}) "rename"))
        (is (not (interact/enabled? (env ["read"] {}) "rename")))
        (is (interact/enabled? {:table (assoc table "ops" ["read"]) :ops ["edit"] :tested {}} "rename")
            "what the host says the session may do outranks the table")
        (is (not (interact/enabled? (env nil {}) "visit")) "a :when not yet answered does not hold")
        (is (interact/enabled? (env nil {"commands" {"visit" true}}) "visit"))
        (is (interact/enabled? (env ["read"] {}) "pick") "a command that says nothing is always enabled")
        (is (interact/enabled? (env ["read"] {}) "no-such-command"))
        (is (= ["rename" "visit"] (filter #{"rename" "visit" "pick" "always"} (interact/disabled (env ["read"] {"commands" {"always" true}})))))
        (testing "a translator to a command that is not enabled does not apply"
          (is (= #{"pick" "rename" "visit" "open" "describe" "open-window" "inspect" "explore"}
                 (menu (env ["edit"] {"commands" {"visit" true}}))))
          (is (= #{"pick" "open" "describe" "open-window" "inspect" "explore"} (menu (env ["read"] {})))))
        (testing "and it has no key"
          (is (= "rename" (interact/keyed-command (env ["edit"] {}) "r" [] false)))
          (is (nil? (interact/keyed-command (env ["read"] {}) "r" [] false)))
          (is (= "rename" (interact/keyed-command table "r" [] false)) "a bare table, as before"))))))

(deftest a-views-scope-leaves-nothing-out
  ;; ticket:5b66bfa3: what cce80df5 left — several elements at the root, what is drawn
  ;; elsewhere, an island's presentations, a drop, a button's label
  (adapt!)
  (ui/register! :test-pair {:kind :island :doc "two elements side by side, and a void one" :props {}
                            :render (fn [_ _ _] "<p>a <b>b</b></p><br><script>if (a </b) {}</script><p class=\"x\">c</p>")})
  (try
    (let [cmd     {:hail {:doc "Hail them" :args [[:who :person]] :do [[:describe :who]]}}
          pair    {:presents :person :props {:object {:type :object}} :commands cmd :layout [:test-pair]}
          around  {:presents :person :props {:object {:type :object}}
                   :commands cmd
                   :translators [{:from :person :gesture :drop :onto :person :command [:hail :object]}]
                   :layout [:stack
                            [:test-pair]
                            [:button {:command [:hail [:prop :object]]}]
                            [:button {:command [:open [:prop :object]]}]
                            [:region {:name "aside"} [:heading {:level 3} "beside"] [:person-pair {:object [:prop :object]}]]]}
          library {:person-pair pair :person-around around}
          doc     {:ui/title "People" :ui/layout [:person-around {:object "ada"}]}
          snap    {:db db :schema {}}
          drawn   (-> (ui/render snap doc {:library library}) (update :html bare) (update :regions update-vals bare))
          tree    (ui/panes snap doc {:library library})
          kids    (get-in tree ["root" "children"])]
      (is (empty? (ui/check doc library)))
      (testing "every element at the top of what a view's root drew says the view"
        (is (str/includes? (:html drawn)
                           (str "<p data-scope=\"person-pair\">a <b>b</b></p><br data-scope=\"person-pair\">"
                                "<script data-scope=\"person-pair\">if (a </b) {}</script><p data-scope=\"person-pair\" class=\"x\">c</p>"))
            "in a :region, where the inner view is the root of its own drawing")
        (is (str/includes? (:html drawn) "<div data-scope=\"person-around\" class=\"ui-stack\"><p>a <b>b</b></p><br><script>")
            "one element: as before, and nothing inside it is marked"))
      (testing "what a view draws elsewhere says the views it was drawn in"
        (is (= (str "<h3 data-scope=\"person-around\">beside</h3>"
                    "<p data-scope=\"person-pair person-around\">a <b>b</b></p><br data-scope=\"person-pair person-around\">"
                    "<script data-scope=\"person-pair person-around\">if (a </b) {}</script>"
                    "<p data-scope=\"person-pair person-around\" class=\"x\">c</p>")
               (get (:regions drawn) "aside"))))
      (testing "an island's pane says the views its presentations are in"
        (is (string? (get (nth kids 0) "html")))
        (is (= ["person-around"] (get (nth kids 0) "views")))
        (is (= ["person-pair" "person-around"] (get-in (nth kids 3) ["children" 1 "views"]))
            "innermost first, each once")
        (is (not (contains? (get-in (ui/panes snap {:ui/layout [:test-pair]} {}) ["root"]) "views"))
            "in no view: no key"))
      (testing "a button for a view's command is labelled by the name the view gives it"
        (is (= "hail" (get-in (nth kids 1) ["gadget" "label"])))
        (is (= ["person-around.hail" "ada"] (get-in (nth kids 1) ["gadget" "activate"])))
        (is (= "open" (get-in (nth kids 2) ["gadget" "label"])) "any other by its name")
        (is (str/includes? (:html drawn) ">hail</button>")))
      (testing "a view's :drop translator applies to a drop made inside the view"
        (let [table  (ui/table doc db library)
              env    {:table table :context "command" :tested {}}
              ada    {:type "person" :object "ada"}
              grace  {:type "person" :object "grace"}
              in     #(assoc % :views ["person-around"])
              runs   (fn [dragged target] (map #(get-in % [:t "command"]) (interact/drops env dragged target)))]
          (is (= [["person-around.hail" "object"]] (runs (in ada) (in grace))))
          (is (empty? (runs (in ada) grace)) "let go outside the view")
          (is (empty? (runs ada (in grace))) "dragged from outside it")
          (is (interact/drop-target? table (in grace)))
          (is (not (interact/drop-target? table grace)) "outside the view nothing offers a drop")
          (is (not (interact/drop-target? table (assoc grace :views ["person-pair"]))) "nor inside another view")
          (is (interact/drop-target? (update table "translators" conj {"gesture" "drop" "onto" "person" "from" "person"}) grace)
              "a document's is as it was"))))
    (finally (swap! ui/registry dissoc :test-pair))))

(deftest a-disabled-gadget-is-drawn-disabled
  ;; ticket:91b3073d: the first paint shows it, with no script — the marks are the
  ;; ones the browser's command loop makes, so it takes them away again
  (adapt!)
  (let [doc  {:ui/title "People"
              :ui/state {:who nil}
              :ui/commands {:rename {:doc "Rename" :args [] :do [[:clear :who]] :ops ["edit"]}
                            :visit  {:doc "Visit" :args [] :do [[:clear :who]]
                                     :when {:enabled-by "Choose someone who knows another." :query '[:find ?k . :in $ ?p :where [?p :person/knows ?k]]
                                            :inputs [[:state :who]]}}
                            :pick   {:doc "Choose" :args [] :do [[:clear :who]]}}
              :ui/layout [:stack
                          [:button {:command [:rename] :label "Rename"}]
                          [:button {:command [:visit] :label "Visit"}]
                          [:button {:command [:pick] :label "Pick"}]]}
        snap {:db db :schema {}}
        html (fn [ops state] (binding [ui/*operations* ops] (:html (ui/render snap doc {:state state}))))
        button (fn [h label] (let [end (str/index-of h (str ">" label "<"))]
                               (subs h (str/last-index-of h "<button" end) end)))
        off? (fn [h label] (str/includes? (button h label) " data-command-disabled=\"\" aria-disabled=\"true\" disabled"))]
    (testing "by the session's operations and by the state"
      (let [h (html ["read"] {})]
        (is (off? h "Rename")) (is (off? h "Visit")) (is (not (off? h "Pick")))
        (is (str/includes? (button h "Rename") "class=\"ui-button ui-disabled\"") "the class follows its own"))
      (let [h (html ["read" "edit"] {:who "ada"})]
        (is (not (off? h "Rename"))) (is (not (off? h "Visit")))
        (is (not (str/includes? h "ui-disabled"))))
      (is (not (off? (html nil {}) "Rename")) "where the session's operations are not said, nothing is held back")
      (is (off? (html nil {}) "Visit")))
    (testing "the marks, on what a component drew"
      (let [mark #(ui/disabled-html % ["go" "v.w"])]
        (is (= "<a data-command=\"[&quot;go&quot;,1]\" data-command-disabled=\"\" aria-disabled=\"true\" class=\"ui-disabled\">x</a>"
               (mark "<a data-command=\"[&quot;go&quot;,1]\">x</a>")) "not a control: no `disabled`")
        (is (= "<input class=\"ui-disabled\" data-value-command=\"[&quot;v.w&quot;]\" data-command-disabled=\"\" aria-disabled=\"true\" disabled/>"
               (mark "<input class=\"\" data-value-command=\"[&quot;v.w&quot;]\"/>")))
        ;; (what is drawn for a command's sake alone — a toolbar's item — is drawn disabled
        ;; as any gadget is: facts#6caa95e8)
        (is (= "<button hidden data-when-command=\"go\" data-command=\"[&quot;go&quot;]\" data-command-disabled=\"\" aria-disabled=\"true\" class=\"ui-disabled\" disabled>x</button>"
               (mark "<button hidden data-when-command=\"go\" data-command=\"[&quot;go&quot;]\">x</button>")))
        (doseq [same ["<button data-command=\"[&quot;gone&quot;]\">x</button>"
                      "<button disabled data-command=\"[&quot;go&quot;]\">x</button>"
                      "<p title=\"data-command=&quot;[&amp;quot;go&amp;quot;]&quot;\">x</p>"]]
          (is (= same (mark same))))
        (is (= (mark "<i><b data-command=\"[&quot;go&quot;]\">x</b></i>")
               (mark (mark "<i><b data-command=\"[&quot;go&quot;]\">x</b></i>"))) "marked once")
        (is (str/includes? (mark "<button title=\"is disabled now\" data-form-command=\"[&quot;go&quot;]\">x</button>")
                           " disabled>") "a value is not an attribute")))
    (testing "a kept drawing is the drawing of what was enabled"
      (let [cache (ui/make-output-cache)
            draw  (fn [ops] (binding [ui/*operations* ops] (:html (ui/render snap doc {:state {} :cache cache :doc-key "d"}))))]
        (is (off? (draw ["read"]) "Rename"))
        (is (not (off? (draw ["read" "edit"]) "Rename")) "not the record kept for another session")
        (is (off? (draw ["read"]) "Rename"))))
    (testing "the records and the panes' islands say it as the page does"
      (binding [ui/*operations* ["read"]]
        (is (= (:html (ui/render snap doc {}))
               (str "<div class=\"ui-root\">" (ui/record->html (:records (ui/render-records snap doc {}))) "</div>")))))))

(deftest a-document-as-of-a-moment-is-never-drawn-over-the-present
  (let [db   (d/db-with (d/empty-db) [{:thing/name "now"}])
        doc  {:ui/title "t" :ui/state {:when nil} :ui/as-of :when
              :ui/sources {:all {:query '[:find ?n :where [_ :thing/name ?n]]}}
              :ui/layout [:table {:source :all}]}
        now  {:db db :schema {}}
        html (fn [snap state] (:html (ui/render snap doc {:state state})))
        pane (fn [snap state] (ui/panes snap doc {:state state}))]
    (is (empty? (ui/check doc nil)) "a slot of its state")
    (is (seq (ui/check (assoc doc :ui/as-of :nowhere) nil)) "and no other")
    (testing "no moment: the present"
      (is (str/includes? (html now {}) "now"))
      (is (get (pane now {}) "root")))
    (testing "a moment, and a graph that is not of it: the problem, on every side"
      (doseq [state [{:when "=2026-12-01"} {:when "abc1234"}]]
        (let [h (html now state)]
          (is (str/includes? h "only the present is held here"))
          (is (not (str/includes? h ">now<"))))
        (is (nil? (get (pane now state) "root")))
        (is (seq (get (pane now state) "problems"))))
      (is (= (:problems (ui/render now doc {:state {:when "=2026-12-01"}}))
             (:problems (ui/render-records now doc {:state {:when "=2026-12-01"}})))))
    (testing "a graph that says it is of that moment is drawn"
      (is (str/includes? (html (assoc now :as-of "2026-12-01") {:when "=2026-12-01"}) "now")))))

(deftest a-menu-changes-what-an-object-holds
  (adapt!)
  (let [doc  {:ui/state   {:task "task:a"}
              :ui/sources {:statuses {:query '[:find ?v :where [_ :person/name ?v]]}
                           :status   {:query '[:find ?v :where [?e :person/id "ada"] [?e :person/name ?v]]}
                           :none     {:query '[:find ?v :where [?e :person/id "zz"] [?e :person/name ?v]]}}
              :ui/layout  [:stack
                           [:menu {:source :statuses :current :status
                                   :command [:change [:state :task] ":task/status"]}]]}
        html (fn [doc] (:html (ui/render {:db db :schema {}} doc {:state (:ui/state doc)})))]
    (testing "choosing runs the command, given what is held now and then the choice"
      (is (str/includes? (html doc) "data-value-command=\"[&quot;change&quot;,&quot;task:a&quot;,"))
      (is (str/includes? (html doc) "&quot;Ada&quot;]\"")))
    (testing "it begins on what is held now, with no empty choice"
      (is (str/includes? (html doc) "<option value=\"Ada\" selected>"))
      (is (not (str/includes? (html doc) ">—</option>"))))
    (testing "holding nothing, it begins on an empty choice and the change is from nothing"
      (let [h (html (assoc-in doc [:ui/layout 1 1 :current] :none))]
        (is (str/includes? h ">—</option>"))
        (is (str/includes? h "null]\""))))
    (testing "a menu with no command still only holds its choice"
      (is (not (str/includes? (html (update-in doc [:ui/layout 1 1] dissoc :command :current)) "data-value-command"))))))

(deftest a-tree-shows-each-object-by-its-view
  (adapt!)
  (let [library {:person-brief {:presents :person :title "Brief" :props {:object {:type :object}}
                                :sources {:name {:query '[:find ?n :in $ ?p :where [?p :person/name ?n]] :inputs [[:prop :object]]}}
                                :layout [:stat {:source :name}]}}
        doc     {:ui/title "Who knows whom"
                 :ui/sources {:known {:query '[:find ?k ?p :where [?p :person/knows ?k]]}}
                 :ui/layout [:stack
                             [:tree {:source :known}]
                             [:tree {:source :known :view "person-brief"}]
                             [:tree {:source :known :view "no-such-view"}]]}
        html    (bare (:html (ui/render {:db db :schema {}} doc {:library library})))
        kids    (get-in (ui/panes {:db db :schema {}} doc {:library library}) ["root" "children"])
        trees   (vec (re-seq #"<ul class=\"g-tree[^\"]*\">.*?</ul></li></ul>" html))]
    (is (empty? (ui/check doc library)))
    (testing "with no view named a tree is as it was: each node its link"
      (is (str/starts-with? (trees 0) "<ul class=\"g-tree\"><li><a class=\"wl g-ent\""))
      (is (nil? (get-in (nth kids 0) ["nodes" 0 "pane"]))))
    (testing "with a view named each node is that view of it, parent and child alike"
      (is (str/starts-with? (trees 1) "<ul class=\"g-tree ui-tree-views\"><li><figure class=\"dl-block ui-view ui-stat\""))
      (is (= 2 (count (re-seq #"ui-stat-value" (trees 1)))))
      (is (str/includes? (trees 1) "</figure><ul><li><figure") "the child is nested under its parent")
      (is (= "person-brief" (get-in (nth kids 1) ["nodes" 0 "view"])))
      (is (= "Ada" (get-in (nth kids 1) ["nodes" 0 "item" "title"])))
      (is (str/includes? (pr-str (get-in (nth kids 1) ["nodes" 0 "pane"])) "\"value\" \"Ada\"") "the node carries its view's pane")
      (is (= "person-brief" (get-in (nth kids 1) ["nodes" 0 "children" 0 "view"]))))
    (testing "an object with no such view keeps its link"
      (is (str/starts-with? (trees 2) "<ul class=\"g-tree ui-tree-views\"><li><a class=\"wl g-ent\""))
      (is (nil? (get-in (nth kids 2) ["nodes" 0 "pane"]))))))

(deftest a-grid-and-a-file-to-import-are-gadgets
  (adapt!)
  (testing "a grid's rows as written, made of what its cells hold"
    (let [cols [{"name" "pattern"} {"name" "fixed" "edn" true}]]
      (is (= "[[\"/x\" {:page \"index\"}] [\"/y\"]]"
             (ui/grid-value cols [["/x" "{:page \"index\"}"] ["/y" "nil"] ["" ""]]))
          "a cell of data is read; empty cells at a row's end and empty rows are left out")
      (is (= "[[\"a\" \"{:not\"]]" (ui/grid-value cols [["a" "{:not"]])) "what does not read is its text")
      (is (= "[[\"\" 3]]" (ui/grid-value cols [["" "3"]])) "an empty cell before a full one stays")
      (is (= "[]" (ui/grid-value cols [])))))
  (testing "a column of data shows a cell as it is written; the HTML is drawn from the same gadget"
    (let [doc  {:ui/title "t" :ui/layout [:grid {:as :g :columns ["a" ["b" :edn]] :rows "[[\"x\" {:k 1}]]"}]}
          snap {:db db :schema {}}
          pane (get (ui/panes snap doc {}) "root")
          html (:html (ui/render snap doc {}))]
      (is (= "control" (get pane "kind")))
      (is (= {"class" "grid" "live" "g/value" "value" "[[\"x\" {:k 1}]]"
              "columns" [{"name" "a"} {"name" "b" "edn" true}] "rows" [["x" "{:k 1}"]]}
             (get pane "gadget")))
      (is (str/includes? html "<input type=\"hidden\" class=\"ui-grid-value\" data-live=\"g/value\" value=\"[[&quot;x&quot; {:k 1}]]\" />"))
      (is (str/includes? html "<td><input type=\"text\" spellcheck=\"false\" autocomplete=\"off\" data-edn value=\"{:k 1}\" /></td>"))
      (is (str/includes? html "<button type=\"button\" class=\"ui-button ui-grid-add\" data-grid-add>+ row</button>"))))
  (testing "importing: the gadget that takes a file, and the mapping of the file held as a form"
    (let [doc    {:ui/title "t" :ui/state {:file nil} :ui/layout [:import {:slot :file}]}
          snap   {:db db :schema {}}
          answer {"file" "people.csv" "count" 2 "columns" ["name" "born"] "sample" {"name" "Ada" "born" "1815"}
                  "suggest" {"type" "person" "id" "name" "title" "name"
                             "columns" [{"column" "name" "attr" "name" "as" "string" "use" true}
                                        {"column" "born" "attr" "born" "as" "long" "use" true}]}}
          given  {:import (fn [file] (when (= file "people.csv") answer))}
          pane   (fn [state] (get (ui/panes snap doc {:state state :import (:import given)}) "root"))
          html   (fn [state] (:html (ui/render snap doc {:state state :import (:import given)})))]
      (is (= {"unsupported" true} (select-keys (get (ui/panes snap doc {}) "root") ["unsupported" "choose"]))
          "where nothing reads files (the core on a device) it says so")
      (let [p (pane {})]
        (is (= {"class" "file-chooser" "label" "Choose a file: CSV, JSON, or a kind a plugin reads…" "file" ["set-slot" "file"]}
               (get p "choose")))
        (is (nil? (get p "send"))))
      (is (= "gone.csv" (get (pane {:file "=gone.csv"}) "missing")))
      (let [p (pane {:file "=people.csv"})]
        (is (= "Another file…" (get-in p ["choose" "label"])))
        (is (= ["people.csv" 2] [(get p "file") (get p "count")]))
        (is (= [["type" "text-field" "person"] ["id" "option-pane" "name"] ["title" "option-pane" "name"]]
               (map (juxt #(get % "field") #(get % "class") #(get % "value")) (get p "head"))))
        (is (= [{"value" "name" "text" "name"} {"value" "born" "text" "born"} {"value" "#" "text" "(its row number)"}]
               (get-in p ["head" 1 "options"])))
        (is (= ["born" "1815" ["use:born" "attr:born" "as:born" "of:born" "many:born"]]
               ((juxt #(get % "column") #(get % "sample") #(map (fn [g] (get g "field")) (get % "fields"))) (get-in p ["columns" 1]))))
        (is (= "form:import/as:born" (get-in p ["columns" 1 "fields" 2 "live"])))
        (is (= ["import-data" "people.csv"] (get-in p ["send" "activate"])))
        (is (= 13 (count (get-in p ["send" "form"]))) "the button sends every field")
        (is (= {"field" "use:name" "live" "form:import/use:name" "value" true "toggle" true}
               (first (filter #(= "use:name" (get % "field")) (get-in p ["send" "form"]))))))
      (let [h (html {:file "=people.csv"})]
        (is (str/includes? h "<select data-field=\"id\"><option value=\"name\" selected>name</option><option value=\"born\">born</option><option value=\"#\">(its row number)</option></select>"))
        (is (str/includes? h "<tr><td><input type=\"checkbox\" data-field=\"use:born\" checked></td><td>born</td><td class=\"mono\">1815</td>"))
        (is (str/includes? h "<option value=\"long\" selected>long</option>"))
        (is (str/includes? h "<button class=\"ui-button\" data-form-command=\"[&quot;import-data&quot;,&quot;people.csv&quot;]\">Import</button>"))))))

(deftest a-commands-argument-is-taken-from-a-slot
  ;; ticket:44fe1cd9: an argument says the slot it is taken from where the command is
  ;; run without it — by a key, a toolbar's item, the palette
  (adapt!)
  (let [doc {:ui/title "People"
             :ui/state {:who nil :word nil}
             :ui/commands {:visit {:doc "Visit" :args [[:who :person {:slot :who}] [:note :any]]
                                   :do [[:describe :who]]}
                           :say   {:doc "Say" :args [[:word :any {:slot :word}]] :do [[:copy :word]]}}
             :ui/layout [:stack]}
        table (ui/table doc db)
        specs (get-in table ["commands" "visit" "args"])]
    (testing "written in :args, checked against the document's slots, and in the table as data"
      (is (empty? (ui/check doc nil)))
      (is (= [[:ui/commands :visit :args]]
             (map :path (ui/check (assoc-in doc [:ui/commands :visit :args 0 2] {:slot :nobody}) nil)))
          "a slot the document has not")
      (is (= [[:ui/commands :visit :args]]
             (map :path (ui/check (assoc-in doc [:ui/commands :visit :args 0 2] {:slot "who"}) nil))))
      (is (= [["who" "person" {"slot" "who"}] ["note" "any"]] specs)))
    (testing "what it lacks is what the slot holds, given as itself; an empty slot leaves it lacking"
      (is (= [{"object" "ada" "type" "person"} nil] (interact/slot-args specs [] {"who" "ada"})))
      (is (= [nil nil] (interact/slot-args specs [] {"who" nil})))
      (is (= [nil nil] (interact/slot-args specs [] {})))
      (is (= ["grace" {"value" "hello"}] (interact/slot-args specs ["grace" {"value" "hello"}] {"who" "ada"}))
          "one it was given is kept")
      (is (= [{"value" "egg"}] (interact/slot-args (get-in table ["commands" "say" "args"]) [] {"word" "=egg"}))
          "a slot holding a value: the value")
      (is (= [{"value" "plain"}] (interact/slot-args (get-in table ["commands" "say" "args"]) [] {"word" "plain"}))))
    (testing "the slot is no kind of value: a sheet's field is not found by it"
      (is (nil? (interact/arg-kind ["who" "person" {"slot" "who"}])))
      (is (= "routes" (interact/arg-kind ["r" "any" "routes"])))
      (is (= {"of" "attribute"} (interact/arg-kind ["to" "any" {"of" "attribute"}])))
      (is (= "who" (interact/arg-slot ["who" "person" {"slot" "who"}])))
      (is (nil? (interact/arg-slot ["r" "any" "routes"]))))
    (testing "a sheet is sent what the slot gave, as the ref it is"
      (is (= {"who" "ada"} (interact/supplied-args specs (interact/slot-args specs [] {"who" "ada"})))))
    (testing "the signature a port sends for a sheet may say it"
      (is (= [["who" "person" {"slot" "who"}] ["note" "any"]]
             (store/arg-specs "[[\"who\",\"person\",{\"slot\":\"who\"}],[\"note\",\"any\"]]"))))))

(deftest a-command-is-enabled-by-the-object-it-is-given
  ;; ticket:3d1df84d: a :when over [:arg name] is answered for each object, so a
  ;; view's own command is enabled by the object the view presents
  (adapt!)
  (let [card    {:presents :person :title "Card" :props {:object {:type :object :required true}}
                 ;; only one who knows somebody can be visited
                 :commands {:visit {:doc "Visit whom they know" :args [[:who :person]] :do [[:describe :who]]
                                    :when {:enabled-by "Choose someone who knows another." :query '[:find ?k . :in $ ?p :where [?p :person/knows ?k]]
                                           :inputs [[:arg :who]]}}}
                 :translators [{:from :person :gesture :menu :command [:visit :object]}]
                 :layout [:button {:command [:visit [:prop :object]] :label "Visit"}]}
        library {:person-card card}
        doc     {:ui/title "People"
                 :ui/state {:who nil :path nil}
                 :ui/sources {:people {:query '[:find ?p ?n :where [?p :person/name ?n]]}}
                 ;; a document's own, about what its slot holds where it is given nothing
                 :ui/commands {:call {:doc "Call" :args [[:who :person {:slot :who}]] :do [[:describe :who]]
                                      :when {:enabled-by "Choose someone who knows another." :query '[:find ?k . :in $ ?p :where [?p :person/knows ?k]]
                                             :inputs [[:arg :who]]}}}
                 :ui/layout [:stack
                             [:table {:source :people}]
                             [:object-view {:object [:state :who] :view "person-card"}]]}
        snap    {:db db :schema {}}
        table   (ui/table doc db library)
        env     (fn [tested state] {:table table :context "command" :tested {"commands" tested} :state state})
        ada     {:type "person" :object "ada"}
        grace   {:type "person" :object "grace"}]
    (testing "written as an input of the :when, and checked: an argument of the command, one only"
      (is (empty? (ui/check doc library)))
      (is (empty? (ui/check-composite [:person-card] :person-card card)))
      (is (= [[:ui/commands :call :when :inputs]]
             (map :path (ui/check (assoc-in doc [:ui/commands :call :when :inputs] [[:arg :nobody]]) library))))
      (is (= [[:ui/commands :call :when :inputs]]
             (map :path (ui/check (-> doc
                                      (assoc-in [:ui/commands :call :args] [[:who :person] [:whom :person]])
                                      (assoc-in [:ui/commands :call :when :inputs] [[:arg :who] [:arg :whom]]))
                                  library)))))
    (testing "the table says which argument it asks about, and keeps the query"
      (is (= {"tested" true "about" "who"}
             (select-keys (get-in table ["commands" "person-card.visit"]) ["tested" "about" "when"])))
      (is (= "who" (get-in table ["commands" "call" "about"])))
      (is (= #{"person"} (interact/asks-about table))))
    (testing "answered for each object: what the slots hold, and the objects asked about"
      (is (= {} (ui/enabled-commands snap doc {} library)) "nothing held, nothing asked about")
      (is (= {"call" {"ada" true} "person-card.visit" {"ada" true}}
             (ui/enabled-commands snap doc {:who "ada"} library)))
      (is (= {} (ui/enabled-commands snap doc {:who "grace"} library)) "Grace knows nobody")
      (is (= {"call" {"ada" true} "person-card.visit" {"ada" true}}
             (ui/enabled-commands snap doc {:path "grace|ada"} library))
          "each object of a path")
      (is (= {"call" {"ada" true} "person-card.visit" {"ada" true}}
             (ui/enabled-commands snap doc {} library ["ada" "grace" "nobody" "=egg"]))
          "the objects on the page: those of the argument's type it holds for")
      (is (= {"call" {"ada" true} "person-card.visit" {"ada" true}}
             (get (ui/applicable snap doc ["grace" "ada"] library {}) "commands"))
          "where a port asks about the objects on the page")
      (is (= {} (ui/enabled-commands {:db (d/db-with (d/empty-db {}) [{:person/id "node"}]) :schema {}} doc {} library ["node"]))
          "over a graph whose refs it cannot look up (a designer's working copy): asked about nothing, and nothing thrown")
      (is (= {"commands" {"call" {"ada" true} "person-card.visit" {"ada" true}}}
             (get (ui/panes snap doc {:state {:who "ada"} :library library}) "tested"))
          "and a drawing comes with the answer for what its slots hold"))
    (testing "the one predicate, asked of the command as written"
      (let [answers {"person-card.visit" {"ada" true} "call" {"ada" true}}
            on?     (fn [tested state command given]
                      (interact/enabled? (env tested state) (first command) (rest command) given))]
        (is (on? answers {} ["person-card.visit" "ada"] nil) "a gadget's command, with the object it gives")
        (is (not (on? answers {} ["person-card.visit" "grace"] nil)))
        (is (not (on? {} {} ["person-card.visit" "ada"] nil)) "not answered yet: it does not hold")
        (is (on? answers {} ["person-card.visit" "object"] {"object" ada}) "a name standing for a presentation")
        (is (not (on? answers {} ["person-card.visit" "object"] {"object" grace})))
        (is (on? answers {} ["person-card.visit" {"object" "ada" "type" "person"}] nil) "an object given as itself")
        (is (on? answers {} ["person-card.visit"] nil) "which object is not known yet: it is asked for, then asked about")
        (is (on? answers {"who" "ada"} ["call"] nil) "lacking it, what its slot holds")
        (is (not (on? answers {"who" "grace"} ["call"] nil)))
        (is (on? answers {"who" "grace"} ["call" "ada"] nil) "what it is given outranks the slot")
        (is (on? answers {} ["call"] nil) "an empty slot: asked for")
        (is (= ["call"] (filter #{"call" "person-card.visit"} (interact/disabled (env answers {"who" "grace"}))))
            "by name, a command about what a slot holds is answered for it")))
    (testing "a view's translator applies by the presentation the gesture is on"
      (let [menu (fn [p] (set (map #(first (get-in % [:t "command"]))
                                   (interact/menu-items (env {"person-card.visit" {"ada" true}} {})
                                                        (assoc p :views ["person-card"])))))]
        (is (contains? (menu ada) "person-card.visit"))
        (is (not (contains? (menu grace) "person-card.visit")))))
    (testing "the view's button names the command with the object the view presents"
      (is (str/includes? (:html (ui/render snap doc {:state {:who "ada"} :library library}))
                         "data-command=\"[&quot;person-card.visit&quot;,&quot;ada&quot;]\"")))
    ;; ticket:61dd39a1: the server draws it as the browser's command loop would
    ;; (the gadget's own object is known where it is drawn), and the drawing comes
    ;; with the answers for what its gadgets give
    (testing "a gadget whose command asks about its object arrives drawn as it stands"
      (let [visit (fn [h] (let [i (str/index-of h "data-command=\"[&quot;person-card.visit&quot;")]
                            (subs h (str/last-index-of h "<" i) (str/index-of h ">" i))))
            off?  #(str/includes? (visit %) "data-command-disabled")
            draw  (fn [who & [cache]] (:html (ui/render snap doc (cond-> {:state {:who who} :library library}
                                                                    cache (assoc :cache cache :doc-key "people")))))]
        (is (not (off? (draw "ada"))) "Ada knows somebody: enabled")
        (is (off? (draw "grace")) "Grace knows nobody: drawn disabled, not marked later")
        (is (str/includes? (visit (draw "grace")) " aria-disabled=\"true\"") "with the browser's marks")
        (let [cache (ui/make-output-cache)]
          (is (off? (draw "grace" cache)))
          (is (not (off? (draw "ada" cache))) "a kept drawing is the drawing of its object's answer")
          (is (off? (draw "grace" cache))))
        (is (= (:html (ui/render snap doc {:state {:who "grace"} :library library}))
               (str "<div class=\"ui-root\">"
                    (ui/record->html (:records (ui/render-records snap doc {:state {:who "grace"} :library library})))
                    "</div>"))
            "the records say it as the page does")))
    (testing "the objects a drawing's gadgets give, and the answers a drawing comes with"
      (is (= ["grace"] (ui/gadget-objects table (:html (ui/render snap doc {:state {:who "grace"} :library library})))))
      (is (= ["ada"] (ui/gadget-objects table (ui/panes snap doc {:state {:who "ada"} :library library})))
          "a pane tree's: its gadgets' commands and its islands' HTML")
      (is (nil? (ui/gadget-objects (ui/table {:ui/layout [:stack]} db) "<button data-command=\"[&quot;x&quot;,&quot;ada&quot;]\">"))
          "no command asks about an object: nothing to look for")
      (is (= ["ada"] (ui/gadget-objects table "<a data-command=\"[&quot;person-card.visit&quot;,&quot;ada&quot;]\">x</a><a data-command=\"[&quot;person-card.visit&quot;,&quot;ada&quot;]\">y</a><a data-command=\"[&quot;other&quot;,&quot;grace&quot;]\">z</a>"))
          "each once, and only what a command that asks about one is given")
      (is (= {"call" {"ada" true} "person-card.visit" {"ada" true}}
             (ui/enabled-commands snap doc {} library ["ada"]))
          "answered for them as for the objects on the page")
      (is (= {} (ui/enabled-commands {:db nil} (assoc-in doc [:ui/commands :call :args 0 1] :any) {} library ["ada"]))
          "no graph (one being rebuilt): nothing holds, and nothing is looked up")
      (let [env (fn [tested] {:table table :context "command" :tested tested :state {"who" "grace"}})
            tested (get (ui/panes snap doc {:state {:who "grace"} :library library}) "tested")]
        (is (not (interact/enabled? (env tested) "person-card.visit" ["grace"] nil))
            "a port's loop, given what the pane tree came with, says what the server drew")))))
(deftest a-row-keeps-no-room-for-its-children
  (let [db   (d/db-with (d/empty-db {}) [])
        draw (fn [props] (:html (ui/render {:db db :schema {}}
                                           {:ui/title "t" :ui/layout [:row props [:text "a"] [:text "b"] [:text "c"]]})))
        pane (fn [props] (dissoc (get (ui/panes {:db db :schema {}} {:ui/title "t" :ui/layout [:row props [:text "a"] [:text "b"]]} {}) "root")
                                 "children" "tag" "kind" "path" "props"))]
    (testing "by default: children at their own widths, nothing said of any of them"
      (is (str/includes? (draw {}) "<div class=\"ui-row\"><div class=\"ui-cell\">"))
      (is (not (str/includes? (draw {}) "--ui-")))
      (is (= {:shares nil :distribute "start" :align "top" :gap nil :min nil} (ui/row-layout {} 3))))
    (testing "a row says how its children share its width, stand in it, and how narrow one may be before it wraps"
      (is (str/includes? (draw {:ratio [1 2]}) "<div class=\"ui-row ui-shared\"><div class=\"ui-cell\" style=\"--ui-grow: 1\">"))
      (is (= [1 2 1] (:shares (ui/row-layout {:ratio [1 2]} 3))) "a child the ratio does not name has one share")
      (is (str/includes? (draw {:distribute "between" :align "center" :gap "0.5rem"})
                         "<div class=\"ui-row ui-align-center ui-distribute-between\" style=\"--ui-gap: 0.5rem\"><div class=\"ui-cell\">"))
      (is (str/includes? (draw {:min "13rem"})
                         "<div class=\"ui-row ui-shared ui-breaks\" style=\"--ui-need: 13rem\"><div class=\"ui-cell\" style=\"--ui-grow: 1\">")
          "a least width shares the row, equally where no ratio says how")
      (is (str/includes? (draw {:min "10rem" :gap "1rem" :ratio [2 1 1]}) "--ui-gap: 1rem; --ui-need: 10rem")))
    (testing "what is not a length or a way to stand is not written"
      (is (= {:shares nil :distribute "start" :align "top" :gap nil :min nil}
             (ui/row-layout {:gap "1rem; color: red" :min "wide" :distribute "around"} 3)))
      (is (= (draw {}) (draw {:distribute "around"})))
      (is (= [[:ui/layout :row :gap] [:ui/layout :row :min]]
             (map :path (ui/check {:ui/title "t" :ui/layout [:row {:gap "1rem; color: red" :min "wide"} [:text "a"]]} nil)))))
    (testing "a port is given the same, in its own terms"
      (is (= {"align" "top" "distribute" "start"} (pane {})))
      (is (= {"align" "stretch" "distribute" "end" "ratio" [2 3]
              "gap" {"length" "8px" "amount" "8" "unit" "px"} "min" {"length" "13rem" "amount" "13" "unit" "rem"}}
             (pane {:ratio [2 3] :align "stretch" :distribute "end" :gap "8px" :min "13rem"}))))))

;; ticket:dd9bfa4b — a drawing that read a text is kept while the text, read again for
;; whoever draws now, is the same one
(deftest what-a-drawing-read-says-whether-it-is-kept
  (adapt!)
  (let [texts  (atom {"ada" "# Ada\n\ntext" "grace" "# Grace"})
        asked  (atom [])
        text   (fn [ref] (swap! asked conj ref) (get @texts ref))
        doc    {:ui/title "T" :ui/state {:who "ada"}
                :ui/layout [:stack [:row [:markdown {:object [:state :who]}] [:text "beside"]]
                            [:markdown {:object "grace"}]]}
        snap   {:db db :schema {}}
        cache  (ui/make-output-cache)
        versioned {:of #{:text} :version (fn [x] (when x (str "v" (hash x))))}
        opts   (fn [more] (merge {:text text :cache cache :versioned versioned} more))
        panes  (fn [more] (get (ui/panes snap doc (opts more)) "root"))
        whole  (fn [] (get (ui/panes snap doc {:text #(get @texts %)}) "root"))
        tokens (fn tokens [x] (cond (map? x) (into (if (get x "token") {(get x "uid") (get x "token")} {}) (map tokens (vals (dissoc x "props" "doc"))))
                                    (vector? x) (into {} (map tokens x))
                                    :else {}))
        html   (fn [more] (:html (ui/render snap doc (opts more))))
        first* (panes {:known-tokens {}})
        known  (tokens first*)]
    (testing "every pane says a token, the root's included"
      (is (= #{"root" "0" "0.0" "0.1" "1"} (set (keys known))))
      (is (= ["ada" "grace"] (sort @asked)) "each text read once in a drawing"))
    (testing "drawn again with the same texts, the whole tree is the one held"
      (reset! asked [])
      (is (= {"uid" "root" "token" (known "root") "reuse" true} (panes {:known-tokens known})))
      (is (= ["ada" "grace"] (sort @asked)) "having asked for each, once")
      (is (= (whole) (panes {}))))
    (testing "one text changed: what read it is drawn again, and all it is in; the rest is held"
      (swap! texts assoc "grace" "# Grace Hopper")
      (let [again (panes {:known-tokens known})]
        (is (= [true nil] (map #(get % "reuse") (get again "children"))))
        (is (nil? (get again "reuse")))
        (is (not= (known "1") (get-in again ["children" 1 "token"])))
        (is (= (whole) (panes {})))))
    (testing "as HTML and as records alike"
      (html {})
      (let [stats (atom {})]
        (is (= (html {}) (html {:stats stats}) (:html (ui/render snap doc {:text #(get @texts %)}))))
        (is (= 0 (:misses @stats 0)) "kept"))
      (let [records (fn [known] (:records (ui/render-records snap doc (opts {:known-tokens known}))))
            held    (tokens (update (records {}) "children" vec))]
        (is (contains? held "root"))
        (is (true? (get (records held) "reuse")))
        (swap! texts assoc "ada" "# Ada Lovelace")
        (let [now (records held)]
          (is (nil? (get now "reuse")))
          (is (= [nil true] (map #(get % "reuse") (get now "children")))))
        (is (str/includes? (html {}) "Ada Lovelace"))))
    (testing "a text that comes to be there, or goes, is a change"
      (let [held (tokens (panes {:known-tokens {}}))]
        (swap! texts dissoc "grace")
        (is (nil? (get (panes {:known-tokens held}) "reuse")))
        (is (= (whole) (panes {})))))))

(deftest no-ones-drawing-is-given-to-one-who-may-not-read-what-it-read
  (adapt!)
  (let [doc    {:ui/title "T" :ui/layout [:stack [:markdown {:object "ada"}]]}
        snap   {:db db :schema {}}
        cache  (ui/make-output-cache)
        versioned {:of #{:text} :version (fn [x] (when x (str "v" (hash x))))}
        draw   (fn [may? more]
                 (ui/panes snap doc (merge {:text #(when (may? %) "# Secret") :cache cache :versioned versioned
                                            ;; (the authority said is the same: what each may read decides)
                                            :authority :same :known-tokens {}} more)))
        said   (fn [tree] (str/includes? (pr-str (get tree "root")) "Secret"))
        mine   (draw #{"ada"} {})
        token  (get-in mine ["root" "token"])]
    (is (said mine))
    (is (not (said (draw #{} {}))) "what one read is not what another is answered with")
    (is (nil? (get-in (draw #{} {:known-tokens {"root" token}}) ["root" "reuse"])) "nor is another told it still stands")
    (is (said (draw #{"ada"} {})))
    (is (not (said (ui/panes snap doc {:cache cache :versioned versioned :authority :same :known-tokens {}})))
        "nor one whose drawing is given no texts at all")))

(deftest what-read-something-with-no-version-is-not-kept
  (adapt!)
  (try
    (ui/capability! :zz-search "(fn []) -> what is found, which nothing versions"
                    (fn [env] (fn [] ((:zz-search (:given env))))) {:arrives? true})
    (ui/capability! :zz-text "(fn [ref]) -> a text" (fn [env] (fn [ref] ((:text (:given env)) ref))) {:arrives? true})
    (ui/register! :zz-found {:kind :island :doc "what was found" :props {} :needs #{:zz-search}
                             :render (fn [{:keys [zz-search]} _ _] (str "<p>" (zz-search) "</p>"))})
    (ui/register! :zz-twice {:kind :island :doc "reads a page a node before it read" :props {} :needs #{:zz-text}
                             :render (fn [{:keys [zz-text once]} _ _] (str "<p>" (once :zz #(zz-text "ada")) "</p>"))})
    (let [n      (atom 0)
          texts  (atom "one")
          given  {:text (fn [_] @texts) :zz-search (fn [] (swap! n inc))
                  :versioned {:of #{:text} :version str}}
          snap   {:db db :schema {}}
          cache  (ui/make-output-cache)
          draw   (fn [layout known] (get (ui/panes snap {:ui/title "T" :ui/layout layout}
                                                   (merge given {:cache cache :known-tokens known})) "root"))
          found  [:stack [:zz-found] [:zz-twice]]
          one    (draw found {})]
      (testing "a search is not versioned: neither the pane that asked it nor any above it says a token, or is kept"
        (is (= [nil nil true] [(get one "token") (get-in one ["children" 0 "token"]) (string? (get-in one ["children" 1 "token"]))]))
        (is (not= one (draw found {})))
        (is (= 2 @n)))
      (testing "what a drawing worked out once for two nodes is read by both"
        (let [both  [:stack [:zz-twice] [:zz-twice]]
              held  (draw both {})
              known (into {} (for [c (get held "children")] [(get c "uid") (get c "token")]))]
          (is (= 2 (count (filter val known))))
          (reset! texts "two")
          (let [now (draw both known)]
            (is (= [nil nil] (map #(get % "reuse") (get now "children"))))
            (is (every? #(str/includes? (get % "html") "two") (get now "children")))))))
    (finally (swap! ui/registry dissoc :zz-found :zz-twice)
             (swap! ui/capabilities dissoc :zz-search :zz-text))))

(deftest a-view-presents-its-object
  ;; ticket:69c71ea7 (facts#a6d3904d): drawing an object through a view presents it, so
  ;; the whole of what is drawn is a presentation of the object
  (adapt!)
  (let [library {:person-line {:presents :person :title "Line" :props {:object {:type :object}} :layout [:text "one line"]}
                 :person-card {:presents :person :title "Card" :props {:object {:type :object}}
                               :layout [:stack [:person-line {:object [:prop :object]}]]}
                 :note        {:props {:object {:type :object}} :layout [:text "of no kind"]}}
        doc     {:ui/title "t" :ui/state {:who "ada"}
                 :ui/layout [:stack
                             [:object-view {:object [:state :who]}]
                             [:person-card {:object [:state :who]}]
                             [:note {:object "ada"}]]}
        snap    {:db db :schema {}}
        at      (fn [who] {:library library :state {:who who}})
        html    (fn [who] (:html (ui/render snap doc (at who))))
        ;; each child's regions, its own and those inside it
        regions (fn [who i] (->> (get-in (ui/panes snap doc (at who)) ["root" "children" i])
                                 (tree-seq coll? seq) (filter map?) (mapcat #(get % "presents")) (mapv #(get % "object"))))]
    (is (empty? (ui/check doc library)))
    (testing "in the markup, on the element that is the view"
      (is (str/includes? (html "ada") "<div data-presents=\"[[&quot;ada&quot;,&quot;person&quot;,[],false]]\" class=\"ui-stack\"><p data-presents=")
          "a view in a view: each the region it drew")
      (is (str/includes? (html "ada") "<p>of no kind</p>") "a component that presents no type presents nothing"))
    (testing "in a port's panes, as data"
      (is (= ["ada" "ada"] (regions "ada" 0) (regions "ada" 1)))
      (is (= [] (regions "ada" 2)))
      (is (= {"object" "ada" "type" "person" "title" "Ada"}
             (select-keys (get-in (ui/panes snap doc (at "ada")) ["root" "children" 1 "presents" 0]) ["object" "type" "title"]))))
    (testing "another object in the slot is another presentation, where drawings are kept too"
      (let [cache  (ui/make-output-cache)
            kept   (fn [who] (:html (ui/render snap doc (assoc (at who) :cache cache :doc-key "d" :cap-version 1))))]
        (is (= (html "ada") (kept "ada")))
        (is (= (html "grace") (kept "grace")))
        (is (str/includes? (kept "grace") "&quot;grace&quot;"))))
    (testing "a component that says what is in it is a drawing of an object, as a page's article is"
      (let [measured (fn [props] (:html (ui/render snap {:ui/title "t" :ui/state {:who "ada"} :ui/layout [:measure props [:text "words"]]} {:library library})))]
        (is (str/includes? (measured {:width "40rem" :object [:state :who]}) "<div data-presents=\"[[&quot;ada&quot;,&quot;person&quot;,[],false]]\" class=\"ui-measure"))
        (is (not (str/includes? (measured {:width "40rem"}) "data-presents")))))
    (testing "no object, no presentation"
      (is (not (str/includes? (html "nobody") "data-presents"))))))

(deftest the-link-view-draws-an-object-as-a-link-that-presents-it
  ;; CLIM's presentation views: one way of drawing any object (facts#9e3c514b)
  (is (= "<a href=\"/ada\" data-key=\"ada\" data-pt=\"person\" data-pobj=\"ada\" data-eid=\"7\">Ada &amp; co&#39;s</a>"
         (views/presentation-html :link {"type" "person" "object" "ada" "eid" 7}
                                  {:href "/ada" :label "Ada & co's" :attributes [["data-key" "ada"]]}))))

(deftest a-document-inherits-the-tables-of-the-panes-it-is-shown-in
  ;; facts#55bd55fe: the frame defines named tables, a pane says which one whatever
  ;; is displayed in it inherits; facts#6caa95e8: one that does not apply there is disabled
  (let [frame {:ui/tables {:root {:commands {:find {:doc "find" :do []}}
                                  :translators [{:from :entity :command [:find]}]}
                           :page {:inherits [:root]
                                  :commands {:edit {:doc "edit" :do []
                                                    :when {:query '[:find ?p . :in $ ?p :where [?p :name]]
                                                           :inputs [[:state :page]]}}
                                             :find {:doc "find in the page" :do []}}}}
               :ui/layout [:main {:table :root}
                           [:place {:name "article" :role "article" :table :page}]
                           [:place {:name "toc"}]]}
        page  {:ui/commands {:own {:doc "own" :do []}}
               :ui/translators [{:from :entity :command [:own]}]
               :ui/layout [:column [:region {:name "article"} [:text "x"]]]}]
    (is (= [:page :root] (ui/table-names (:ui/tables frame) [:page])))
    (is (= {"article" [:page :root] "toc" [:root] :article [:page :root]} (ui/pane-tables frame)))
    (testing "its own commands outrank what it inherits, the nearest table's what is further"
      (let [t (ui/table (ui/in-frame page frame))]
        (is (every? #(contains? (get t "commands") %) ["own" "edit" "find"]))
        (is (= "find in the page" (get-in t ["commands" "find" "doc"])))
        (is (= [["own"] ["find"]] (take 2 (map #(get % "command") (get t "translators")))))
        (testing "and what it says itself stays its own"
          (is (= page (ui/in-frame page frame)))
          (is (= [:own] (keys (:ui/commands (ui/in-frame page frame))))))))
    (testing "a UI without regions is put in the frame's article"
      (is (contains? (get (ui/table (ui/in-frame {:ui/layout [:text "x"]} frame)) "commands") "edit")))
    (testing "a region in a pane that holds only the root's has the root's"
      (let [cs (get (ui/table (ui/in-frame {:ui/layout [:region {:name "toc"} [:text "x"]]} frame)) "commands")]
        (is (contains? cs "find"))
        (is (not (contains? cs "edit")))))
    (testing "the frame itself, and a frame without tables, leave a document as it is"
      (is (= frame (ui/in-frame frame frame)))
      (is (= page (ui/in-frame page (dissoc frame :ui/tables)))))
    (testing "a pane says what it holds"
      (is (str/includes? (:html (ui/render {:db (d/empty-db) :schema {}} {:ui/tables {:page {}} :ui/layout [:main {:table :page}]})) "data-table=\"page\"")))))

(deftest a-disabled-command-says-what-would-enable-it
  ;; facts#1c19c138, facts#8fed11e1: :when is the condition and the words that say
  ;; what would make it hold, said wherever the command is disabled
  (let [cmd   {:doc "Edit it" :args [] :do [[:clear :who]]
               :when {:query '[:find ?p . :in $ ?p :where [?p :person/name]] :inputs [[:state :who]]
                      :enabled-by "Choose a person to edit."}}
        doc   {:ui/state {:who nil} :ui/commands {:edit cmd :gated {:doc "Gated" :args [] :do [[:clear :who]] :ops ["edit"]}}
               :ui/layout [:button {:command [:edit] :label "edit"}]}
        table (binding [ui/*operations* ["read"]] (ui/table doc))
        env   {:table table :tested {}}]
    (testing "the table carries the words, the query stays here"
      (is (= "Choose a person to edit." (get-in table ["commands" "edit" "hint"])))
      (is (not (contains? (get-in table ["commands" "edit"]) "when"))))
    (testing "the hint: what would make its :when hold, or the operation the session lacks; none where it may run"
      (is (= "Choose a person to edit." (interact/hint env "edit")))
      (is (re-find #"needs “edit”" (interact/hint env "gated")))
      (is (nil? (interact/hint (assoc env :tested {"commands" {"edit" true}}) "edit")))
      (is (every? (set (keys (interact/hints env))) ["edit" "gated"])))
    (testing "a :when that does not say what enables it is a problem"
      (is (some #(= [:ui/commands :edit :when :enabled-by] (:path %))
                (ui/check (update-in doc [:ui/commands :edit :when] dissoc :enabled-by))))
      (is (some #(= [:ui/commands :edit :when :enabled-by] (:path %))
                (ui/check (assoc-in doc [:ui/commands :edit :when] '[:find ?p . :where [?p :person/name]]))))
      (is (empty? (ui/check doc))))
    (testing "drawn disabled, it says why"
      (let [html (:html (ui/render {:db (d/empty-db) :schema {}} doc))]
        (is (str/includes? html "data-command-hint=\"Choose a person to edit.\""))
        (is (str/includes? html "title=\"Choose a person to edit.\""))))))

(deftest a-command-applies-where-the-document-shown-draws-a-component
  ;; ticket a7bd063c: {:shows tag} — no query; it holds where the layout draws one
  (let [cmd  {:doc "Mark it" :args [] :do [[:clear :who]]
              :when {:shows :heading :enabled-by "Show something with a heading."}}
        with {:ui/state {:who nil} :ui/commands {:mark cmd} :ui/layout [:stack {} [:heading {:level 2} "x"]]}
        without (assoc with :ui/layout [:stack {} [:button {:command [:mark] :label "m"}]])
        snap {:db (d/empty-db) :schema {}}]
    (is (empty? (ui/check with)))
    (is (= {"mark" true} (ui/enabled-commands snap with {})))
    (is (= {} (ui/enabled-commands snap without {})))
    (is (= "Show something with a heading." (interact/hint {:table (ui/table without) :tested {}} "mark")))
    (is (some #(= [:ui/commands :mark :when :shows] (:path %))
              (ui/check (assoc-in with [:ui/commands :mark :when :shows] "heading"))))
    (is (some #(= [:ui/commands :mark :when :enabled-by] (:path %))
              (ui/check (update-in with [:ui/commands :mark :when] dissoc :enabled-by))))))

(deftest a-toolbars-item-is-hidden-only-where-the-session-may-not-run-it
  ;; facts#80164612: drawn disabled where its command does not apply; hidden where the
  ;; session may not run it, or where it is a tool's own and the tool says it does not hold
  (let [table {"commands" {"try" {} "save" {} "edit" {"ops" ["edit"]}}}
        env   {:table table :ops ["read"]}]
    (is (= #{"edit"} (interact/hidden env #{"save" "try"})))
    (is (= #{"edit" "try"} (interact/hidden env #{"try"} ["try"])))
    (is (= #{"edit"} (interact/hidden env #{} ["try"])))))

(deftest openai-tool-call-deltas-get-distinct-indices
  (let [stream (fn [chunks]
                 (second (reduce (fn [[st acc] batch]
                                   (let [[st' norm] (openai/normalize-tool-call-deltas st batch)]
                                     [st' (into acc norm)]))
                                 [{} []]
                                 chunks)))]
    (testing "standard OpenAI chunked parallel calls preserve their indices"
      (let [out (stream [[{"index" 0 "id" "call_a" "function" {"name" "search_wiki" "arguments" ""}}]
                         [{"index" 0 "function" {"arguments" "{\"query\":\"law\"}"}}]
                         [{"index" 1 "id" "call_b" "function" {"name" "read_page" "arguments" ""}}]
                         [{"index" 1 "function" {"arguments" "{\"ref\":\"custom\"}"}}]])]
        (is (= [0 0 1 1] (mapv #(get % "index") out)))))
    (testing "parallel calls omitting index (Gemini) get distinct indices and keep extra_content"
      (let [out (stream [[{"id" "call_1" "function" {"name" "search_wiki" "arguments" "{\"query\":\"mos\"}"}
                           "extra_content" {"google" {"thought_signature" "sig1"}}}
                          {"id" "call_2" "function" {"name" "read_page" "arguments" "{\"ref\":\"law\"}"}}]
                         [{"id" "call_3" "function" {"name" "read_page" "arguments" "{\"ref\":\"gratian\"}"}}]])]
        (is (= [0 1 2] (mapv #(get % "index") out)))
        (is (= "sig1" (get-in (first out) ["extra_content" "google" "thought_signature"])))
        (is (nil? (get (second out) "extra_content")))))
    (testing "parallel calls reusing index 0 with distinct ids get remapped, and continuation chunks follow"
      (let [out (stream [[{"index" 0 "id" "call_1" "function" {"name" "search_wiki" "arguments" "{\"query\":\"mos\"}"}}]
                         [{"index" 0 "id" "call_2" "function" {"name" "read_page" "arguments" "{\"ref\":"}}]
                         [{"index" 0 "function" {"arguments" "\"law\"}"}}]])]
        (is (= [0 1 1] (mapv #(get % "index") out)))))
    (testing "split id and name chunks stay on the same index"
      (let [out (stream [[{"index" 0 "id" "call_1"}]
                         [{"index" 0 "function" {"name" "read_page" "arguments" "{}"}}]])]
        (is (= [0 0] (mapv #(get % "index") out)))))
    (testing "parallel calls with neither id nor index allocate distinct slots by name"
      (let [out (stream [[{"function" {"name" "search_wiki" "arguments" "{\"query\":\"a\"}"}}
                          {"function" {"name" "read_page" "arguments" "{\"ref\":\"b\"}"}}]])]
        (is (= [0 1] (mapv #(get % "index") out)))))))
