(ns co.fwoar.moldable-datahike-test
  "What a query on Datahike may call (co.fwoar.moldable.db.datahike-limits). Run with
  Datahike named: clojure -M:test:datahike -e \"(require 'co.fwoar.moldable-datahike-test)
  (clojure.test/run-tests 'co.fwoar.moldable-datahike-test)\""
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.db.datahike-limits]
            [co.fwoar.moldable.graph :as graph]
            [datahike.api :as dh]
            [datascript.core :as ds]
            [taoensso.timbre :as log]))

(defn- store
  "An in-memory Datahike db with one entity."
  []
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :read}]
    (dh/create-database cfg)
    (let [conn (dh/connect cfg)]
      (dh/transact conn [{:db/id -1 :thing/name "abc" :thing/n 3}])
      @conn)))

(defn- refused? [db q & inputs]
  (try (log/with-min-level :fatal (apply dh/q q db inputs)) false
       (catch Exception _ true)))

(deftest a-query-calls-only-what-is-listed
  (let [db (store)]
    (testing "what is listed runs, and means what it does on datascript"
      (is (= 4 (dh/q '[:find ?m . :where [?e :thing/n ?n] [(inc ?n) ?m]] db)))
      (is (= "abc" (dh/q '[:find ?s . :where [?e :thing/name ?s] [(clojure.string/includes? ?s "b")]] db)))
      (is (= :abc (dh/q '[:find ?k . :where [?e :thing/name ?s] [(keyword ?s) ?k]] db)))
      (is (= true (dh/q '[:find ?x . :in $ ?c :where [(empty? ?c) ?x]] db [])))
      (is (= [5 3] (dh/q '[:find [?hi ?lo] :where [?e :thing/n ?n] [(max ?n 5) ?hi] [(min ?n 5) ?lo]] db)))
      (is (= 3 (dh/q '[:find (max ?n) . :where [?e :thing/n ?n]] db)) "and the aggregate of the same name")
      (is (= 3 (dh/q '[:find (sum ?n) . :where [?e :thing/n ?n]] db)))
      (is (= "none" (dh/q '[:find ?v . :where [?e :thing/n] [(get-else $ ?e :thing/absent "none") ?v]] db))))
    (testing "a var by name, clojure.core unnamed, a Java method, a nested query"
      (is (refused? db '[:find ?x . :where [(clojure.core/slurp "deps.edn") ?x]]))
      (is (refused? db '[:find ?x . :where [(slurp "deps.edn") ?x]]))
      (is (refused? db '[:find ?x . :where [(clojure.java.shell/sh "true") ?x]]))
      (is (refused? db '[:find ?x . :where [?e :thing/name ?s] [(.getBytes ?s) ?x]]))
      (is (refused? db '[:find ?x . :where [?e :thing/name ?s] [(.isEmpty ?s)]]))
      (is (refused? db '[:find ?x . :in $ ?q :where [(q ?q $) ?x]] '[:find ?e . :where [?e :thing/n]]))
      (is (refused? db '[:find ?x . :where [(rand-int 5) ?x]]))
      (is (refused? db '[:find ?x . :where [(range 3) ?x]])))
    (testing "an aggregate left out, a var as an aggregate"
      (is (refused? db '[:find (sample 1 ?n) . :where [?e :thing/n ?n]]))
      (is (refused? db '[:find (clojure.core/vector ?n) . :where [?e :thing/n ?n]])))
    (testing "what the caller grants, for the one call"
      (is (= 6 (binding [graph/*granted* {'app/twice #(* 2 %)}]
                 (dh/q '[:find ?m . :where [?e :thing/n ?n] [(app/twice ?n) ?m]] db))))
      (is (refused? db '[:find ?m . :where [?e :thing/n ?n] [(app/twice ?n) ?m]])))
    (testing "datascript's limits hold beside them"
      (is (thrown? Exception (ds/q '[:find ?x . :in $ :where [(clojure.core/slurp "deps.edn") ?x]] (ds/empty-db))))
      (is (= 2 (ds/q '[:find ?x . :in $ :where [(inc 1) ?x]] (ds/empty-db)))))))
