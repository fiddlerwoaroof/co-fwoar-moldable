(ns co.fwoar.moldable.sync-test
  "A copy brought to the server's by difference (co.fwoar.moldable.sync): the server's half
  and the copy's, spoken to each other as text, on the JVM and in node."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.merkle :as merkle]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.sync :as sync]))

(def schema
  {:node/ref  {:db/unique :db.unique/identity}
   :rel/links {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}})

(defn- graph [n]
  (-> (d/empty-db schema)
      (d/db-with (vec (for [i (range n)] {:node/ref (str "p" i) :node/title (str "Page " i)})))
      (d/db-with (vec (for [i (range n)] [:db/add [:node/ref (str "p" i)] :rel/links [:node/ref (str "p" (mod (inc i) n))]])))))

(defn- served
  "What the server holds of a snapshot: its tree, its schemas' hash, its commit."
  [db commit & [like]]
  (let [snap {:db db :schema {"node/title" {"doc" "a title"}} :built (str "built " commit) :stats {"n" 1}}
        meta (sync/meta-data snap)]
    (assoc snap :tree (merkle/tree db (:tree like)) :meta meta :meta-hash (sync/meta-hash meta) :commit commit)))

(defn- ask
  "The copy's first question, as the server reads it."
  [version]
  (let [{:strs [query]} (sync/asking version)]
    {:root (get query "root") :meta (get query "meta") :chunking (get query "chunking")}))

(defn- catch-up
  "A copy holding `snapshot` at `version` caught up with the server holding `now` (and
  `earlier`'s trees) -> {:kind :snapshot :mark :rounds}."
  [snapshot version now earlier]
  (let [{:keys [sync body mark]} (sync/answer now (map :tree earlier) (ask version))]
    (if (= "whole" sync)
      {:kind "whole" :mark mark}
      (loop [said (sync/take-answer {:snapshot snapshot} (platform/read-json body)) rounds 0]
        (cond
          (:ask said)
          (let [{:keys [status body]} (sync/nodes (when (= (get-in said [:ask "body" "root"]) (:root (:tree now))) (:tree now))
                                                  (get-in said [:ask "body"]))]
            (is (= 200 status))
            (recur (sync/take-answer {:walking (:walking said)} (platform/read-json body)) (inc rounds)))
          :else (assoc said :kind sync :rounds rounds))))))

(deftest a-copy-with-nothing-is-sent-the-whole
  (let [now (served (graph 50) "c1")]
    (is (= "whole" (:kind (catch-up nil nil now []))))
    (is (= "whole" (:kind (catch-up nil "\"an-etag\"" now []))) "a copy versioned by its ETag")
    (is (= {:root (:root (:tree now)) :meta (:meta-hash now) :commit "c1" :chunking merkle/chunking}
           (sync/read-mark (:mark (sync/answer now [] {})))))))

(deftest a-copy-that-is-the-servers-is-told-so
  (let [now (served (graph 50) "c1")
        out (catch-up {:db (graph 50)} (sync/mark (:root (:tree now)) (:meta-hash now) "c1") now [])]
    (is (= "same" (:kind out)))
    (is (:same out))))

(defn- changed [db]
  (d/db-with db [[:db/add [:node/ref "p3"] :node/title "Three"]
                 [:db.fn/retractEntity [:node/ref "p7"]]
                 {:node/ref "p-new" :node/title "New" :rel/links [[:node/ref "p1"]]}]))

(deftest the-fast-path-is-the-difference-from-a-tree-the-server-made
  (let [was    (served (graph 300) "c1")
        now    (served (changed (graph 300)) "c2" was)
        version (sync/mark (:root (:tree was)) (:meta-hash was) "c1")
        out    (catch-up {:db (graph 300) :schema (:schema was)} version now [was])]
    (is (= "difference" (:kind out)))
    (is (= 0 (:rounds out)) "one answer")
    (is (= (:root (:tree now)) (:root (merkle/tree (:db (:snapshot out))))))
    (is (= {:root (:root (:tree now)) :meta (:meta-hash now) :commit "c2" :chunking merkle/chunking}
           (sync/read-mark (:mark out))))
    (is (= "built c2" (:built (:snapshot out))))))

(deftest without-the-tree-a-copy-walks-down-to-what-differs
  (let [was     (served (graph 300) "c1")
        now     (served (changed (graph 300)) "c2")
        version (sync/mark (:root (:tree was)) (:meta-hash was) "c1")
        out     (catch-up {:db (graph 300) :schema (:schema was)} version now [])]
    (is (= "walk" (:kind out)))
    (is (<= 1 (:rounds out) 5))
    (is (= (:root (:tree now)) (:root (merkle/tree (:db (:snapshot out))))))
    (is (= (:root (:tree now)) (:root (:tree out))) "and knows its tree, for next time")))

(deftest a-difference-is-laid-only-over-the-copy-it-is-from
  (let [was  (served (graph 100) "c1")
        now  (served (changed (graph 100)) "c2")
        {:keys [body]} (sync/answer now [(:tree was)] (ask (sync/mark (:root (:tree was)) (:meta-hash was) "c1")))
        other (sync/mark (:root (:tree now)) (:meta-hash now) "c2")]
    (is (some? (:snapshot (sync/take-answer {:snapshot {:db (graph 100)} :version (sync/mark (:root (:tree was)) (:meta-hash was) "c1")}
                                            (platform/read-json body)))))
    (is (string? (:whole (sync/take-answer {:snapshot {:db (graph 100)} :version other} (platform/read-json body))))
        "a copy that moved meanwhile does not take it")))

(deftest the-schemas-travel-where-they-changed
  (let [was  (served (graph 40) "c1")
        db'  (d/db-with (d/from-datoms (d/datoms (graph 40) :eavt) (assoc schema :node/tag {:db/cardinality :db.cardinality/many}))
                        [[:db/add [:node/ref "p1"] :node/tag "x"] [:db/add [:node/ref "p1"] :node/tag "y"]])
        now  (served db' "c2" was)
        version (sync/mark (:root (:tree was)) (:meta-hash was) "c1")
        out  (catch-up {:db (graph 40)} version now [was])]
    (is (not= (:meta-hash was) (:meta-hash now)))
    (is (= (:schema db') (:schema (:db (:snapshot out)))))
    (is (= #{"x" "y"} (set (:node/tag (d/entity (:db (:snapshot out)) [:node/ref "p1"])))))
    (is (= (sync/read-schema (sync/schema-data (:schema db'))) (:schema db')))))

(deftest a-walk-that-is-sent-what-it-did-not-ask-asks-for-the-whole
  (let [was  (served (graph 200) "c1")
        now  (served (changed (graph 200)) "c2")
        {:keys [body]} (sync/answer now [] (ask (sync/mark (:root (:tree was)) (:meta-hash was) "c1")))
        said (sync/take-answer {:snapshot {:db (graph 200)}} (platform/read-json body))
        [h]  (get-in said [:ask "body" "want"])
        forged (-> (merkle/node-data ((:nodes (:tree now)) h))
                   (update "children" #(some-> % reverse vec))
                   (update "facts" #(some-> % (conj [["node/ref" "x"] "node/title" "forged"]))))]
    (is (some? h))
    (is (string? (:whole (sync/take-answer {:walking (:walking said)} {"nodes" {h forged}})))))
  (testing "and an answer of a tree it does not make"
    (is (string? (:whole (sync/take-answer {:snapshot {:db (graph 3)}} {"sync" "walk" "chunking" "another"}))))))

(deftest the-server-sends-only-nodes-of-the-tree-asked-about
  (let [now (served (graph 100) "c1")
        other (served (graph 30) "c0")
        theirs (first (filter #(not (contains? (:nodes (:tree now)) %)) (keys (:nodes (:tree other)))))
        {:keys [status body]} (sync/nodes (:tree now) {"root" (:root (:tree now)) "want" [theirs (:root (:tree now))]})]
    (is (= 200 status))
    (is (= [(:root (:tree now))] (keys (get (platform/read-json body) "nodes"))))
    (is (= 409 (:status (sync/nodes nil {"root" "nope" "want" []}))))))
