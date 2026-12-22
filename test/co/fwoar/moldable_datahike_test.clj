(ns co.fwoar.moldable-datahike-test
  "Datahike behind co.fwoar.moldable.db, and what a query on it may call
  (co.fwoar.moldable.db.datahike-limits). Run with
  Datahike named: clojure -M:test:datahike -e \"(require 'co.fwoar.moldable-datahike-test)
  (clojure.test/run-tests 'co.fwoar.moldable-datahike-test)\""
  (:require [clojure.java.io]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.db :as db]
            [co.fwoar.moldable.db.datahike :as datahike]
            [co.fwoar.moldable.db.schema :as schema]
            [co.fwoar.moldable.graph :as graph]
            [datahike.api :as dh]
            [datascript.core :as ds]
            [datascript.db]
            [taoensso.telemere :as tel]))

(defn- store
  "An in-memory Datahike db with one entity."
  []
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :read}]
    (dh/create-database cfg)
    (let [conn (dh/connect cfg)]
      (dh/transact conn [{:db/id -1 :thing/name "abc" :thing/n 3}])
      @conn)))

(defn- refused? [db q & inputs]
  (try (tel/with-min-level :fatal (apply dh/q q db inputs)) false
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

(deftest a-column-may-be-one-key-of-a-json-value
  ;; (field ?v k) is read after the query runs (graph/execute), so Datahike is asked
  ;; only what it would be asked without it
  (let [conn (datahike/connect {:store {:backend :memory :id (random-uuid)}} {:a/ref {:db/unique :db.unique/identity}})]
    (db/transact! conn [{:a/ref "x" :a/note "{\"mood\":\"glad\",\"n\":2}"} {:a/ref "y" :a/note "plain"}])
    (is (= [["x" "glad" 2] ["y" nil nil]]
           (sort-by first (:rows (graph/execute @conn "[:find ?r (field ?v \"mood\") (field ?v \"n\") :where [?e :a/ref ?r] [?e :a/note ?v]]")))))))

(deftest a-value-stays-as-it-is
  ;; random transactions, each worked out and then written, against a map: neither may
  ;; change the value that was there before (Datahike's own in-place edits do)
  (doseq [history? [true false] seed [1 2 4]]
    (let [r     (java.util.Random. seed)
          n     400
          attrs [:a/a :a/b :a/c :a/d :a/e :a/f]
          ks    (for [e (range 1 (inc n)) a attrs] [e a])
          conn  (datahike/connect {:store {:backend :memory :id (random-uuid)} :keep-history? history?}
                                  {:a/ref {:db/unique :db.unique/identity}})
          holds (fn [v model] (every? (fn [[e a :as k]] (= (map :v (db/datoms v :eavt e a)) (if-let [x (model k)] [x] []))) ks))
          start (into {} (for [e (range 1 (inc n)) a (take 4 attrs)] [[e a] (str "i" e)]))]
      (db/transact! conn (for [[[e a] v] (sort start)] [:db/add e a v]))
      (loop [k 0, model start]
        (let [before @conn
              picked (distinct (repeatedly (inc (.nextInt r 8)) #(vector (inc (.nextInt r n)) (attrs (.nextInt r 6)))))
              tx     (vec (for [[e a :as k] picked]
                            (if (and (model k) (.nextBoolean r)) [:db/retract e a (model k)] [:db/add e a (str "v" (.nextInt r 1000000))])))
              after  (reduce (fn [m [op e a v]] (if (= :db/retract op) (dissoc m [e a]) (assoc m [e a] v))) model tx)]
          (db/db-with before tx)
          (db/transact! conn tx)
          (if (and (holds before model) (holds @conn after))
            (when (< k 25) (recur (inc k) after))
            (is false (str "history " history? ", seed " seed ", round " k ": a value changed"))))))
    (is true)))

(deftest a-store-on-disk
  (let [dir    (.toFile (java.nio.file.Files/createTempDirectory "store" (make-array java.nio.file.attribute.FileAttribute 0)))
        config {:store {:backend :file :path (str dir "/db") :id (random-uuid)}}
        schema {:thing/name {:db/unique :db.unique/identity} :thing/tag {:db/cardinality :db.cardinality/many}}
        conn   (datahike/connect config schema)]
    (db/transact! conn [{:thing/name "a" :thing/tag ["x" "y"]}])
    (let [was (db/serializable @conn)]
      (datahike/release conn)
      (testing "opened again, it is what it was, and goes on"
        (let [conn (datahike/connect config schema)]
          (is (= was (db/serializable @conn)))
          (db/transact! conn [{:thing/name "a" :thing/tag ["z"]}])
          (is (= #{"x" "y" "z"} (set (:thing/tag (db/entity @conn [:thing/name "a"])))))
          (datahike/release conn))))
    (testing "with another schema it is refused"
      (is (thrown-with-msg? Exception #"another schema" (datahike/connect config (assoc schema :thing/up {:db/valueType :db.type/ref}))))
      (is (thrown-with-msg? Exception #"another schema" (datahike/connect config (assoc schema :thing/tag {})))))
    (run! clojure.java.io/delete-file (reverse (file-seq dir)))))

;; (what the data must become first is the caller's: here, :thing/key's values written again,
;; for a unique attribute's values are indexed as they are written)
(deftest a-store-changes-its-schema
  (let [dir    (.toFile (java.nio.file.Files/createTempDirectory "store" (make-array java.nio.file.attribute.FileAttribute 0)))
        config {:store {:backend :file :path (str dir "/db") :id (random-uuid)}}
        before {:thing/name {:db/unique :db.unique/identity} :thing/tag {:db/cardinality :db.cardinality/many} :thing/key {}}
        after  {:thing/name {:db/unique :db.unique/identity} :thing/tag {} :thing/key {:db/unique :db.unique/identity}
                :thing/up {:db/valueType :db.type/ref}}
        steps  (fn [conn]
                 (db/transact! conn [{:thing/name "a" :thing/tag ["x" "y"] :thing/key "k"} {:thing/name "b"}])
                 (db/transact! conn [[:db/retract [:thing/name "a"] :thing/tag "x"] [:db/retract [:thing/name "a"] :thing/key "k"]])
                 (schema/transact! conn after [[:db/add [:thing/name "a"] :thing/key "k"] [:db/add [:thing/name "b"] :thing/up [:thing/name "a"]]])
                 (db/transact! conn [{:thing/name "c" :thing/tag "t"}])
                 (mapv (juxt :e :a :v :tx) (db/datoms @conn :eavt)))
        conn   (datahike/connect config before)
        on-dh  (steps conn)]
    (testing "the same as datascript, under the same numbers"
      (is (= (steps (ds/create-conn before)) on-dh))
      (is (= after (:schema @conn))))
    (testing "what the new schema says holds: a unique value finds its entity, a reference is one"
      (is (= "a" (:thing/name (db/entity @conn [:thing/key "k"]))))
      (is (= "a" (:thing/name (:thing/up (db/entity @conn [:thing/name "b"]))))))
    (datahike/release conn)
    (testing "opened again with its own schema"
      (let [conn (datahike/connect config nil)]
        (is (schema/same? after (:schema @conn)))
        (is (= "a" (:thing/name (db/entity @conn [:thing/key "k"]))))
        (datahike/release conn)))
    (testing "and with the one it had, refused"
      (is (thrown-with-msg? Exception #"another schema" (datahike/connect config before))))
    (run! clojure.java.io/delete-file (reverse (file-seq dir)))))

(deftest an-attribute-with-data-leaves-the-schema-and-comes-back
  ;; (Datahike 0.8 will not drop the entry of an attribute that has, or had, data: the
  ;; entity is kept and marked, and the schema read from the store is without it)
  (let [dir    (.toFile (java.nio.file.Files/createTempDirectory "store" (make-array java.nio.file.attribute.FileAttribute 0)))
        config {:store {:backend :file :path (str dir "/db") :id (random-uuid)} :keep-history? true}
        with   {:thing/name {:db/unique :db.unique/identity} :thing/up {:db/valueType :db.type/ref}}
        less   {:thing/name {:db/unique :db.unique/identity}}
        steps  (fn [conn]
                 (db/transact! conn [{:thing/name "a"} {:thing/name "b" :thing/up [:thing/name "a"]}])
                 (schema/transact! conn less [{:thing/name "c"}])
                 (schema/transact! conn with [[:db/add [:thing/name "c"] :thing/up [:thing/name "a"]]])
                 (mapv (juxt :e :a :v :tx) (db/datoms @conn :eavt)))
        conn   (datahike/connect config with)
        on-dh  (steps conn)]
    (testing "the same as datascript, under the same numbers"
      (is (= (steps (ds/create-conn with)) on-dh)))
    (testing "back, a reference is one"
      (is (= "a" (:thing/name (:thing/up (db/entity @conn [:thing/name "c"]))))))
    (schema/transact! conn less [])
    (datahike/release conn)
    (testing "opened again, its schema is without what left it"
      (let [conn (datahike/connect config nil)]
        (is (schema/same? less (:schema @conn)))
        (datahike/release conn)))
    (run! clojure.java.io/delete-file (reverse (file-seq dir)))))

(deftest false-is-a-value
  (let [conn (datahike/connect {:store {:backend :memory :id (random-uuid)} :keep-history? false}
                               {:thing/name {:db/unique :db.unique/identity}})]
    (db/transact! conn [{:thing/name "a" :thing/on false :thing/n 0}])
    (db/transact! conn [[:db/retract [:thing/name "a"] :thing/on false]])
    (is (nil? (:thing/on (db/entity @conn [:thing/name "a"]))) "a false value is retracted")
    (db/transact! conn [[:db.fn/retractEntity [:thing/name "a"]]])
    (is (empty? (db/datoms @conn :eavt)) "and so is an entity that has one")))

(deftest an-aggregate-over-a-join-may-leave-a-value-out
  (let [schema {:thing/name {:db/unique :db.unique/identity}
                :thing/kind {:db/cardinality :db.cardinality/many}
                :attr/ident {:db/unique :db.unique/identity}}
        data   [{:attr/ident :thing/name} {:attr/ident :thing/kind} {:attr/ident :thing/n :attr/hidden true}
                {:thing/name "a" :thing/kind ["x"] :thing/n 1} {:thing/name "b" :thing/kind ["x" "y"]}]
        on     (fn [conn] (db/transact! conn data) @conn)
        dbs    [(on (ds/create-conn schema)) (on (datahike/connect-memory schema))]]
    (doseq [[q answer] '{[:find ?a (count ?e) :in $ ?k
                          :where [?e :thing/kind ?k] [?e ?a] [?s :attr/ident ?a] (not [?s :attr/hidden true])]
                         #{[:thing/name 2] [:thing/kind 2]}
                         [:find ?a (count ?e) :in $ ?k :where [?e :thing/kind ?k] [?e ?a] [?s :attr/ident ?a]]
                         #{[:thing/name 2] [:thing/kind 2] [:thing/n 1]}}
            value dbs]
      (is (= answer (set (db/q q value "x"))) (str "on " (if (instance? datascript.db.DB value) "datascript" "Datahike"))))))

(deftest a-transaction-may-say-when-it-happened
  (tel/with-min-level :fatal
    (let [conn (datahike/connect {:store {:backend :memory :id (random-uuid)} :keep-history? true}
                                 {:node/ref {:db/unique :db.unique/identity}})
          then #inst "2026-11-14T10:00:00.000-00:00"
          rep  (db/transact! conn [{:node/ref "a" :node/title "A"} {:db/id "datomic.tx" :tx/label "l" :db/txInstant then}])
          tx   (:tx (first (:tx-data rep)))]
      (is (= then (ffirst (db/q '[:find ?when :in $ ?t :where [?t :db/txInstant ?when]] @conn tx))) "the time given is the engine's")
      (is (= "l" (:tx/label (db/entity @conn tx))) "and the rest of what the transaction says of itself stays")
      (is (not-any? #(= :db/txInstant (:a %)) (db/datoms @conn :eavt)) "the engine's own, not a datom of the graph")
      (db/transact! conn [{:node/ref "b"} {:db/id "datomic.tx" :db/txInstant then}])
      (is (some? (db/entity @conn [:node/ref "b"])) "a transaction that says only when it happened"))))
(deftest the-past-is-read-where-it-is-kept
  (let [schema {:thing/name {:db/unique :db.unique/identity} :thing/tag {:db/cardinality :db.cardinality/many}}
        conn   (datahike/connect-memory schema true)
        tx     (fn [data] (:tx (first (:tx-data (db/transact! conn data)))))
        t1     (tx [{:thing/name "a" :thing/n 1 :thing/tag ["x"]}])
        _t2    (tx [{:thing/name "a" :thing/n 2} [:db/retract [:thing/name "a"] :thing/tag "x"]])
        now    @conn
        n      (fn [d] (db/q '[:find ?n . :where [?e :thing/n ?n]] d))]
    (is (db/history? now))
    (is (= 2 (n now)))
    (is (= 1 (n (db/as-of now t1))) "as it was")
    (is (= #{"x"} (set (map :v (db/datoms (db/as-of now t1) :aevt :thing/tag)))))
    (is (= 2 (n (db/since now t1))) "only what came after")
    (is (= [[1 true] [2 true] [1 false]]
           (mapv (juxt :v :added) (sort-by (juxt :tx (comp not :added)) (db/datoms (db/history now) :aevt :thing/n))))
        "each assertion and retraction, none of the engine's own")
    (is (thrown? Exception (db/db-with (db/as-of now t1) [{:thing/name "b"}])) "the past is read, not written over")
    (testing "a store without history, and datascript, say so"
      (doseq [d [@(datahike/connect-memory schema) (ds/empty-db)]]
        (is (false? (db/history? d)))
        (is (:no-history (ex-data (try (db/as-of d 1) (catch clojure.lang.ExceptionInfo e e)))))))))
