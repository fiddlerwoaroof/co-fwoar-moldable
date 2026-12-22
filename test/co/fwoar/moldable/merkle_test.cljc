(ns co.fwoar.moldable.merkle-test
  "The facts by name and their tree (co.fwoar.moldable.merkle): the same expectations on the
  JVM (clojure -M:test) and in JavaScript (the :test build, run by node), so a pass on both
  says the two make the same tree of the same graph."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.merkle :as merkle]
            [co.fwoar.moldable.platform :as platform]))

(def schema
  {:node/ref   {:db/unique :db.unique/identity}
   :anchor/id  {:db/unique :db.unique/identity}
   :rel/links  {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}
   :rel/parent {:db/valueType :db.type/ref}
   :node/tags  {:db/cardinality :db.cardinality/many}})

(defn- page [i]
  {:node/ref (str "page-" i) :node/title (str "Page " i) :node/size i
   :node/score (/ i 4.0) :node/kind (if (even? i) :kind/even :kind/odd)
   :node/tags #{"a" (str "t" (mod i 7))}})

(defn- graph
  "A graph of `n` pages, each linking to the next three (cycles included), made in the
  order `order` gives the pages."
  ([n] (graph n identity))
  ([n order]
   (let [db (d/db-with (d/empty-db schema) (mapv page (order (range n))))]
     (d/db-with db (vec (for [i (order (range n)), j (range 1 4)]
                          [:db/add [:node/ref (str "page-" i)] :rel/links [:node/ref (str "page-" (mod (+ i j) n))]]))))))

(deftest sha-256-is-the-same-on-both-sides
  (is (= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" (platform/sha256-hex "")))
  (is (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" (platform/sha256-hex "abc")))
  (is (= "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
         (platform/sha256-hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")))
  (testing "characters beyond ASCII, a pair of surrogates included, as UTF-8"
    (is (= "5e65a482346c1dc66431621ddf1cee3c2eda86d8f9e8ae822e705cf40a8cc5e7"
           (platform/sha256-hex "café ✕ 😀"))))
  (testing "a text longer than a block, and one that ends where the length must go"
    (is (= (platform/sha256-hex (apply str (repeat 55 "a")))
           "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"))
    (is (= (platform/sha256-hex (apply str (repeat 64 "a")))
           "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"))))

(deftest a-fact-is-named-not-numbered
  (let [db  (graph 3)
        ent (first (filter #(= "[\"node/ref\",\"page-0\"]" (:key %)) (merkle/entities db)))]
    (is (some? ent))
    (is (= ["[[\"node/ref\",\"page-0\"],\"node/kind\",{\"k\":\"kind/even\"}]"
            "[[\"node/ref\",\"page-0\"],\"node/ref\",\"page-0\"]"
            "[[\"node/ref\",\"page-0\"],\"node/score\",0]"
            "[[\"node/ref\",\"page-0\"],\"node/size\",0]"
            "[[\"node/ref\",\"page-0\"],\"node/tags\",\"a\"]"
            "[[\"node/ref\",\"page-0\"],\"node/tags\",\"t0\"]"
            "[[\"node/ref\",\"page-0\"],\"node/title\",\"Page 0\"]"
            "[[\"node/ref\",\"page-0\"],\"rel/links\",[\"node/ref\",\"page-0\"]]"
            "[[\"node/ref\",\"page-0\"],\"rel/links\",[\"node/ref\",\"page-1\"]]"
            "[[\"node/ref\",\"page-0\"],\"rel/links\",[\"node/ref\",\"page-2\"]]"]
           (:facts ent)))
    (testing "an entity with no identity is left out, and so is a reference to one"
      (let [db (d/db-with db [{:db/id -1 :node/title "nameless"}
                              [:db/add [:node/ref "page-1"] :rel/parent -1]])]
        (is (= (merkle/tree (graph 3)) (merkle/tree db)))))))

(deftest the-tree-is-the-sets-whatever-the-order
  (let [a (merkle/tree (graph 400))
        b (merkle/tree (graph 400 reverse))]
    (is (= (:root a) (:root b)) "made in another order, with other numbers: the same root")
    (is (= "b0eec2c976d3f1588c26bffe2e94a9b6" (:root a)) "and the same on both sides")
    (is (< 1 (count (filter #(pos? (:depth %)) (vals (:nodes a))))) "more than one level")
    (is (< 10 (count (merkle/leaves (:nodes a) (:root a)))))
    (is (= (:facts a) (reduce + (map (comp count :facts) (merkle/entities (graph 400))))))))

(deftest a-change-touches-its-path
  (let [db  (graph 400)
        a   (merkle/tree db)
        b   (merkle/tree (d/db-with db [[:db/add [:node/ref "page-17"] :node/title "Changed"]]) a)
        new (remove (set (keys (:nodes a))) (keys (:nodes b)))]
    (is (not= (:root a) (:root b)))
    (is (= 1 (count (filter #(zero? (:depth ((:nodes b) %))) new))) "one leaf")
    (is (<= (count new) 6) "and the nodes above it")
    (is (= {:retract ["[[\"node/ref\",\"page-17\"],\"node/title\",\"Page 17\"]"]
            :assert  ["[[\"node/ref\",\"page-17\"],\"node/title\",\"Changed\"]"]}
           (merkle/difference a (:nodes b) (:root b))))
    (testing "a leaf the same is the one made before"
      (let [h (first (merkle/leaves (:nodes b) (:root b)))]
        (is (identical? ((:nodes a) h) ((:nodes b) h)))))))

(defn- changed
  "A graph changed in every way a copy must follow: a value, a many-valued one, a page
  gone (and the links to it), a page come, a reference moved, an identity given."
  [db]
  (-> db
      (d/db-with [[:db/add [:node/ref "page-3"] :node/title "Three"]
                  [:db/retract [:node/ref "page-4"] :node/tags "a"]
                  [:db/add [:node/ref "page-4"] :node/tags "new"]
                  [:db.fn/retractEntity [:node/ref "page-9"]]
                  {:node/ref "page-new" :node/title "New" :rel/links [[:node/ref "page-1"]] :rel/parent [:node/ref "page-2"]}
                  [:db/add [:node/ref "page-5"] :rel/parent [:node/ref "page-6"]]
                  [:db/add [:node/ref "page-6"] :anchor/id "an-anchor"]
                  {:anchor/id "only-an-anchor" :node/title "Anchored"}])))

(deftest a-copy-is-brought-to-another-by-the-difference
  (let [was (graph 120)
        now (changed was)
        a   (merkle/tree was)
        b   (merkle/tree now)
        diff (merkle/difference a (:nodes b) (:root b))
        brought (merkle/patch was diff)]
    (is (= (:root b) (:root (merkle/tree brought))))
    (testing "and back"
      (is (= (:root a) (:root (merkle/tree (merkle/patch brought (merkle/difference b (:nodes a) (:root a))))))))
    (testing "the facts as data, as they travel"
      (let [data {:retract (mapv platform/read-json (:retract diff)) :assert (mapv platform/read-json (:assert diff))}]
        (is (= (:root b) (:root (merkle/tree (merkle/patch was data)))))))
    (testing "under a schema that says more"
      (let [schema' (assoc schema :node/new {:db/cardinality :db.cardinality/many})
            moved   (merkle/patch was diff schema')]
        (is (= schema' (:schema moved)))
        (is (= (:root b) (:root (merkle/tree moved))))))))

(defn- walk
  "A copy holding `mine` walks down the tree `theirs` as a server would answer it, each
  answer the nodes asked for as data -> {:got :asked}."
  [mine theirs]
  (loop [got {} asked [] round 0]
    (let [want (merkle/wanted mine got (:root theirs))]
      (if (or (empty? want) (> round 20))
        {:got got :asked asked}
        (recur (into got (for [h want] [h (merkle/received h (merkle/node-data ((:nodes theirs) h)))]))
               (conj asked (count want))
               (inc round))))))

(deftest a-copy-walks-down-to-what-differs
  (let [was  (graph 400)
        now  (changed was)
        mine (merkle/tree was)
        theirs (merkle/tree now)
        {:keys [got asked]} (walk mine theirs)]
    (is (every? some? (vals got)) "every node is what its hash says")
    (is (<= (count asked) 6) "a round a level")
    (is (< (count (filter #(zero? (:depth %)) (vals got)))
           (/ (count (merkle/leaves (:nodes theirs) (:root theirs))) 3))
        "only the leaves that differ")
    (let [diff (merkle/difference mine (merge (:nodes mine) got) (:root theirs))]
      (is (= (:root theirs) (:root (merkle/tree (merkle/patch was diff))))))
    (testing "a copy that holds the same asks nothing"
      (is (= [] (merkle/wanted theirs {} (:root theirs)))))
    (testing "nothing held: every node"
      (let [{:keys [got]} (walk (merkle/tree (d/empty-db schema)) theirs)]
        (is (= (set (keys (:nodes theirs))) (set (keys got))))))))

(deftest a-node-that-is-not-its-hash-is-refused
  (let [t (merkle/tree (graph 50))
        [h n] (first (filter #(zero? (:depth (val %))) (:nodes t)))
        sent (merkle/node-data n)]
    (is (= n (merkle/received h sent)))
    (is (nil? (merkle/received h (update sent "facts" #(conj (vec %) [["node/ref" "x"] "node/title" "forged"])))))
    (let [[h n] (first (filter #(pos? (:depth (val %))) (:nodes t)))]
      (is (some? (merkle/received h (merkle/node-data n))))
      (is (nil? (merkle/received h (update (merkle/node-data n) "children" #(vec (reverse %)))))))))

(deftest an-empty-graph-has-a-tree
  (let [t (merkle/tree (d/empty-db schema))]
    (is (= (merkle/leaf-hash []) (:root t)))
    (is (= 0 (:facts t)))))
