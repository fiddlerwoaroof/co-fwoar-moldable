(ns co.fwoar.moldable.shared-list-test
  "Copies of a list that were apart agree once each has what the others had."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.shared-list :as sl]))

(defn- titles [l] (mapv #(get % "title") (sl/items l)))

(deftest added-and-removed-apart
  (let [start (-> sl/empty-list (sl/add "home" "a" {"title" "Kettle"}) (sl/add "home" "b" {"title" "Lamp"}))
        home  (-> start (sl/add "home" "c" {"title" "Rug"}) (sl/remove-item "home" "a"))
        edge  (-> start (sl/add "edge" "d" {"title" "Vase"}) (sl/change "edge" "a" {"title" "Red kettle"}))
        both  (sl/merge-lists home edge)]
    (is (= both (sl/merge-lists edge home)))
    (is (= ["Lamp" "Rug" "Vase"] (titles both))
        "both sides' items are there; one removed stays removed though it was changed elsewhere")
    (is (= both (sl/merge-lists both home)) "merged twice, the same")))

(deftest what-is-sent-is-what-is-missing
  (let [start (sl/add sl/empty-list "home" "a" {"title" "Kettle"})
        edge  (sl/add start "edge" "b" {"title" "Lamp"})]
    (is (= #{"b"} (set (keys (get (sl/since edge start) "items")))))
    (is (nil? (sl/since start edge)))
    (is (= edge (sl/merge-lists start (sl/since edge start))))))

(deftest a-change-after-a-change-seen-is-the-one-kept
  (let [a (sl/add sl/empty-list "z" "i" {"title" "one"})
        b (sl/change (sl/merge-lists sl/empty-list a) "a" "i" {"title" "two"})]
    (is (= ["two"] (titles (sl/merge-lists a b))) "whatever the replicas are called")))

(defn- step [^java.util.Random r copies n]
  (let [who (nth ["home" "edge" "phone"] (.nextInt r 3))
        l   (copies who)
        ids (vec (sort (keys (get l "items"))))
        id  (when (seq ids) (nth ids (.nextInt r (count ids))))]
    (case (.nextInt r 4)
      0 (assoc copies who (sl/add l who (str who n) {"title" (str "t" n)}))
      1 (if id (assoc copies who (sl/remove-item l who id)) copies)
      2 (if id (assoc copies who (sl/change l who id {"title" (str "c" n)})) copies)
      ;; one hears from another: whole, or what it lacks
      3 (let [from (copies (nth ["home" "edge" "phone"] (.nextInt r 3)))]
          (assoc copies who (if (.nextBoolean r)
                              (sl/merge-lists l from)
                              (if-let [d (sl/since from l)] (sl/merge-lists l d) l)))))))

(deftest copies-converge
  (doseq [seed (range 400)]
    (let [r      (java.util.Random. seed)
          copies (reduce (partial step r) (zipmap ["home" "edge" "phone"] (repeat sl/empty-list)) (range 40))
          [a b c] (vals copies)
          all    (sl/merge-lists (sl/merge-lists a b) c)]
      (testing (str "seed " seed)
        (is (= all (sl/merge-lists c (sl/merge-lists b a))) "in any order, however grouped")
        (is (= all (sl/merge-lists a all)) "nothing is undone by an older copy")
        (is (every? #(let [d (sl/since all %)] (= (sl/items all) (sl/items (if d (sl/merge-lists % d) %)))) [a b c])
            "each is brought level by what it lacks")))))
