(ns co.fwoar.moldable.kept-test
  "What a view drawn apart from its UI is kept under (co.fwoar.moldable.kept): the
  same view of the same object in the same state over the same basis is one key,
  and anything it was drawn of changed is another."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.kept :as kept]))

(def asked {:basis "b1" :name "inspect" :source "" :state {"path" "person:1" "tab" nil}
            :object "person:1" :view "object-facts" :type "person"})

(deftest what-a-view-is-kept-under
  (testing "the same drawing of the UI, or another over the same basis: the same key"
    (is (= (kept/view-key asked) (kept/view-key (assoc asked :state {"path" "person:1"}))))
    (is (= (kept/view-key (assoc asked :state {"a" "1" "b" {"y" 2 "x" 1}}))
           (kept/view-key (assoc asked :state (array-map "b" (array-map "x" 1 "y" 2) "a" "1"))))))
  (testing "another graph, object, view, state, UI or reader: another key"
    (doseq [changed [{:basis "b2"} {:object "person:2"} {:view "person-hail"}
                     {:state {"path" "person:1" "tab" "facts"}} {:name "other"} {:source "{}"}
                     {:type "work"}]]
      (is (not= (kept/view-key asked) (kept/view-key (merge asked changed))) (pr-str changed))))
  (testing "no basis: nothing is kept"
    (is (nil? (kept/view-key (dissoc asked :basis))))))

(deftest keeping
  (let [a (kept/remember kept/none "a" :x)]
    (is (= :x (kept/recall a "a")))
    (is (nil? (kept/recall a "b")))
    (testing "let go of only while it is still what is kept"
      (is (nil? (kept/recall (kept/forget a "a" :x) "a")))
      (is (= :y (kept/recall (kept/forget (kept/remember a "a" :y) "a" :x) "a"))))
    (testing "the oldest goes beyond the limit; one asked again is the newest"
      (let [full (reduce #(kept/remember %1 (str %2) %2) a (range kept/limit))]
        (is (nil? (kept/recall full "a")))
        (is (= kept/limit (count (:by full)) (count (:order full))))
        (let [again (kept/remember (kept/remember full "0" 0) "new" :n)]
          (is (= 0 (kept/recall again "0")))
          (is (nil? (kept/recall again "1"))))))))
