(ns co.fwoar.moldable.interact-test
  "What a port is told to clear of a view that accepted its command
  (co.fwoar.moldable.interact/accepted-clears): the same on the JVM (clojure -M:test)
  and in JavaScript (the :test build of shadow-cljs.edn, run by node) — for any
  collection of live names a port gives it, a set included (the browser's fresh
  files views are a set: in JavaScript a set cannot be destructured by position)."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.interact :as interact]))

(deftest what-is-cleared-of-an-accepting-view
  (let [held {"chosen/value" ["a.txt"]}
        want {"release" {"chosen/value" ["a.txt"]} "clear" ["name/value"]}]
    (testing "done or shown afresh: its files let go of, its fields emptied — whatever collection names them"
      (is (= want (interact/accepted-clears "done" ["name/value" "chosen/value"] held)))
      (is (= want (interact/accepted-clears "shown" #{"name/value" "chosen/value"} held)))
      (is (= want (interact/accepted-clears "done" (list "chosen/value" "name/value" "name/value") held)))
      (is (= {"release" {} "clear" []} (interact/accepted-clears "shown" #{} {}))))
    (testing "anything else: nothing"
      (is (= {"release" {} "clear" []} (interact/accepted-clears "not done" #{"name/value"} held))))))
