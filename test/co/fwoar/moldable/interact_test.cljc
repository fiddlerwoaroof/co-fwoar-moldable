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

(deftest what-the-session-wrote-itself-is-drawn-again
  ;; facts#fb0046ce: after the reader's own write, what is shown is drawn again whole;
  ;; a change from elsewhere is still only noted (facts#8d71877c)
  (testing "told it is the session's own doing, another drawing is drawn, not noted"
    (is (= "draw" (interact/underneath {"shown" true "whole" true "same" false "own" true})))
    (is (= "note" (interact/underneath {"shown" true "whole" true "same" false "own" false})))
    (is (= "note" (interact/underneath {"shown" true "whole" true "same" false})))
    (is (= "keep" (interact/underneath {"shown" true "whole" true "same" true "own" true}))
        "the same drawing is still kept"))
  (testing "a UI that follows a source shows work going on: watched, not read, it is drawn (facts#7ac442e1)"
    (is (= "draw" (interact/underneath {"shown" true "whole" true "same" false "follows" true})))
    (is (= "keep" (interact/underneath {"shown" true "whole" true "same" true "follows" true}))))
  (testing "a write is held by what was shown, once, until a rebuild has ended"
    (let [held (-> [] (interact/wrote ["page" "a"]) (interact/wrote ["ui" "tickets"]) (interact/wrote ["page" "a"]))]
      (is (= [["page" "a"] ["ui" "tickets"]] held))
      (is (= {"own" true "written" []} (interact/rebuilt held ["page" "a"])))
      (is (= {"own" false "written" []} (interact/rebuilt held ["page" "b"]))
          "another page shown: not the reader's doing, and the writes are let go of all the same")
      (is (= {"own" false "written" []} (interact/rebuilt [] ["page" "a"])) "nothing written: from elsewhere")
      (is (= {"own" true "written" []} (interact/rebuilt [["doc" {"page" "a"}]] ["doc" {"page" "a"}]))
          "a key is compared as a value"))))
