(ns co.fwoar.moldable.differing-test
  "How a text differs from another, and two changes of one text put together."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.differing :as differing]))

(deftest what-is-shown-of-a-change
  (is (nil? (differing/differences "the same" "the same")))
  (is (= [[0 "same" "a "] [0 "removed" "small"] [0 "added" "large"] [0 "same" " house"]]
         (differing/differences "a small house" "a large house")))
  (testing "a space between two changed words goes with them"
    (is (= [[0 "same" "a "] [0 "removed" "small red"] [0 "added" "large blue"] [0 "same" " house"]]
           (differing/differences "a small red house" "a large blue house"))))
  (testing "a date is changed whole"
    (is (= [[0 "removed" "2026-01-05"] [0 "added" "2026-02-05"]] (differing/differences "2026-01-05" "2026-02-05"))))
  (testing "nothing, and something"
    (is (= [[0 "added" "new"]] (differing/differences "" "new")))
    (is (= [[0 "removed" "old"]] (differing/differences "old" nil))))
  (testing "a line that went, a line that came, and what is far from both left out"
    (let [ls (mapv #(str "line " %) (range 20))]
      (is (= [[0 "skipped" "8 lines the same"] [1 "same" "line 8"] [2 "same" "line 9"]
              [3 "removed" "line 10"]
              [4 "same" "line 11"] [5 "same" "line 12"] [6 "skipped" "7 lines the same"]]
             (differing/differences (str/join "\n" ls) (str/join "\n" (concat (take 10 ls) (drop 11 ls)))))))))

(deftest two-changes-put-together
  (let [base "one two three\n\nfour five six\n\nseven"]
    (testing "of different lines, and of different words of one line"
      (is (= {"text" "ONE two three\n\nfour five six\n\nSEVEN" "clashes" []}
             (differing/merged base "ONE two three\n\nfour five six\n\nseven" "one two three\n\nfour five six\n\nSEVEN")))
      (is (= {"text" "ONE two THREE\n\nfour five six\n\nseven" "clashes" []}
             (differing/merged base "ONE two three\n\nfour five six\n\nseven" "one two THREE\n\nfour five six\n\nseven"))))
    (testing "of the same words: mine stands, and the clash is said"
      (is (= {"text" "un two three\n\nfour five six\n\nseven" "clashes" [["un" "uno"]]}
             (differing/merged base "un two three\n\nfour five six\n\nseven" "uno two three\n\nfour five six\n\nseven"))))
    (testing "a line one took away and the other changed is a clash"
      (is (= [["" "four 5 six"]]
             (get (differing/merged base "one two three\n\n\nseven" "one two three\n\nfour 5 six\n\nseven") "clashes"))))
    (testing "lines both put in at one place are both kept, mine first: nothing was taken away"
      (is (= {"text" "a\n\nmine\n\ntheirs\n" "clashes" []}
             (differing/merged "a\n" "a\n\nmine\n" "a\n\ntheirs\n"))))
    (testing "the same change made by both"
      (is (= {"text" "x" "clashes" []} (differing/merged base "x" "x"))))
    (testing "a value that is one word is never half of each"
      (is (= {"text" "2026-02-05" "clashes" [["2026-02-05" "2026-01-07"]]}
             (differing/merged "2026-01-05" "2026-02-05" "2026-01-07"))))
    (testing "what both began from is not known"
      (is (= {"text" "mine" "clashes" [["mine" "theirs"]]} (differing/merged nil "mine" "theirs"))))))

(defn- next-of [seed] (mod (+ (* seed 1103515245) 12345) 2147483648))

(defn- some-text
  "A text of a few lines of a few words, and the seed after it."
  [seed]
  (loop [n (+ 1 (mod (quot seed 65536) 14)), s (next-of seed), out ""]
    (if (zero? n)
      [out s]
      (recur (dec n) (next-of s) (str out (nth ["a" "b" "c" " " " " "\n" "dd"] (mod (quot s 65536) 7)))))))

(deftest whatever-the-texts
  (loop [n 1500, seed 7]
    (when (pos? n)
      (let [[base s] (some-text seed), [mine s] (some-text s), [theirs s] (some-text s)
            shown  (differing/differences base mine)
            made   (fn [kinds] (->> shown (partition-by first)
                                    (keep (fn [line] (when (some (comp kinds second) line)
                                                       (apply str (map last (filter (comp kinds second) line))))))
                                    vec))]
        ;; what is shown is the one text without what was added, and the other without what
        ;; was removed (nothing is left out of texts this short but where it says so)
        (when (and shown (not-any? #(= "skipped" (second %)) shown))
          (is (= (remove empty? (str/split base #"\n" -1)) (remove empty? (made #{"same" "removed"}))) (pr-str base mine))
          (is (= (remove empty? (str/split mine #"\n" -1)) (remove empty? (made #{"same" "added"}))) (pr-str base mine)))
        ;; one side unchanged: the other's change, whole, and nothing to settle
        (is (= {"text" mine "clashes" []} (differing/merged base mine base)))
        (is (= {"text" theirs "clashes" []} (differing/merged base base theirs)))
        ;; which is mine and which theirs decides only the words both changed, and which of
        ;; the lines put in at one place come first
        (let [one (differing/merged base mine theirs), other (differing/merged base theirs mine)]
          (when (empty? (get one "clashes"))
            (is (= (frequencies (str/split-lines (get one "text"))) (frequencies (str/split-lines (get other "text"))))
                (pr-str base mine theirs))))
        (recur (dec n) s)))))
