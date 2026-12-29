(ns co.fwoar.moldable.differing
  "How one text differs from another, and two changes of one text put together: what a
  person is shown of a change that met another's, and what they start from to settle it.

  A text is compared by its lines, and where lines were changed by their words (a run of
  what is not a space, so a date or a number is changed whole and never half of it). Pure
  functions of strings, the same on every side."
  (:require [clojure.string :as str]))

(def ^:private most
  "The largest table two sequences are compared by (one's length times the other's, once
  what they begin and end with alike is left out): beyond it one is said to be wholly in
  the other's place."
  1000000)

(defn- alike
  "How many of `a` and `b` are the same, from the front."
  [a b]
  (count (take-while true? (map = a b))))

(defn- table
  "The lengths of the longest common subsequences of every tail of `a` with every tail of
  `b`: cell i, j at i * (count b + 1) + j."
  [a b]
  (let [n (count a), m (count b), w (inc m)
        cells (int-array (* (inc n) w))]
    (loop [i (dec n)]
      (when (>= i 0)
        (let [x (nth a i)]
          (loop [j (dec m)]
            (when (>= j 0)
              (aset cells (+ (* i w) j)
                    (int (if (= x (nth b j))
                           (inc (aget cells (+ (* (inc i) w) (inc j))))
                           (max (aget cells (+ (* (inc i) w) j)) (aget cells (+ (* i w) (inc j)))))))
              (recur (dec j)))))
        (recur (dec i))))
    cells))

(defn- pairs
  "Where two sequences are the same, in order: [[i j] ...], each an index of `a` and the
  index of `b` that holds the same."
  [a b]
  (let [a (vec a), b (vec b)
        front (alike a b)
        back  (alike (rseq (subvec a front)) (rseq (subvec b front)))
        a'    (subvec a front (- (count a) back))
        b'    (subvec b front (- (count b) back))
        n     (count a'), m (count b'), w (inc m)
        middle (when (and (pos? n) (pos? m) (<= (* n m) most))
                 (let [cells (table a' b')]
                   (loop [i 0, j 0, out []]
                     (cond
                       (or (= i n) (= j m)) out
                       (= (nth a' i) (nth b' j)) (recur (inc i) (inc j) (conj out [(+ front i) (+ front j)]))
                       (>= (aget cells (+ (* (inc i) w) j)) (aget cells (+ (* i w) (inc j)))) (recur (inc i) j out)
                       :else (recur i (inc j) out)))))]
    (-> (mapv #(vector % %) (range front))
        (into middle)
        (into (map #(vector (+ (- (count a) back) %) (+ (- (count b) back) %))) (range back)))))

(defn- changes
  "`a` made into `b`, in order: [[:same xs] | [:changed from to] ...]."
  [a b]
  (let [a (vec a), b (vec b)]
    (loop [ps (pairs a b), i 0, j 0, same [], out []]
      (let [[pi pj] (or (first ps) [(count a) (count b)])
            gap?    (or (< i pi) (< j pj))
            out     (cond-> out (and gap? (seq same)) (conj [:same same]))
            same    (if gap? [] same)
            out     (cond-> out gap? (conj [:changed (subvec a i pi) (subvec b j pj)]))]
        (if (seq ps)
          (recur (rest ps) (inc pi) (inc pj) (conj same (nth a pi)) out)
          (cond-> out (seq same) (conj [:same same])))))))

(defn- lines [s] (str/split (str s) #"\n" -1))

(defn- space? [c] (contains? #{" " "\t" "\n" "\r" "\u00a0"} (str c)))

(defn- words
  "A text as its words and the spaces between them, in order: joined, they are the text."
  [s]
  (mapv #(apply str %) (partition-by space? (str s))))

;; ---------------------------------------------------------------- what is shown

(defn- runs
  "One text made into another by its words: [[kind text] ...], kinds \"same\" \"removed\"
  \"added\". A space between two changed words is changed with them."
  [from to]
  (let [parts (changes (words from) (words to))
        only-space? (fn [[k xs]] (and (= :same k) (every? #(every? space? %) xs)))
        parts (loop [[x y z & more] parts, out []]
                (cond
                  (nil? x) out
                  (and z (= :changed (first x)) (only-space? y) (= :changed (first z)))
                  (let [between (second y)]
                    (recur (cons [:changed (concat (nth x 1) between (nth z 1)) (concat (nth x 2) between (nth z 2))] more) out))
                  :else (recur (cond->> more z (cons z) y (cons y)) (conj out x))))]
    (vec (mapcat (fn [[k one other]]
                   (if (= :same k)
                     [["same" (apply str one)]]
                     (cond-> []
                       (seq one)   (conj ["removed" (apply str one)])
                       (seq other) (conj ["added" (apply str other)]))))
                 parts))))

(def ^:private around "How many unchanged lines are shown on either side of a change." 2)

(defn- of-lines [kind ls] (mapv (fn [l] [[kind l]]) ls))

(defn- changed-lines
  "Lines in the place of others, as lines of runs: a line for a line where there are as many
  of the one as of the other, else those that went and then those that came."
  [from to]
  (if (= (count from) (count to))
    (mapv runs from to)
    (into (of-lines "removed" from) (of-lines "added" to))))

(defn- folded
  "Unchanged lines with those far from any change left out, and said to be."
  [ls first? last?]
  (let [head (if first? 0 around)
        tail (if last? 0 around)
        out  (- (count ls) head tail)]
    (if (> out 1)
      (vec (concat (of-lines "same" (take head ls))
                   [[["skipped" (str out " lines the same")]]]
                   (of-lines "same" (take-last tail ls))))
      (of-lines "same" ls))))

(defn differences
  "What would have to change in `from` to make it `to`, as rows: [[line kind text] ...] —
  the line (from 0) a run of text is on, and whether it is the \"same\", \"removed\" or
  \"added\"; unchanged lines far from any change are one line, \"skipped\", that says how
  many. No row where the two are the same."
  [from to]
  (when-not (= (str from) (str to))
    (let [parts (changes (lines from) (lines to))
          n     (count parts)]
      (vec (for [[i line] (map-indexed vector
                                       (mapcat (fn [i [k one other]]
                                                 (if (= :same k)
                                                   (folded one (zero? i) (= i (dec n)))
                                                   (changed-lines one other)))
                                               (range) parts))
                 [kind text] line
                 :when (or (seq text) (= 1 (count line)))]
             [i kind text])))))

;; ------------------------------------------------------------ two changes put together

(defn- together
  "Two sequences each made of `base`, put together: [[who xs base mine theirs] ...] in order
  — `who` changed it (:none :mine :theirs :both, the same way, or :clash, each its own) and
  what stands there (nil of a clash)."
  [base mine theirs]
  (let [base (vec base), mine (vec mine), theirs (vec theirs)
        in-mine   (into {} (pairs base mine))
        in-theirs (into {} (pairs base theirs))
        end [(count base) (count mine) (count theirs)]]
    (loop [i 0, m 0, t 0, out []]
      (let [[j mj tj] (or (first (for [j (range i (count base))
                                       :when (and (in-mine j) (in-theirs j))]
                                   [j (in-mine j) (in-theirs j)]))
                          end)
            b  (subvec base i j), x (subvec mine m mj), y (subvec theirs t tj)
            out (cond
                  (= [] b x y) out
                  (= x y) (conj out [:both x b x y])
                  (= x b) (conj out [:theirs y b x y])
                  (= y b) (conj out [:mine x b x y])
                  :else   (conj out [:clash nil b x y]))]
        (if (= [j mj tj] end)
          out
          (recur (inc j) (inc mj) (inc tj) (conj out [:none [(nth base j)]])))))))

(defn merged
  "Two texts each made of `base`, put together -> {\"text\" (both changes in it; where the
  two changed the same words, `mine`) \"clashes\" [[mine theirs] ...] (those words)}. Lines
  both put in at one place are both there, `mine` first. Where
  `base` is not known (nil) nothing can be told of who changed what: `mine`, and the whole a
  clash unless they are the same."
  [base mine theirs]
  (let [mine (str mine), theirs (str theirs)]
    (cond
      (= mine theirs) {"text" mine "clashes" []}
      (nil? base)     {"text" mine "clashes" [[mine theirs]]}
      :else
      (let [join   (fn [ls] (str/join "\n" ls))
            by-words (fn [b x y]
                       (let [parts (together (words (join b)) (words (join x)) (words (join y)))]
                         {:lines   (lines (apply str (mapcat (fn [[_ xs _ m _]] (or xs m)) parts)))
                          :clashes (vec (for [[who _ _ m t] parts :when (= :clash who)]
                                          [(apply str m) (apply str t)]))}))
            parts  (for [[who xs b x y] (together (lines base) (lines mine) (lines theirs))]
                     (cond
                       (not= :clash who) {:lines xs}
                       ;; (lines each put in at one place: neither took anything away)
                       (empty? b) {:lines (into x y)}
                       ;; (lines one of them took away: whole)
                       (some empty? [x y]) {:lines x :clashes [[(join x) (join y)]]}
                       :else (by-words b x y)))]
        {"text"    (join (mapcat :lines parts))
         "clashes" (vec (mapcat :clashes parts))}))))
