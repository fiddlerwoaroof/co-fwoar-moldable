(ns co.fwoar.moldable.json
  "A value written as JSON text, the same bytes on the JVM and in JavaScript.

  What is drawn must be the same wherever it is drawn, and the two platforms'
  own writers are not: the JVM's (clojure.data.json) writes a slash as `\\/`,
  every character beyond ASCII as `\\uXXXX`, an integral double as `1.0` and a
  namespaced keyword key with its namespace; a browser's (JSON.stringify over
  clj->js) writes `/`, the character itself, `1` and the key's name alone. So
  nothing that reaches a drawing — an attribute holding a command, a cell holding
  a collection — is written by either: it is written here, by plain string code.

  The spelling is JSON.stringify's, which any JSON reader takes:

    a string    `\"` and `\\` escaped; \\b \\f \\n \\r \\t by those names; any other
                character below U+0020 and a surrogate with no partner as
                `\\uxxxx` (lower-case hex); everything else — `/`, `<`, `&`,
                characters beyond ASCII, U+2028 and U+2029 — as itself. (What
                the text is then put in escapes what that needs: `esc` for
                HTML.)
    a number    an integer in digits; a double as JavaScript prints it (`1`
                for 1.0, `0.5`, `1e+21`, `1e-7`); NaN and the infinities `null`
    a keyword   as a value its name (`:a/b` → \"b\": what both platforms
                always wrote); as a map's key the whole of it without the
                colon (`:a/b` → \"a/b\")
    a symbol    its text
    a map       its entries in the order it holds them — except a map of more
                than eight entries that is not sorted, whose order belongs to
                the platform's hashing: it is written in the order of its
                written keys
    a set       an array, in the order of its elements' written text
    a sequence  an array
    an instant  the string a JavaScript Date writes for itself
                (`2026-01-02T03:04:05.000Z`); a UUID its text
    nil         `null`

  Anything else throws: a drawing that holds it would differ by platform."
  (:require [clojure.string :as str]))

(defn- code [s i] #?(:clj (int (.charAt ^String s (int i))) :cljs (.charCodeAt s i)))

(def ^:private hex "0123456789abcdef")

(defn- u-escape [c]
  (str "\\u"
       (nth hex (bit-and (bit-shift-right c 12) 15)) (nth hex (bit-and (bit-shift-right c 8) 15))
       (nth hex (bit-and (bit-shift-right c 4) 15)) (nth hex (bit-and c 15))))

(defn- high-surrogate? [c] (and (>= c 0xD800) (<= c 0xDBFF)))
(defn- low-surrogate? [c] (and (>= c 0xDC00) (<= c 0xDFFF)))

(defn- write-string [s]
  (let [n (count s)]
    (loop [i 0, out ["\""]]
      (if (>= i n)
        (str/join (conj out "\""))
        (let [c (code s i)]
          (cond
            (= c 34) (recur (inc i) (conj out "\\\""))
            (= c 92) (recur (inc i) (conj out "\\\\"))
            (= c 8)  (recur (inc i) (conj out "\\b"))
            (= c 12) (recur (inc i) (conj out "\\f"))
            (= c 10) (recur (inc i) (conj out "\\n"))
            (= c 13) (recur (inc i) (conj out "\\r"))
            (= c 9)  (recur (inc i) (conj out "\\t"))
            (< c 32) (recur (inc i) (conj out (u-escape c)))
            ;; a pair is two characters of the text, written as they are
            (and (high-surrogate? c) (< (inc i) n) (low-surrogate? (code s (inc i))))
            (recur (+ i 2) (conj out (subs s i (+ i 2))))
            (or (high-surrogate? c) (low-surrogate? c)) (recur (inc i) (conj out (u-escape c)))
            :else (recur (inc i) (conj out (subs s i (inc i))))))))))

#?(:clj
   (defn- write-double
     "A double as JavaScript's Number::toString prints it: plain digits from 1e-6
  up to 1e21, an exponent (`e+21`, `e-7`) beyond."
     [^double d]
     (cond
       (or (Double/isNaN d) (Double/isInfinite d)) "null"
       (zero? d) "0"
       :else
       (let [b   (BigDecimal. (Double/toString d))
             a   (Math/abs d)
             neg (when (neg? d) "-")]
         (if (and (>= a 1e-6) (< a 1e21))
           (.toPlainString (.stripTrailingZeros b))
           (let [u      (.unscaledValue (.stripTrailingZeros (.abs b)))
                 digits (str u)
                 ;; the value is 0.d1d2… × 10^(exp+1): exp is the exponent of its first digit
                 exp    (- (dec (count digits)) (.scale (.stripTrailingZeros (.abs b))))]
             (str neg (subs digits 0 1) (when (> (count digits) 1) (str "." (subs digits 1)))
                  "e" (if (neg? exp) "-" "+") (Math/abs (long exp)))))))))

(defn- write-number [x]
  #?(:clj  (cond
             (or (integer? x) (instance? java.math.BigInteger x)) (str x)
             (ratio? x) (write-double (double x))
             :else (write-double (double x)))
     :cljs (if (js/isFinite x) (str x) "null")))

(defn- key-text [k]
  (cond
    (string? k)  k
    (keyword? k) (subs (str k) 1)
    (symbol? k)  (str k)
    (nil? k)     "null"
    (number? k)  (write-number k)
    (boolean? k) (str k)
    :else (throw (ex-info "json: a map's key must be a string, a keyword, a symbol or a number" {:key k}))))

(defn write
  "`x` as JSON text: the same text on the JVM and in JavaScript (see the
  namespace's account of the spelling)."
  [x]
  (cond
    (nil? x)     "null"
    (string? x)  (write-string x)
    (boolean? x) (str x)
    (number? x)  (write-number x)
    (keyword? x) (write-string (name x))
    (symbol? x)  (write-string (str x))
    (map? x)     (let [entries (map (fn [[k v]] [(key-text k) v]) x)
                       entries (if (and (> (count x) 8) (not (sorted? x))) (sort-by first entries) entries)]
                   (str "{" (str/join "," (map (fn [[k v]] (str (write-string k) ":" (write v))) entries)) "}"))
    (set? x)     (str "[" (str/join "," (sort (map write x))) "]")
    (or (sequential? x) (coll? x)) (str "[" (str/join "," (map write x)) "]")
    (uuid? x)    (write-string (str x))
    (char? x)    (write-string (str x))
    (inst? x)    (write-string #?(:clj  (.format (.withZone (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'")
                                                            java.time.ZoneOffset/UTC)
                                                 (java.time.Instant/ofEpochMilli (inst-ms x)))
                                  :cljs (.toISOString x)))
    :else (throw (ex-info "json: a value that cannot be written" {:value #?(:clj (str (class x)) :cljs (str (type x)))}))))
