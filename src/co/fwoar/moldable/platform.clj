(ns co.fwoar.moldable.platform
  "What the JVM and JavaScript do each in its own way, in one place: the few
  primitives the portable code (.cljc) asks of the machine it runs on, here for the
  JVM and in platform.cljs, beside this, for JavaScript. The two files define the same
  names and give the same answers — what is drawn must be the same bytes wherever it
  is drawn — so the code that calls them does not know which side it is on.

  What belongs here is small and has no portable spelling. Logic does not: it is
  written once, in the portable code."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import (java.net URLDecoder URLEncoder)
           (java.nio.charset StandardCharsets)
           (java.text Normalizer Normalizer$Form)
           (java.time Instant ZoneOffset)
           (java.time.format DateTimeFormatter)
           (java.util Locale)))

;; ------------------------------------------------------------------------- text

(defn code-at "The code of the character at `i` of a text (a UTF-16 unit)." [s i]
  (int (.charAt ^String s (int i))))

(defn decomposed "Text with its accents as characters of their own (Unicode's NFD)." [s]
  (Normalizer/normalize (str s) Normalizer$Form/NFD))

(defn spans
  "Where a pattern (a regular expression's source) occurs in a text, in order ->
  [[start end] ...]."
  [pattern s]
  (let [m (re-matcher (re-pattern pattern) s)]
    (loop [found []]
      (if (.find m) (recur (conj found [(.start m) (.end m)])) found))))

;; ------------------------------------------------------------- a URL's component

(defn encode-component
  "Text as one URL component, as JavaScript's encodeURIComponent writes it: everything
  but letters, digits and - _ . ! ~ * ' ( ) escaped."
  [s]
  (-> (URLEncoder/encode (str s) StandardCharsets/UTF_8)
      ;; URLEncoder writes a space as + and escapes ! ' ( ) ~, which encodeURIComponent leaves
      (str/replace "+" "%20") (str/replace "%21" "!") (str/replace "%27" "'")
      (str/replace "%28" "(") (str/replace "%29" ")") (str/replace "%7E" "~")))

(defn decode-component
  "The text one URL component writes (a + is a +). Throws where an escape is not one."
  [s]
  (URLDecoder/decode (str/replace (str s) "+" "%2B") StandardCharsets/UTF_8))

;; ---------------------------------------------------------- values as text, and back

(defn read-json "JSON text -> data, an object's keys as strings." [text] (json/read-str text))

(defn- double-text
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
               "e" (if (neg? exp) "-" "+") (Math/abs (long exp))))))))

(defn number-json
  "A number as JSON.stringify writes it (`1` for 1.0, `1e+21`; NaN and the infinities
  `null`)."
  [x]
  (if (or (integer? x) (instance? java.math.BigInteger x))
    (str x)
    (double-text (double x))))

(defn instant-text "An instant as a JavaScript Date writes itself (`2026-01-02T03:04:05.000Z`)." [x]
  (.format (.withZone (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSS'Z'") ZoneOffset/UTC)
           (Instant/ofEpochMilli (inst-ms x))))

(defn fixed "A number with `n` decimals, as JavaScript's toFixed writes it." [x n]
  (String/format Locale/ROOT (str "%." n "f") (into-array Object [(double x)])))

;; ------------------------------------------------------------------------ values

(defn type-name "What kind of value the platform says this is, for an error to say." [x]
  (str (class x)))

(defn identity-token
  "A token for this very value, made without hashing or comparing what it holds (a
  database): the same for the same one, another for another."
  [x]
  [(System/identityHashCode x)
   (when (or (map? x) (record? x)) (:max-tx x))
   (when (or (map? x) (record? x)) (:max-eid x))])

;; ------------------------------------------------------------------------ digests

(defn sha256-hex
  "SHA-256 of a text's UTF-8 bytes, as 64 lower-case hex digits. (A text with a surrogate
  that has no partner is not given: what is hashed is canonical JSON, which escapes one.)"
  [s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes (str s) StandardCharsets/UTF_8))
        out (StringBuilder. 64)]
    (doseq [b d]
      (let [x (bit-and (int b) 0xff)]
        (.append out (.charAt "0123456789abcdef" (bit-shift-right x 4)))
        (.append out (.charAt "0123456789abcdef" (bit-and x 15)))))
    (str out)))
