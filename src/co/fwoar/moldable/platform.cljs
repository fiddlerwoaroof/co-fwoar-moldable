(ns co.fwoar.moldable.platform
  "What the JVM and JavaScript do each in its own way, in one place: JavaScript's side.
  The same names as platform.clj, beside this, which says what each is, and the same
  answers.")

;; ------------------------------------------------------------------------- text

(defn code-at [s i] (.charCodeAt s i))

(defn decomposed [s] (.normalize (str s) "NFD"))

(defn spans [pattern s]
  (let [re (js/RegExp. pattern "g")]
    (loop [found []]
      (if-let [m (.exec re s)]
        (recur (conj found [(.-index m) (+ (.-index m) (count (aget m 0)))]))
        found))))

;; ------------------------------------------------------------- a URL's component

(defn encode-component [s] (js/encodeURIComponent (str s)))

(defn decode-component [s] (js/decodeURIComponent (str s)))

;; ---------------------------------------------------------- values as text, and back

(defn read-json [text] (js->clj (js/JSON.parse text)))

(defn number-json [x] (if (js/isFinite x) (str x) "null"))

(defn instant-text [x] (.toISOString x))

(defn fixed [x n] (.toFixed x n))

;; ------------------------------------------------------------------------ values

(defn type-name [x] (str (type x)))

(defonce ^:private tokens (js/WeakMap.))
(defonce ^:private made (atom 0))

(defn identity-token [x]
  (try
    (or (.get tokens x)
        (let [n (swap! made inc)]
          (.set tokens x n)
          n))
    (catch :default _ (str x))))
