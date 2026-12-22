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

;; ------------------------------------------------------------------------ digests
;;
;; (A JavaScript engine with no page — the native core's JavaScriptCore — has no
;; crypto.subtle and no TextEncoder: the digest is written out, FIPS 180-4.)

(def ^:private sha-k
  (js/Int32Array.
   #js [0x428a2f98 0x71374491 0xb5c0fbcf 0xe9b5dba5 0x3956c25b 0x59f111f1 0x923f82a4 0xab1c5ed5
        0xd807aa98 0x12835b01 0x243185be 0x550c7dc3 0x72be5d74 0x80deb1fe 0x9bdc06a7 0xc19bf174
        0xe49b69c1 0xefbe4786 0x0fc19dc6 0x240ca1cc 0x2de92c6f 0x4a7484aa 0x5cb0a9dc 0x76f988da
        0x983e5152 0xa831c66d 0xb00327c8 0xbf597fc7 0xc6e00bf3 0xd5a79147 0x06ca6351 0x14292967
        0x27b70a85 0x2e1b2138 0x4d2c6dfc 0x53380d13 0x650a7354 0x766a0abb 0x81c2c92e 0x92722c85
        0xa2bfe8a1 0xa81a664b 0xc24b8b70 0xc76c51a3 0xd192e819 0xd6990624 0xf40e3585 0x106aa070
        0x19a4c116 0x1e376c08 0x2748774c 0x34b0bcb5 0x391c0cb3 0x4ed8aa4a 0x5b9cca4f 0x682e6ff3
        0x748f82ee 0x78a5636f 0x84c87814 0x8cc70208 0x90befffa 0xa4506ceb 0xbef9a3f7 0xc67178f2]))

(defn- utf8
  "A text's UTF-8 bytes, padded as SHA-256 pads a message -> a Uint8Array."
  [s]
  (let [n (.-length s)
        ;; at most three bytes a UTF-16 unit
        buf (js/Uint8Array. (+ (* 3 n) 72))
        len (loop [i 0 j 0]
              (if (>= i n)
                j
                (let [c (.charCodeAt s i)]
                  (cond
                    (< c 0x80) (do (aset buf j c) (recur (inc i) (inc j)))
                    (< c 0x800) (do (aset buf j (bit-or 0xc0 (unsigned-bit-shift-right c 6)))
                                    (aset buf (+ j 1) (bit-or 0x80 (bit-and c 0x3f)))
                                    (recur (inc i) (+ j 2)))
                    (and (>= c 0xd800) (<= c 0xdbff) (< (inc i) n)
                         (let [d (.charCodeAt s (inc i))] (and (>= d 0xdc00) (<= d 0xdfff))))
                    (let [d (.charCodeAt s (inc i))
                          p (+ 0x10000 (bit-shift-left (- c 0xd800) 10) (- d 0xdc00))]
                      (aset buf j (bit-or 0xf0 (unsigned-bit-shift-right p 18)))
                      (aset buf (+ j 1) (bit-or 0x80 (bit-and (unsigned-bit-shift-right p 12) 0x3f)))
                      (aset buf (+ j 2) (bit-or 0x80 (bit-and (unsigned-bit-shift-right p 6) 0x3f)))
                      (aset buf (+ j 3) (bit-or 0x80 (bit-and p 0x3f)))
                      (recur (+ i 2) (+ j 4)))
                    ;; (a surrogate with no partner: '?', as the JVM's encoder writes it)
                    (and (>= c 0xd800) (<= c 0xdfff)) (do (aset buf j 63) (recur (inc i) (inc j)))
                    :else (do (aset buf j (bit-or 0xe0 (unsigned-bit-shift-right c 12)))
                              (aset buf (+ j 1) (bit-or 0x80 (bit-and (unsigned-bit-shift-right c 6) 0x3f)))
                              (aset buf (+ j 2) (bit-or 0x80 (bit-and c 0x3f)))
                              (recur (inc i) (+ j 3)))))))
        total (* 64 (js/Math.ceil (/ (+ len 9) 64)))
        bits  (* 8 len)]
    (aset buf len 0x80)
    (loop [i (inc len)] (when (< i total) (aset buf i 0) (recur (inc i))))
    ;; the length in bits, big-endian, in the last eight bytes (a text under 512 MB)
    (aset buf (- total 4) (bit-and (unsigned-bit-shift-right bits 24) 0xff))
    (aset buf (- total 3) (bit-and (unsigned-bit-shift-right bits 16) 0xff))
    (aset buf (- total 2) (bit-and (unsigned-bit-shift-right bits 8) 0xff))
    (aset buf (- total 1) (bit-and bits 0xff))
    (aset buf (- total 5) (bit-and (js/Math.floor (/ bits 4294967296)) 0xff))
    (.subarray buf 0 total)))

(defn sha256-hex [s]
  (let [m (utf8 (str s))
        h (js/Int32Array. #js [0x6a09e667 0xbb67ae85 0x3c6ef372 0xa54ff53a 0x510e527f 0x9b05688c 0x1f83d9ab 0x5be0cd19])
        w (js/Int32Array. 64)
        rotr (fn [x n] (bit-or (unsigned-bit-shift-right x n) (bit-shift-left x (- 32 n))))]
    (loop [off 0]
      (when (< off (.-length m))
        (dotimes [t 16]
          (let [o (+ off (* 4 t))]
            (aset w t (bit-or (bit-shift-left (aget m o) 24) (bit-shift-left (aget m (+ o 1)) 16)
                              (bit-shift-left (aget m (+ o 2)) 8) (aget m (+ o 3))))))
        (loop [t 16]
          (when (< t 64)
            (let [x (aget w (- t 15)) y (aget w (- t 2))
                  s0 (bit-xor (rotr x 7) (rotr x 18) (unsigned-bit-shift-right x 3))
                  s1 (bit-xor (rotr y 17) (rotr y 19) (unsigned-bit-shift-right y 10))]
              (aset w t (bit-or 0 (+ (aget w (- t 16)) s0 (aget w (- t 7)) s1)))
              (recur (inc t)))))
        (loop [t 0 a (aget h 0) b (aget h 1) c (aget h 2) d (aget h 3)
               e (aget h 4) f (aget h 5) g (aget h 6) hh (aget h 7)]
          (if (< t 64)
            (let [s1 (bit-xor (rotr e 6) (rotr e 11) (rotr e 25))
                  ch (bit-xor (bit-and e f) (bit-and (bit-not e) g))
                  t1 (bit-or 0 (+ hh s1 ch (aget sha-k t) (aget w t)))
                  s0 (bit-xor (rotr a 2) (rotr a 13) (rotr a 22))
                  mj (bit-xor (bit-and a b) (bit-and a c) (bit-and b c))
                  t2 (bit-or 0 (+ s0 mj))]
              (recur (inc t) (bit-or 0 (+ t1 t2)) a b c (bit-or 0 (+ d t1)) e f g))
            (do (aset h 0 (+ (aget h 0) a)) (aset h 1 (+ (aget h 1) b))
                (aset h 2 (+ (aget h 2) c)) (aset h 3 (+ (aget h 3) d))
                (aset h 4 (+ (aget h 4) e)) (aset h 5 (+ (aget h 5) f))
                (aset h 6 (+ (aget h 6) g)) (aset h 7 (+ (aget h 7) hh)))))
        (recur (+ off 64))))
    (apply str (map (fn [i] (.padStart (.toString (unsigned-bit-shift-right (aget h i) 0) 16) 8 "0")) (range 8)))))
