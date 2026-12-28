(ns co.fwoar.moldable.cap
  "Capabilities, as macaroons: bearer tokens that say what
  their holder may do, and that the holder can narrow without asking anyone.

  A token is an identifier, a list of caveats, and a signature. The signature is
  an HMAC chain: sig0 = HMAC(root-secret, id); sig(n) = HMAC(sig(n-1), caveat n).
  So only the holder of the root secret can mint a token, anyone holding a token
  can append a caveat (and recompute the signature from the one it carries), and
  nobody can remove one. Every caveat must hold for a request to be allowed, so
  caveats only ever restrict.

  Caveats (first-party; an unknown caveat fails closed):

    allow <op>[,<op>...]    the operation is one of these
    ns <name>[,<name>...]   the namespace of the object acted on is one of these
                            (`*` stands for all of them: what reads the whole
                            graph needs it, or no ns caveat at all)
    model <id>[,<id>...]    where a model is asked, its id is one of these
    ref <ref>[,<ref>...]    the request is for one of these objects (a comma
                            inside a ref is written %2C): a token carrying it
                            opens those and nothing that serves everything
    confine <prefixes> <own>[,<own>...]
                            the request is for an object (as with `ref`, a token
                            carrying it opens nothing that serves everything), and
                            one whose ref begins with any of the prefixes (a list,
                            written as refs are, with no space in it) is one of the
                            owns or under one (own/…): what is kept apart from its
                            holder — others' work of a kind — and the part of it
                            that is its own. A request that reads nothing (its
                            context says :reads-nothing: it serves nothing of what
                            the caveat keeps apart, as the embedding of a query's
                            text serves nothing) is not what it is about, and it
                            holds there; the application says so of a request it
                            knows to read nothing, never from what a client sent,
                            and what such a request leads to reading (the hits of
                            a search it ranks) is asked of the token page by page
    act <act>=<ref>[,<act>=<ref>...]
                            the request is to do one of these things to one of
                            these objects: its context names what it does (:act, a
                            word of the application's: write, edit, stage …) and
                            to what (:ref), and the pair is listed (the ref written
                            as a `ref` caveat writes it). A request that names no
                            act is refused, as one that names no object is by `ref`:
                            a token carrying it does exactly what it lists — a plan
                            made a capability (a world's, wiki.frame-write)
    mode <word>             always holds; for the application to read
    before <instant>        the time is before this (ISO-8601, e.g. 2026-12-31T00:00:00Z)
    endpoint <id>           the request came over Iroh from this endpoint (the id
                            the connection proved, given in the context as :endpoint
                            by the transport — never by anything the client sent):
                            a device's token, useless anywhere else
    once                    the token is being spent: holds only where the context
                            says :spend, which a route that revokes the token as it
                            uses it sets (a pairing token: used once)
    note <text>             always holds; a label for humans

  What the operations are is the application's (a *keeper*'s :ops): the
  framework's own application has read, ask, edit and design
  (co.fwoar.moldable.app).

  A **keeper** says whose tokens these are — a map:

    {:prefix  \"mc1_\"        what a token's text begins with
     :ops     [\"read\" …]     the operations there are
     :secret  (fn []) -> the root secret's bytes
     :revoked (fn []) -> the set of revoked token identifiers}

  `file-keeper` keeps both in a directory: the secret in a hidden file made on
  first use (or given, from the environment an entry point read), revocations in
  another. A token is revoked by listing its identifier there; replacing the
  secret revokes them all.

  Tokens are bearer secrets: send them in an Authorization header or the session
  cookie, never in a URL (URLs end up in logs and histories). The one exception is
  a sign-in link's fragment (/#cap=<token>), which a browser sends to no server:
  the page trades it for a session cookie and removes it from the address."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File PushbackReader StringReader)
           (java.nio ByteBuffer)
           (java.nio.charset CodingErrorAction StandardCharsets)
           (java.nio.file Files)
           (java.nio.file.attribute PosixFilePermissions)
           (java.security MessageDigest SecureRandom)
           (java.time Duration Instant)
           (java.util Base64)
           (javax.crypto Mac)
           (javax.crypto.spec SecretKeySpec)))

(defn- fail [& msg] (throw (ex-info (apply str msg) {:moldable/error true :wiki/error true})))

(defn hex [^bytes bs] (apply str (map #(format "%02x" %) bs)))

(defn unhex ^bytes [^String s]
  (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16)) (partition 2 s))))

(defn- hmac ^bytes [^bytes k ^String message]
  (let [mac (Mac/getInstance "HmacSHA256")]
    (.init mac (SecretKeySpec. k "HmacSHA256"))
    (.doFinal mac (.getBytes message StandardCharsets/UTF_8))))

(defn- random-hex [n]
  (let [bs (byte-array n)]
    (.nextBytes (SecureRandom.) bs)
    (hex bs)))

;; --------------------------------------------------------------------- keepers

(defn file-secret
  "The root secret's bytes: `given` (hex — an entry point's, from the
  environment) when there is one, else what the file holds, the file made
  (readable by its owner only) if it does not exist."
  ^bytes [^File f given]
  (if (seq (str given))
    (unhex (str/trim (str given)))
    (do (when-not (.exists f)
          (spit f (str (random-hex 32) "\n"))
          (try (Files/setPosixFilePermissions (.toPath f) (PosixFilePermissions/fromString "rw-------"))
               (catch UnsupportedOperationException _ nil)))
        (unhex (str/trim (slurp f))))))

(defn file-revoked
  "The set of revoked token identifiers a file lists, one a line (# begins a comment)."
  [^File f]
  (if (.exists f)
    (set (remove #(or (= "" %) (str/starts-with? % "#")) (map str/trim (str/split-lines (slurp f)))))
    #{}))

(defn file-keeper
  "A keeper whose secret and revocations are files in `dir`: {:prefix :ops
  :secret-file (default .moldable-secret) :revoked-file (default
  .moldable-revoked) :given (the secret, hex, in their place)}."
  [dir {:keys [prefix ops secret-file revoked-file given]}]
  (let [sf (io/file dir (or secret-file ".moldable-secret"))
        rf (io/file dir (or revoked-file ".moldable-revoked"))]
    {:prefix  (or prefix "mc1_")
     :ops     (vec ops)
     :secret  (fn [] (file-secret sf given))
     :revoked (fn [] (file-revoked rf))
     :revoke! (fn [id] (spit rf (str id "\n") :append true))}))

;; --------------------------------------------------------------------- tokens

(defn encode
  "A token's text, from its parts."
  [{:keys [prefix]} {:keys [id caveats sig]}]
  (str prefix (.encodeToString (.withoutPadding (Base64/getUrlEncoder))
                               (.getBytes (json/write-str {"i" id "c" caveats "s" sig}) StandardCharsets/UTF_8))))

(defn- utf8-text
  "Bytes as text, where they are UTF-8; throws where they are not (nothing is put in
  the place of a malformed sequence: two readers put different things there)."
  ^String [^bytes bs]
  (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                  (.onMalformedInput CodingErrorAction/REPORT)
                  (.onUnmappableCharacter CodingErrorAction/REPORT))
                (ByteBuffer/wrap bs))))

(defn- whole-text?
  "Has a string no half of a surrogate pair? (One is signed as whatever the signer's
  UTF-8 makes of it, and that differs between platforms.)"
  [^String s]
  (let [n (.length s)]
    (loop [i 0]
      (cond
        (>= i n) true
        (Character/isHighSurrogate (.charAt s i))
        (if (and (< (inc i) n) (Character/isLowSurrogate (.charAt s (inc i)))) (recur (+ i 2)) false)
        (Character/isLowSurrogate (.charAt s i)) false
        :else (recur (inc i))))))

(defn decode
  "Token text -> {:id :caveats :sig}, or nil if it is not one of this keeper's tokens.

  One text names one token, and every checker of these tokens reads a text alike (the
  edge Worker's, wiki.edge.macaroon, is held to this one by a fuzzer): after the prefix,
  base64url only (padded, if at all, as its length asks); UTF-8, and nothing malformed;
  one JSON object and nothing before or after it, no control character in it; `i` and
  `s` strings and `c` an array of strings, none with half a surrogate pair. Anything
  else is no token — and nothing here throws, however deep the JSON."
  [{:keys [prefix]} token]
  (try
    (when (and (string? token) (str/starts-with? token prefix))
      (let [body (subs token (count prefix))]
        (when (re-matches #"[A-Za-z0-9_-]*=*" body)
          (let [text (utf8-text (.decode (Base64/getUrlDecoder) body))]
            (when (and (str/starts-with? text "{") (str/ends-with? text "}")
                       (not (re-find #"[\u0000-\u001f]" text)))
              (let [rdr (PushbackReader. (StringReader. text) 64)
                    m   (json/read rdr)
                    {id "i" cs "c" sig "s"} (when (map? m) m)]
                (when (and (= -1 (.read rdr))
                           (string? id) (string? sig) (vector? cs) (every? string? cs)
                           (every? whole-text? (list* id sig cs)))
                  {:id id :caveats cs :sig sig})))))))
    (catch Exception _ nil)
    (catch StackOverflowError _ nil)))

(defn- check-caveat-text [c]
  (when (or (str/blank? c) (re-find #"[\r\n]" c))
    (fail "a caveat is one non-empty line")))

(defn mint
  "A new token carrying `caveats`, signed with the keeper's root secret."
  [{:keys [secret] :as keeper} caveats]
  (run! check-caveat-text caveats)
  (let [id (random-hex 12)
        ^bytes root (secret)]
    (encode keeper {:id id :caveats (vec caveats)
                    :sig (hex (reduce hmac (hmac root id) caveats))})))

(defn- written-signature?
  "Is `sig` text as a signature is written (`hex`): pairs of lower-case hexadecimal
  digits? `unhex` would read more — a sign, another script's digits, an upper-case
  digit — and drop an odd character, so one signature would have many texts."
  [sig]
  (and (string? sig) (some? (re-matches #"(?:[0-9a-f]{2})*" sig))))

(defn attenuate
  "The token narrowed by further caveats. Needs no secret: the new signature is
  derived from the one the token carries — which must be written as a signature is
  (a token narrowed from one whose signature is some other text of the same bytes would
  be a sound token made of one that is refused)."
  [keeper token caveats]
  (let [t (or (decode keeper token) (fail "not a capability token"))]
    (when-not (written-signature? (:sig t)) (fail "not a capability token"))
    (run! check-caveat-text caveats)
    (encode keeper (-> t
                (update :caveats into caveats)
                (assoc :sig (hex (reduce hmac (unhex (:sig t)) caveats)))))))

(defn ref-item
  "A ref as it is written in a `ref` caveat: its commas (the list separator) and
  percent signs escaped."
  [r]
  (-> (str r) (str/replace "%" "%25") (str/replace "," "%2C")))

(defn act-item
  "What an `act` caveat lists for doing `act` to `ref`: act=ref, the ref written as a
  `ref` caveat writes it."
  [act ref]
  (str act "=" (ref-item ref)))

(defn- list-of [s] (set (remove #(= "" %) (map str/trim (str/split s #",")))))

(defn- confined?
  "Does a `confine` caveat's argument — prefixes, then owns — let the request have
  `item` (a ref as a caveat writes it)? One under none of the prefixes, yes; one
  under a prefix only if it is an own or under one."
  [arg ^String item]
  (let [[prefixes owns] (str/split (str/trim arg) #"\s+" 2)]
    (or (not-any? #(str/starts-with? item %) (list-of (or prefixes "")))
        (boolean (some #(or (= item %) (str/starts-with? item (str % "/"))) (list-of (or owns "")))))))

(defn- holds?
  "Does one caveat hold for a request context {:op :ns :model :ref :now :endpoint
  :spend :reads-nothing}? A
  caveat about something the request does not involve (an ns caveat on a read)
  holds — except `ref`, which holds only for a request that names a page it
  lists, `confine`, only for one that names an object, and `act`, only for one
  that names what it does and to what: a page-limited token, one kept from part of
  the graph, or one made of a plan, must not open the routes that serve
  everything. A request that reads nothing (:reads-nothing, which names no object)
  serves nothing `confine` keeps apart, so `confine` holds for it; `ref` and `act`
  still do not, since a token carrying them does exactly what they list."
  [caveat {:keys [op ns model ref act now endpoint spend reads-nothing]}]
  (let [[kind arg] (str/split caveat #"\s+" 2)
        arg (or arg "")]
    ;; a caveat is one line (mint and attenuate make no other): one of two never holds
    (case (if (re-find #"[\r\n]" caveat) nil kind)
      "allow"  (contains? (list-of arg) op)
      "ns"     (or (nil? ns) (contains? (list-of arg) ns))
      "model"  (or (nil? model) (contains? (list-of arg) model))
      "ref"    (boolean (and ref (contains? (list-of arg) (ref-item ref))))
      "confine" (if ref (confined? arg (ref-item ref)) (boolean reads-nothing))
      "act"    (boolean (and act ref (contains? (list-of arg) (act-item act ref))))
      "before" (try (.isBefore ^Instant (or now (Instant/now)) (Instant/parse (str/trim arg)))
                    (catch Exception _ false))
      "endpoint" (boolean (and endpoint (= (str/trim arg) endpoint)))
      "once"   (boolean spend)
      ("note" "mode") true
      false)))

(defn authentic?
  "Was this token minted with the keeper's root secret, with nothing altered or
  removed, and not revoked?"
  [{:keys [secret revoked]} {:keys [id caveats sig]}]
  (let [^bytes root (secret)]
    (and (not (contains? (revoked) id))
         ;; a signature is written one way, as the keeper writes it (`hex`): pairs of
         ;; lower-case hexadecimal digits (unhex would read a sign, another script's
         ;; digits, an upper-case digit, and drop an odd character) — so a token has
         ;; one text, and what names a token by its text (a revocation, a log, a
         ;; cache's key) names every text that would be let in
         (written-signature? sig)
         (MessageDigest/isEqual (reduce hmac (hmac root id) caveats)
                                (try (unhex sig) (catch Exception _ (byte-array 0)))))))

(defn permits?
  "Do a decoded token's caveats all hold for this request context?"
  [t ctx]
  (every? #(holds? % ctx) (:caveats t)))

(defn allowed-ops
  "The keeper's operations that a list of caveats leaves open (ignoring ns, model and time)."
  ([keeper caveats] (allowed-ops keeper caveats nil))
  ([{:keys [ops]} caveats ctx]
   (let [general (remove #(or (str/starts-with? % "before ") (str/starts-with? % "ref ")
                              (str/starts-with? % "confine ") (str/starts-with? % "act ")) caveats)]
     (filterv (fn [op] (every? #(holds? % (assoc ctx :op op)) general)) ops))))

;; ------------------------------------------------------------------------ CLI

(defn expiry
  "\"30d\", \"12h\", \"45m\" -> an Instant that far from now; else an ISO instant."
  [s]
  (if-let [[_ n unit] (re-matches #"(\d+)([dhm])" s)]
    (.plus (Instant/now) (case unit
                           "d" (Duration/ofDays (parse-long n))
                           "h" (Duration/ofHours (parse-long n))
                           "m" (Duration/ofMinutes (parse-long n))))
    (try (Instant/parse s) (catch Exception _ (fail "bad time '" s "' (use 30d, 12h, 45m, or an ISO instant)")))))

(defn- caveats-from-args
  "[--allow OPS] [--ns NAMES] [--model IDS] [--ref REFS] [--expires WHEN] [--note TEXT] -> caveats."
  [ops args]
  (loop [xs args, out []]
    (if-let [a (first xs)]
      (let [v (second xs)]
        (when (nil? v) (fail a " needs a value"))
        (recur (drop 2 xs)
               (conj out (case a
                           "--allow" (do (when-let [bad (seq (remove (set ops) (list-of v)))]
                                           (fail "unknown operation(s): " (str/join ", " bad)
                                                 " (operations: " (str/join ", " ops) ")"))
                                         (str "allow " v))
                           "--ns" (str "ns " v)
                           "--model" (str "model " v)
                           "--ref" (str "ref " v)
                           "--expires" (str "before " (expiry v))
                           "--note" (str "note " v)
                           (fail "unknown option " a)))))
      out)))

(defn command
  "The cap command, for a keeper (`program` is how it is called, in the usage line;
  `place` is whose secret it is, in a message):
    mint      [--allow OPS] [--ns NAMES] [--model IDS] [--ref REFS] [--expires WHEN] [--note TEXT]
    attenuate TOKEN [the same options]     narrow a token (needs no secret)
    inspect   TOKEN                        show what a token allows
    revoke    TOKEN                        list its identifier as revoked
  A token with no `allow` caveat allows every operation. -> exit code."
  [{:keys [ops revoked revoke!] :as keeper} {:keys [program place]} [sub & args]]
  (case sub
    "mint" (do (println (mint keeper (caveats-from-args ops args))) 0)
    "attenuate" (do (println (attenuate keeper (first args) (caveats-from-args ops (rest args)))) 0)
    "inspect" (let [t (or (decode keeper (first args)) (fail "not a capability token"))]
                (println (str "id:       " (:id t)))
                (println (str "valid:    " (cond (contains? (revoked) (:id t)) "no — revoked"
                                                 (authentic? keeper t) "yes"
                                                 :else (str "no — the signature does not match " (or place "this project") "'s secret"))))
                (println (str "allows:   " (str/join ", " (allowed-ops keeper (:caveats t)))))
                (doseq [c (:caveats t)] (println (str "caveat:   " c)))
                0)
    "revoke" (let [t (or (decode keeper (first args)) (fail "not a capability token"))]
               (revoke! (:id t))
               (println (str "revoked " (:id t)))
               0)
    (do (binding [*out* *err*]
          (println "usage:" (or program "cap") "mint|attenuate|inspect|revoke ...  (operations: " (str/join ", " ops) ")"))
        2)))
