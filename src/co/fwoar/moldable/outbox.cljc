(ns co.fwoar.moldable.outbox
  "Writes made on a device while the server is away: kept, shown as pending, sent when it
  is back, and never lost without the device being told (spec/sync/SyncWrites.tla; wiki
  page sync-spec). This is the device's half, as pure functions of data: a port holds the
  outbox — one for each server it writes to — keeps it (JSON), carries the requests, and
  asks here what each step comes to. Nothing here has a clock, a random number or a
  request of its own: a write's id is the port's to make (a UUID), and an answer is what
  the port hands back.

  A write is what one of the server's writing routes is asked (`request`: a command's
  effect as a route and a body, said once for every side — the browser sends it at once,
  a native port through here):

    {\"id\"      made on the device, sent as the request's Write-Id
     \"route\"   the route's name (\"change\": POST <api>/change)
     \"body\"    what it is posted
     \"headers\" the request's own ({\"Moldable-Scope\" object}), if any
     \"kind\"    \"set\" — the server compares before it writes (a change from the value
               the device saw) — or \"add\" (it only adds: a note, a reply)
     \"expect\"  what a \"set\" expected the server to hold; \"expects\", the key of the
               body that says so
     \"sets\"    the key of the body that holds the whole of what it writes, where that is
               one text (a value changed, a page saved); \"was\", that text as the
               device read it, where \"expect\" is not it: what a person is shown, and
               starts from, to settle it with what the server holds (`reconciling`)
     \"about\"   the object it is about
     \"doc\"     what it does, in a few words
     \"lays\"    what it changes of the device's copy, shown at once (`lay`):
               [{\"object\" \"attr\" [\"old\"] [\"from\"] \"new\"} …], the first saying
               when: over the value the write saw (\"old\"), or over one of those the
               server makes it from (\"from\": a move, which compares where its object
               stands and not what the device saw)
     \"replaces\" the thing it writes the whole of, from the version of it the device
               read (a page saved); \"alters\", the thing it changes a part of (a
               passage of a page marked). The server gives the thing another version
               with each write to it, which the device cannot know before the answer:
               a write that replaces a thing is not queued while another to that thing
               waits, nor any to it while one that replaces it does (`step` declines
               it, and says why)}

  The outbox ({\"queue\" \"drafts\" \"settled\" \"pairing\" [\"named\" \"pairings\"]
  [\"flying\" \"flew\" \"waits\" \"asking\" \"unnamed\"] [\"c\"]}) changes only by
  `step`, whose steps are the specification's:

    Write    a write is handed in: queued, the oldest first, shown as pending
    Send     the oldest is sent — one at a time, and again for as long as it is not
             answered (no answer, an error on the way, a 5xx: the server did not say);
             and only under a pairing the device can name (below)
    RecvAck  the answer takes it out and says what became of it: applied; or conflict
             (the server holds something else) or refused (the device may not, or the
             request is not one) — and then it is kept as a draft, with what the server
             said it holds, until the person makes it again or lets it go (`discard`).
             A refusal is taken only of a sending made under the pairing the device has
             now: one from a pairing since ended says nothing of this one, and the
             write is sent again under the present one
    Redo     a refused draft goes back in the queue under the id it has: the server may
             hold an earlier sending of it, and under its id says so. (One that
             conflicted is made again as a new write, a new id, over what the server
             said it holds: its own id is answered \"conflict\" for good. It may be
             made again with another text, one the person made of theirs and the
             server's: a new write, as any.)
    Refresh  the device's copy was brought to the server's, which is done only while
             nothing is queued: what was shown of the device's own writes is the copy's now
             — of those the server's graph has: it is built some time after a write, and
             one applied since stays laid over the copy

  and each says so to co.fwoar.moldable.trace. Pending writes are not merged into one
  another, and one may build on another not yet answered. Where that one is not taken,
  what follows it is still sent and compared for itself: it conflicts, and is a draft
  too, unless the server holds just what it expected — someone else made the same
  change — and then it is applied.

  **The pairing a write is sent under.** The server names the pairing in force on every
  answer to a paired device (the header Write-Pairing: an opaque name, never a token or
  its id), and the device says it back on each write it sends (the same header), so that
  the server judges a write by the pairing it was *sent* under and refuses one sent under
  a pairing since ended — however late it arrives. The outbox keeps the last name it
  heard (\"named\") and counts the pairings it has known (\"pairing\", from 0, with
  the number of each name heard: \"pairings\"); the trace says the number, never the
  name. The first name heard names the pairing the device is on, and from then no other
  answer's changes it: answers come late, and one may name a pairing since ended. The
  server is the authority: where it refuses a sending that named the present pairing and
  names another — the device was paired again, or its operations were changed, another
  token — the device is on that one from then, and the write goes again under its own id
  naming it. Every answer is handed in with the pairing its request was made under, and
  a name on one made under a pairing the device has since left is not heard.

  **No write is sent under a pairing the device cannot name**: one that named none would
  be judged by whatever pairing is in force when it arrives. While it knows no name —
  none heard yet, or paired again and not told — a step that would send says instead
  what to ask first (\"ask\": a read made only for what its answer says of the
  pairing, GET <api>/session; the copy's catching up stays held), and the answer is
  handed back as the step \"asked\": the name it gives is the present pairing's, and
  the oldest write goes under it. A server that answers and names none has no pairings
  to name (\"unnamed\": not kept, asked again after a start), and writes go to it
  naming none, as they always did; one that does not answer is asked again when the
  port next asks to send. One that refuses the ask (401, 403) refuses the device: the
  oldest write is refused as its sending would have been — a draft, under its id, with
  the reason, to be sent again once the device is paired — and the next is asked for
  in its turn, so that nothing waits for good on a device that may not write."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.differing :as differing]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.trace :as trace]))

;; ------------------------------------------------------- an effect as a request

(defmulti request
  "A command's effect that writes, its arguments plain (a value's text, an object's ref)
  -> the write it asks of the server ({\"route\" \"body\" [\"headers\"] \"kind\"
  \"expect\" \"about\" \"doc\" …}: the namespace's doc), or nil for an effect that writes
  nothing this way. \"lacks\" says what it cannot be made without (a reply with no text):
  whoever would send it says that and sends nothing. An application adds its own
  effects as methods."
  (fn [effect] (first effect)))

(defmethod request :default [_] nil)

(defn- text [x] (if (nil? x) "" (str x)))

(defn- form
  "A form's fields as its button gives them (JSON text: {field value}) -> the map; {}
  where it holds nothing or does not read."
  [x]
  (let [t (text x)]
    (or (when (seq t)
          (let [read (try (platform/read-json t) (catch #?(:clj Exception :cljs :default) _ nil))]
            (when (map? read) read)))
        {})))

;; one attribute of an object changed from the value it holds to another: the request
;; names no entity — the object is its scope (a header), to which the store narrows the
;; request's token (co.fwoar.moldable.change)
(defmethod request "change" [[_ object attr old new asks given]]
  (let [scope (text object)
        attr  (text attr)
        asks  (text asks)
        with  (when (seq asks) {asks given})]
    (cond-> {"route"   "change"
             "headers" {"Moldable-Scope" scope}
             ;; (a move that asks for a value: the attribute it asks for, and the value,
             ;; set with it)
             "body"    (cond-> {"attr" attr "old" old "new" new} with (assoc "with" with))
             "kind"    "set"
             "expect"  old
             "expects" "old"
             "sets"    "new"
             "about"   scope
             "doc"     (str "change " attr " of " scope)
             "lays"    (cond-> [{"object" scope "attr" attr "old" old "new" new}]
                         with (conj {"object" scope "attr" asks "new" given}))}
      (or (str/blank? scope) (str/blank? attr))
      (assoc "lacks" "a change names its object, attribute, old and new values"))))

;; the graph edited (the :schema and :facts components)
(defmethod request "schema-set" [[_ fields]]
  {"route" "schema" "body" {"set" (form fields)} "kind" "add" "doc" "add or change an attribute of the graph"})
(defmethod request "schema-remove" [[_ attr]]
  {"route" "schema" "body" {"remove" (text attr)} "kind" "add" "doc" (str "take the attribute " (text attr) " away")})
(defmethod request "schema-declare" [[_ fields]]
  {"route" "schema" "body" {"declare" (form fields)} "kind" "add" "doc" "declare a kind of object"})
(defmethod request "fact-assert" [[_ ref fields]]
  {"route" "facts" "body" {"assert" (assoc (form fields) "ref" (text ref))} "kind" "add" "about" (text ref)
   "doc" (str "assert a fact of " (text ref))})
(defmethod request "fact-retract" [[_ ref attr json]]
  {"route" "facts" "body" {"retract" {"ref" (text ref) "attr" (text attr) "json" (text json)}} "kind" "add"
   "about" (text ref) "doc" (str "retract " (text attr) " of " (text ref))})

;; ------------------------------------------------------------------ the outbox

(def none
  "An outbox that holds nothing."
  {"queue" [] "drafts" [] "settled" [] "pairing" 0})

(def ^:private label "The device's name in a trace, where the port gives none." "c1")

(defn loaded
  "What a port kept of an outbox (its JSON, read; nil where it kept none), as it is held:
  nothing is flying after a start, whatever was when it was kept."
  ([kept] (loaded kept nil))
  ([kept c]
   (let [rows  (fn [k] (vec (filter map? (get kept k))))
         named (when (map? kept) (get kept "named"))
         names (when (map? kept) (get kept "pairings"))]
     (cond-> (if (map? kept)
               (cond-> {"queue" (rows "queue") "drafts" (rows "drafts") "settled" (rows "settled")
                        "pairing" (let [p (get kept "pairing")] (if (number? p) p 0))}
                 (and (string? named) (seq named)) (assoc "named" named)
                 (map? names) (assoc "pairings" (into {} (filter (fn [[k v]] (and (string? k) (number? v)))) names)))
               none)
       (or c (and (map? kept) (get kept "c"))) (assoc "c" (or c (get kept "c")))))))

(defn kept
  "What a port keeps of an outbox: all of it but what is on its way now."
  [outbox]
  (dissoc outbox "flying" "flew" "waits" "asking" "unnamed"))

(defn- c-of [outbox] (get outbox "c" label))

(defn- ids
  "Every id the outbox holds: a queued write's, a draft's, a settled write's."
  [outbox]
  (set (concat (map #(get % "id") (get outbox "queue"))
               (map #(get % "id") (get outbox "drafts"))
               (map #(get % "id") (get outbox "settled")))))

(defn holds?
  "Is the copy's catching up held back? While a write is queued: the copy is brought to
  the server's only when nothing waits (SyncWrites' Refresh)."
  [outbox]
  (boolean (seq (get outbox "queue"))))

(defn settled
  "The ids of the writes that were applied and are not known to be in the copy yet: they
  stay laid over it (`lay`)."
  [outbox]
  (mapv #(get % "id") (get outbox "settled")))

(defn- sending
  "The request a write is sent as: its route, its body, its own headers, its id, and the
  pairing it is sent under — to the server by the name the server gave it (`named`; none
  heard, none said), and to the port by its number here (\"under\": not sent, handed
  back with the answer, which is how an answer says which sending it answers)."
  [{:strs [id route body headers]} named under]
  {"id" id "method" "POST" "route" route "body" body "under" under
   "headers" (cond-> (assoc (or headers {}) "Write-Id" id) named (assoc "Write-Pairing" named))})

(defn- heard
  "The outbox after the server named the pairing in force (`name`: an answer's
  Write-Pairing header). The first name heard names the pairing the device is on. From
  then another changes nothing — an answer may have come late, and name a pairing since
  ended — unless the server `refused` a sending that named the present one: it says which
  pairing is in force, and the device is on that one from now (counted on)."
  [outbox name & [refused]]
  (cond
    (not (and (string? name) (seq name)))    outbox
    (= name (get outbox "named"))            outbox
    (and (not refused)
         (or (get outbox "named") (contains? (get outbox "pairings") name))) outbox
    :else (let [n (cond-> (get outbox "pairing" 0) (get outbox "named") inc)]
            (trace/emit! {:act "Hear" :c (c-of outbox) :p n})
            (-> outbox (dissoc "unnamed" "asking") (assoc "pairing" n "named" name) (assoc-in ["pairings" name] n)))))

(defn- send-oldest
  "Send: the oldest queued write, where there is one and nothing is on its way -> [outbox
  what to carry], that {\"send\" request}; or, where the device cannot name the pairing
  it is on, {\"ask\" request} — the read whose answer names it, asked once (\"under\"
  as a sending's: which pairing's ask an answer is of); or nil where nothing goes."
  [outbox]
  (let [oldest (first (get outbox "queue"))
        now    (get outbox "pairing" 0)]
    (cond
      (or (nil? oldest) (get outbox "flying")) [outbox nil]
      (not (or (get outbox "named") (get outbox "unnamed")))
      (if (get outbox "asking")
        [outbox nil]
        [(assoc outbox "asking" true) {"ask" {"method" "GET" "route" "session" "under" now}}])
      :else
      (do (trace/emit! {:act "Send" :c (c-of outbox) :id (get oldest "id") :p now})
          ;; (and under which pairing it went: a refusal is taken of the present one only)
          [(assoc outbox "flying" (get oldest "id") "flew" now) {"send" (sending oldest (get outbox "named") now)}]))))

(defn- queue
  "Write: `write` joins the queue under `id`."
  [outbox id write & [redo?]]
  (let [write (assoc write "id" id)
        laid  (first (get write "lays"))]
    (trace/emit! (cond-> {:act "Write" :c (c-of outbox) :id id :kind (if (get laid "from") "move" (get write "kind"))
                          :expect (get write "expect")}
                   (contains? laid "attr") (assoc :val (get laid "new"))
                   (get laid "from")       (assoc :from (get laid "from"))
                   redo?                   (assoc :redo true)))
    (update outbox "queue" (fnil conj []) write)))

(def ^:private outcomes #{"applied" "conflict" "refused"})

(defn outcome
  "What an answer says became of a write, or nil where it is no answer: the server's own
  word (its Write-Outcome header) where it gave one; else its status read as the route
  means it — done (2xx), a compare that failed (409), anything else of the device's
  asking (4xx). No status, or a 5xx: the server did not say, and the write is sent again."
  [{:strs [status outcome]}]
  (cond
    (not (number? status)) nil
    (outcomes outcome)     outcome
    (>= status 500)        nil
    (<= 200 status 299)    "applied"
    (= 409 status)         "conflict"
    (<= 400 status 499)    "refused"
    :else                  nil))

(defn- draft
  "A write the server did not take, kept: its content, what became of it, and what the
  server said — why, and what it holds now where it said (\"current\"; and, of a thing
  written whole, the text of it now: \"currently\")."
  [write did {:strs [status body]}]
  (cond-> {"id" (get write "id") "write" write "outcome" did}
    (number? status)                               (assoc "status" status)
    (and (map? body) (string? (get body "error"))) (assoc "said" (get body "error"))
    (and (map? body) (contains? body "current"))   (assoc "current" (get body "current") "holds" true)
    (and (map? body) (map? (get body "currently"))) (assoc "currently" (get body "currently"))))

(defn- asked
  "The outbox after the answer to its ask (`send-oldest`), and what it came to: the
  name it gives is the present pairing's — also, where the device holds none, one heard
  before (it was told it was paired again, and was not). An answer that names none says
  something only while the device still cannot send: a refusal of the device (401, 403)
  refuses the oldest write, as a sending of it would have been refused — a draft; a
  server that answered as itself (not a 304 made on the way, nor a fault) names no
  pairing; else it is asked again when the port next asks to send."
  [outbox {:strs [status pairing error] :as answered}]
  (let [left   (dissoc outbox "asking")
        oldest (first (get left "queue"))]
    (cond
      (and (string? pairing) (seq pairing))
      [(heard (cond-> left (nil? (get left "named")) (update "pairings" dissoc pairing)) pairing) {"did" "named"}]
      ;; an answer that names none, come late: the device has learnt how to send since
      ;; (and may have a write on its way, which this answer says nothing of)
      (or (get left "named") (get left "unnamed") (get left "flying"))
      [left {"did" "stale"}]
      (and (#{401 403} status) oldest)
      (let [kept (draft oldest "refused" answered)]
        ;; (RecvAck of a sending never made: what was refused is the ask in its place)
        (trace/emit! {:act "RecvAck" :c (c-of left) :id (get oldest "id") :outcome "refused" :p (get left "pairing" 0) :asked true})
        [(-> left (update "queue" (comp vec rest)) (update "drafts" (fnil conj []) kept))
         {"did" "refused" "id" (get oldest "id") "draft" kept}])
      (and (number? status) (< status 500) (not (#{304 401 403} status)))
      [(assoc left "unnamed" true) {"did" "unnamed"}]
      :else
      [(assoc left "waits" true) {"did" "again" "why" (or error (when (number? status) (str "the server answered " status)) "no answer")}])))

(defn- answer
  "RecvAck, or no answer: -> [outbox said]. An answer says which sending it answers by
  the pairing that one went under (\"under\": the request's, handed back with its
  answer); where it does not, it is taken for the one on its way."
  [outbox {:strs [id status] :as answered}]
  (let [flying?  (= id (get outbox "flying"))
        under    (get answered "under")
        flew     (cond (number? under) under
                       flying?         (get outbox "flew"))
        ;; the sending on its way, answered — or an earlier one of the same write, whose
        ;; answer came late while this one is out
        present? (and flying? (= flew (get outbox "flew")))
        earlier? (and flying? (not present?))
        outbox   (cond-> outbox present? (dissoc "flying" "flew"))
        named    (let [n (get answered "pairing")] (when (and (string? n) (seq n)) n))
        did      (outcome answered)
        ;; (what an answer to a sending under the present pairing says of the pairing in
        ;; force is heard first: a refusal that names another pairing than the sending
        ;; did answers a sending made under one that is not in force — the one before
        ;; it, or one the device took for its own from an answer that came late)
        outbox   (cond-> outbox (= flew (get outbox "pairing" 0)) (heard named (= "refused" did)))
        now      (get outbox "pairing" 0)
        ;; (the oldest, but for one made again behind others, of which an earlier sending's
        ;; answer comes late)
        write    (first (filter #(= id (get % "id")) (get outbox "queue")))
        ack      (fn [] (trace/emit! (cond-> {:act "RecvAck" :c (c-of outbox) :id id :outcome did}
                                       (some? flew) (assoc :p flew))))]
    (cond
      ;; of an earlier sending, and nothing to keep (none came, or a refusal — which the
      ;; sending on its way may yet be spared): what is on its way is waited for
      (and earlier? (not (#{"applied" "conflict"} did)))
      (do (when (and (= "refused" did) (not= flew now)) (ack))
          [outbox {"did" "stale" "id" id}])

      ;; the server did not say: it stays queued, and is sent again
      (nil? did)
      [outbox {"did" "again" "id" id "why" (or (get answered "error")
                                                (when (number? status) (str "the server answered " status))
                                                "no answer")}]

      ;; an answer to a write no longer queued (answered before: this one came twice)
      (nil? write)
      (do (ack) [outbox {"did" "stale" "id" id}])

      ;; a refusal of a sending under another pairing than the device has now (or of none
      ;; it knows of) says nothing of this one: it is sent again, and answered for itself
      (and (= "refused" did) (not= flew now))
      (do (ack) [outbox {"did" "again" "id" id "why" "refused under a pairing since ended"}])

      :else
      (let [left (cond-> (update outbox "queue" (fn [ws] (vec (remove #(= id (get % "id")) ws))))
                   flying? (dissoc "flying" "flew"))]
        (ack)
        (if (= "applied" did)
          ;; what it laid over the copy stays shown until the copy is the server's
          [(cond-> left (seq (get write "lays")) (update "settled" (fnil conj []) write))
           {"did" did "id" id}]
          (let [kept (draft write did answered)]
            [(update left "drafts" (fnil conj []) kept) {"did" did "id" id "draft" kept}]))))))

(defn- in-the-way
  "The queued write `write` cannot be queued behind, or nil: one to the thing it
  replaces, or one that replaces the thing it changes (the namespace's doc)."
  [outbox write]
  (let [thing #(or (get % "replaces") (get % "alters"))]
    (when-let [t (thing write)]
      (first (filter #(and (= t (thing %)) (or (get write "replaces") (get % "replaces"))) (get outbox "queue"))))))

(defn- declined
  "What is said of a write not queued because `other` waits."
  [write other]
  (str "Not made: " (get write "doc" "this change") " — an earlier change to "
       (or (get write "replaces") (get write "alters")) " (" (get other "doc" "a change")
       ") has not reached the server yet. Make it again once it has."))

(defn- over?
  "Is what a write lays (the first of its \"lays\") laid over an object that holds `held`?"
  [{:strs [old from] :as laid} held]
  (and (or (not (contains? laid "old")) (= held old) (and (nil? held) (= "" old)))
       (or (nil? from) (some? (some #{held} from)))))

(defn- will-hold
  "What a draft's write would be made over now: what the server said it holds, or what the
  writes still queued, which go before it, make of that."
  [outbox {:strs [write current]}]
  (let [lays (get write "lays")
        same #(= (select-keys (first lays) ["object" "attr"]) (select-keys % ["object" "attr"]))]
    (reduce (fn [held laid] (if (and laid (same laid) (over? laid held)) (get laid "new") held))
            current (map #(first (get % "lays")) (get outbox "queue")))))

(defn reconciling
  "What a person needs to settle a draft that conflicted with what the server holds, or nil
  where there is no one text on each side to settle (a refusal, a move, a number):

    {\"was\"     the text both began from (nil where the device does not know it)
     \"mine\"    what the write says
     \"theirs\"  what the server holds — or will, once the writes queued have gone
     \"text\"    the two changes put together (co.fwoar.moldable.differing/merged): where
               to start from; mine, where both changed the same words
     \"clashes\" those words: [[mine theirs] ...]}"
  [outbox {:strs [write outcome holds currently] :as draft}]
  (let [{:strs [sets expect]} write
        blank  #(if (nil? %) "" %)
        whole? (contains? write "was")
        mine   (blank (get-in write ["body" sets]))
        theirs (if whole? (get currently "text") (blank (will-hold outbox draft)))
        was    (if whole? (get write "was") (blank expect))]
    (when (and sets holds (= "conflict" outcome) (string? mine) (string? theirs) (or (nil? was) (string? was)))
      (merge {"was" was "mine" mine "theirs" theirs} (differing/merged was mine theirs)))))

(defn- redone
  "A draft's write as it is made again: over what the server said it holds, where it said
  (`will-hold`) — as it was, or setting `text`, which was made of it and of what the server
  holds."
  [outbox {:strs [write holds currently] :as draft} text]
  (let [{:strs [expects lays sets]} write
        will (when (and holds expects) (will-hold outbox draft))]
    (cond-> write
      (and holds expects)                    (assoc "expect" will)
      (and holds expects (map? (get write "body"))) (assoc-in ["body" expects] will)
      (and holds expects (seq lays))         (assoc-in ["lays" 0 "old"] will)
      ;; (what the next conflict, if there is one, is settled from)
      (contains? write "was")                (assoc "was" (get currently "text"))
      (some? text)                           (assoc-in ["body" sets] text)
      (and (some? text) (seq lays))          (assoc-in ["lays" 0 "new"] text)
      ;; (the marks in the text are the ones the server put there, of the notes it has now)
      (and (some? text) (contains? (get write "body") "materialized") (contains? currently "materialized"))
      (assoc-in ["body" "materialized"] (get currently "materialized")))))

(defn step
  "One step of an outbox -> {\"state\" (the outbox after) [\"keep\" (what to keep of it,
  where that changed: `kept`)] [\"send\" (a request to carry now: {\"id\" \"method\"
  \"route\" \"headers\" \"body\" \"under\"}, its answer handed back as an \"answer\" step)]
  [\"ask\" (in its place, where the device cannot name its pairing: a read to carry now,
  {\"method\" \"route\" \"under\"}, its answer handed back as an \"asked\" step)] [\"did\"
  …]}. `op` is one of

    {\"op\" \"load\" \"kept\" (what was kept, or nil) [\"c\" (its name in a trace)]}
    {\"op\" \"write\" \"id\" id \"write\" request}       Write, then Send where nothing flies
                                                    (declined, \"did\" \"refused\" with
                                                    \"why\", where it replaces a thing
                                                    another queued write changes, or
                                                    changes one another replaces)
    {\"op\" \"send\"}                                  Send: asked whenever the server may be
                                                    there again (a start, the network back,
                                                    any request answered)
    {\"op\" \"answer\" \"id\" id [\"under\" n (the request's own)] [\"status\" n]
     [\"outcome\" (the Write-Outcome header)] [\"pairing\" (the Write-Pairing header)]
     [\"body\" (the answer's, read)] [\"error\" (why none came)]}
                                                    RecvAck — \"did\" \"applied\",
                                                    \"conflict\" or \"refused\" (with the
                                                    \"draft\" kept), and the next is sent;
                                                    \"stale\" for one answered before; or
                                                    \"again\": no answer (`outcome`), it
                                                    stays queued until the next \"send\" —
                                                    or refused under a pairing since
                                                    ended, and sent under the present one
    {\"op\" \"asked\" \"under\" n (the ask's own) [\"status\" n]
     [\"pairing\" (the Write-Pairing header)] [\"body\" (the answer's, read)]
     [\"error\" (why none came)]}
                                                    the answer to an \"ask\": \"did\"
                                                    \"named\" or \"unnamed\", and the
                                                    oldest write is sent; \"refused\"
                                                    (401, 403: with the \"draft\" the
                                                    oldest write is kept as), and the
                                                    next is asked for; \"again\", it is
                                                    asked again at the next \"send\"; or
                                                    \"stale\", of an ask made under a
                                                    pairing the device has left
    {\"op\" \"redo\" \"draft\" id \"id\" new-id [\"text\" t]}
                                                    a draft made again: one refused, Redo,
                                                    under the id it has; one that conflicted,
                                                    Write, under the new id (\"id\" in the
                                                    answer says which it went under) — with
                                                    \"text\", setting that in place of what
                                                    it set, where there is a text to settle
                                                    (`reconciling`)
    {\"op\" \"discard\" \"draft\" id}                  a draft let go of
    {\"op\" \"paired\" [\"name\" name \"under\" n]}   what any other answer said of the
                                                    pairing in force (its Write-Pairing
                                                    header, handed on as it is, with the
                                                    pairing — \"pairing\" of the outbox,
                                                    0 where it has none — the device was
                                                    on when the request was made: \"did\"
                                                    \"same\" where it said none, or the
                                                    one the device knows; \"stale\" where
                                                    the device has left that pairing
                                                    since, and nothing is heard); or, with no
                                                    \"name\" at all, the device was paired
                                                    again and has not heard its name yet:
                                                    nothing is sent until it has (\"ask\").
                                                    What is sent from now on is sent under
                                                    this pairing
    {\"op\" \"refreshed\" \"ids\" ids}                Refresh: the copy was brought to the
                                                    server's, and has the applied writes
                                                    `ids`: they are laid over it no longer
                                                    (a catching up says which, at its end:
                                                    those `settled` as it began, and none
                                                    where the server's graph was not built
                                                    since its last write)

  \"did\" \"refused\" with \"why\" where a step cannot be taken (an id used before, no such
  draft): nothing changed."
  [outbox {:strs [op id] :as said}]
  (let [outbox (if (map? outbox) outbox none)
        out    (fn [after more]
                 (cond-> (merge {"state" after} more)
                   (not= (kept outbox) (kept after)) (assoc "keep" (kept after))))
        ;; (a write not answered waits for the port to ask again — "waits" — and what is
        ;; made meanwhile is queued behind it without another try)
        sent   (fn [after more]
                 (let [[after carry] (if (get after "waits") [after nil] (send-oldest after))]
                   (out after (merge more carry))))
        no     (fn [why] {"state" outbox "did" "refused" "why" why})]
    (case op
      "load"      {"state" (loaded (get said "kept") (get said "c")) "did" "loaded"}
      "write"     (cond
                    (not (and (string? id) (seq id)))  (no "a write is handed in with its id")
                    (contains? (ids outbox) id)        (no "that id is another write's")
                    (not (string? (get-in said ["write" "route"]))) (no "a write names its route")
                    (in-the-way outbox (get said "write"))
                    (no (declined (get said "write") (in-the-way outbox (get said "write"))))
                    :else (sent (queue outbox id (get said "write")) {"did" "queued" "id" id}))
      "send"      (let [said (sent (dissoc outbox "waits") {})]
                    (assoc said "did" (cond (get said "send") "sent" (get said "ask") "asking" :else "idle")))
      "asked"     (if (= (get said "under") (get outbox "pairing" 0))
                    (let [[after did] (asked outbox said)]
                      (if (= "again" (get did "did")) (out after did) (sent after did)))
                    {"state" outbox "did" "stale"})
      "answer"    (let [[after did] (answer outbox said)]
                    ;; (what was answered is out of the way: the next goes at once — and so
                    ;; does one refused for the pairing it named, naming the one in force;
                    ;; one not answered waits for the port to ask again)
                    (if (and (= "again" (get did "did")) (not= "refused" (outcome said)))
                      (out (assoc after "waits" true) did)
                      (sent after did)))
      "redo"      (let [found  (first (filter #(= (get said "draft") (get % "id")) (get outbox "drafts")))
                        others (fn [o] (update o "drafts" (fn [ds] (vec (remove #(= (get said "draft") (get % "id")) ds)))))]
                    (cond
                      (nil? found) (no "no such draft")
                      (and (some? (get said "text")) (nil? (reconciling outbox found)))
                      (no "there is no text of this one to settle: send it again as it is, or discard it")
                      (in-the-way outbox (get found "write"))
                      (no (declined (get found "write") (in-the-way outbox (get found "write"))))
                      ;; refused: the same write under the same id — the server may hold an
                      ;; earlier sending of it, and a new id would make it twice
                      (= "refused" (get found "outcome"))
                      (do (trace/emit! {:act "Redo" :c (c-of outbox) :id (get found "id")})
                          (sent (update (others outbox) "queue" (fnil conj []) (get found "write"))
                                {"did" "queued" "id" (get found "id")}))
                      (not (and (string? id) (seq id)))  (no "a write is handed in with its id")
                      (contains? (ids outbox) id)        (no "that id is another write's")
                      :else (sent (queue (others outbox) id (redone outbox found (get said "text")) true) {"did" "queued" "id" id})))
      "discard"   (if (some #(= (get said "draft") (get % "id")) (get outbox "drafts"))
                    (out (update outbox "drafts" (fn [ds] (vec (remove #(= (get said "draft") (get % "id")) ds))))
                         {"did" "discarded"})
                    (no "no such draft"))
      "paired"    (let [under (get said "under")]
                    ;; (an answer to a request made under a pairing the device has left:
                    ;; the name it carries is that one's, or was in force only then)
                    (if (and (number? under) (not= under (get outbox "pairing" 0)))
                      {"state" outbox "did" "stale"}
                      (let [after (if (contains? said "name")
                                    (heard outbox (get said "name"))
                                    (-> outbox (update "pairing" (fnil inc 0)) (dissoc "named" "unnamed" "asking")))]
                        (if (= after outbox)
                          {"state" outbox "did" "same"}
                          (sent (dissoc after "waits") {"did" "paired"})))))
      "refreshed" (let [has   (set (get said "ids"))
                        after (update outbox "settled" (fn [ws] (vec (remove #(has (get % "id")) ws))))]
                    (trace/emit! {:act "Refresh" :c (c-of outbox) :kept (settled after)})
                    (out after {"did" "refreshed"}))
      (no (str "no such step: " op)))))

;; ------------------------------------------------------------ shown as pending

(defn waiting
  "The writes the device shows as pending, the oldest first: [[id doc about state] …],
  the state \"sending\" for the one on its way, else \"waiting\"."
  [outbox]
  (vec (for [{:strs [id doc about]} (get outbox "queue")]
         [id (text doc) (text about) (if (= id (get outbox "flying")) "sending" "waiting")])))

(defn- shown [v] (if (nil? v) "nothing" (text v)))

(def unpaired
  "What is said of a write refused for want of authority: the refusal says only that the
  device's pairing has ended, not what became of an earlier sending."
  "This device may no longer write here. An earlier sending of this may have been applied: once the device is paired again, send it again and the server will say.")

(defn drafts
  "The writes the server did not take, kept: [[id doc about outcome expected holds said]
  …] — what it expected the server to hold and what the server said it holds, as text
  (\"\" where it was not a compare, or the server did not say); of one refused for want of
  authority, that an earlier sending may have been applied (`unpaired`)."
  [outbox]
  (vec (for [{:strs [id write outcome said holds current status]} (get outbox "drafts")]
         [id (text (get write "doc")) (text (get write "about")) (text outcome)
          (if (= "set" (get write "kind")) (shown (get write "expect")) "")
          (if holds (shown current) "")
          (cond->> (text said)
            (#{401 403} status)
            (str unpaired (when (seq (text said)) " The server said: ")))])))

(defn says
  "What is said, in a line, of what the outbox holds — nil where it holds nothing to say."
  [outbox]
  (let [n (count (get outbox "queue"))
        m (count (get outbox "drafts"))
        of (fn [k one many] (when (pos? k) (str k " " (if (= 1 k) one many))))]
    (some->> [(of n "change waits to be sent" "changes wait to be sent")
              (of m "was not made: kept as a draft" "were not made: kept as drafts")]
             (remove nil?) seq (str/join "; "))))

;; -------------------------------------------------------------- laid over the copy

(defn- attr-key [a] (let [a (text a)] (keyword (if (str/starts-with? a ":") (subs a 1) a))))

(defn lay
  "The device's copy with its own writes laid over it: `db` — the copy, as the server
  sent it — with what each queued write, and each applied since the copy was last the
  server's, changes of it (its \"lays\"), in their order: the object's attribute from the
  value the write saw to its new one. A queued one whose object no longer holds what it
  saw (or is not in the copy) lays nothing: the server will say what became of it. One
  applied is laid whatever the copy holds: the server has had it so. `ident` is the
  attribute an object is named by. Each draft the outbox keeps is laid over it too, as a
  fact of its own ([_ :moldable/draft id], declared with the framework's own attributes:
  co.fwoar.moldable.meta): what a command that needs a draft asks of the graph, as a
  command asks of anything (its :when). The copy itself is never changed: what is kept,
  and what the sync reads, is `db`."
  [db ident outbox]
  (reduce
   (fn [db [i {:strs [id]}]] (d/db-with db [[:db/add (- (inc i)) :moldable/draft id]]))
   (reduce
    (fn [db [applied? [{:strs [object attr] :as laid} :as lays]]]
      (let [held (fn [eid attr] (get (d/entity db eid) (attr-key attr)))
            eid  (when (and ident (seq (text object))) (d/entid db [ident object]))]
        (if (and eid (or applied? (over? laid (held eid attr))))
          (d/db-with db (mapcat (fn [{:strs [attr new]}]
                                  (let [k (attr-key attr) was (held eid attr)]
                                    (when (not= was new)
                                      (cond-> []
                                        (some? was) (conj [:db/retract eid k was])
                                        (some? new) (conj [:db/add eid k new])))))
                                lays))
          db)))
    db
    (concat (map #(vector true (get % "lays")) (get outbox "settled"))
            (map #(vector false (get % "lays")) (get outbox "queue"))))
   (map-indexed vector (get outbox "drafts"))))
