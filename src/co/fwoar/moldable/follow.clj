(ns co.fwoar.moldable.follow
  "The server's side of followed sources (co.fwoar.moldable.progress; the browser's is
  follow.cljs, a native port's co.fwoar.moldable-native.loop's): one stream per client,
  in any application that serves one — the framework's own (co.fwoar.moldable.app) and
  any other (the wiki's server) — and the sources it carries changed by small requests
  against it (facts#e0a96377, ticket:acf33e88):

    POST <api>/follow {sources?}          the client's stream, as Server-Sent Events: first
                                          {type open, stream <id>}, then each source's payload
                                          with its key, as it is now and again each time it
                                          changes; {type alive} now and then
    POST <api>/follow/subscribe {stream, sources [{key, query, inputs, view, …}]}
                                          those sources carried too -> {stream, keys}
    POST <api>/follow/unsubscribe {stream, keys}
                                          those let go -> {stream, keys}

  A source is a body as `asked` reads one, with its \"key\" (the client's name for it,
  which comes back with each payload). The stream is read under the authority of the
  request that opened it — the graph that request may read, asked again every second,
  once a turn for every source it carries — and only the sources whose payload changed
  are sent. A subscription is accepted only from the client that opened the stream (the
  same `owner`, whatever the application says identifies a token): a request with
  another token can neither read through a stream that is not its own nor widen what
  one reads. A stream the server does not know (ended, or never opened) is said by 410:
  the client opens another. A stream ends when its reader is gone (a frame cannot be
  written: a keep-alive now and then makes sure it is noticed) or after `:for`, and its
  subscriptions are forgotten with it.

  What changes the graph is the application's: a stream only reads it again, and an
  application that has signals of its own for what changed outside it (another
  process's writes) says so by `:notice`, asked before each reading."
  (:require [co.fwoar.moldable.progress :as progress]
            [co.fwoar.moldable.sse :as sse])
  (:import (java.security MessageDigest)
           (java.util UUID)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(def timing
  "How often a followed source is asked again (:every), how long a stream is kept before
  it ends — the client opens another — (:for), and how long a stream may be quiet before
  a keep-alive is sent (:alive), in milliseconds."
  {:every 1000 :for (* 60 60 1000) :alive 15000})

(defn asked
  "What a source asks (its JSON body: {query, inputs, view, types?, headings?}) ->
  [query inputs view opts], as `progress/payload` takes them."
  [{:strs [query inputs view types headings]}]
  [(str query)
   (if (sequential? inputs) (vec inputs) [])
   (str view)
   {:types (when (sequential? types) (vec types)) :headings (when (sequential? headings) (vec headings))}])

(defn now
  "What the source `body` asks for holds over `snapshot` -> a payload, or
  {\"error\" message} where its query fails."
  [snapshot body]
  (let [[q ins view opts] (asked body)]
    (try (progress/payload snapshot q ins view opts)
         (catch Exception exc {"error" (or (ex-message exc) (str exc))}))))

(defn owner
  "Who a request is, for its stream, from what identifies its authority (a token, or a
  description of an anonymous one) -> a digest of it: what is kept beside a stream is
  never the token itself."
  [identity]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (pr-str identity) "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defonce ^{:doc "The streams open: id -> {:owner, :sources {key body}, :wake (a queue a
  subscription puts to, so the stream reads it at once)}."}
  streams (atom {}))

(defn- keyed
  "The sources of `sources` that have a key -> {key body}."
  [sources]
  (into {} (for [s (when (sequential? sources) sources)
                 :when (and (map? s) (string? (get s "key")) (seq (get s "key")))]
             [(get s "key") s])))

(defn- json-answer [status m] {:status status :body m})

(defn- held
  "The stream `id` as `owner` may change it -> nil, or the refusal."
  [id owner]
  (let [s (get @streams id)]
    (cond (not (string? id)) (json-answer 400 {"error" "say which stream: {stream, …}"})
          (nil? s)           (json-answer 410 {"error" "no such stream: open another" "stream" id})
          (not= owner (:owner s)) (json-answer 403 {"error" "this stream was opened by another token"}))))

(defn subscribe!
  "Carry the sources of `body` ({stream, sources [{key …}]}) on the stream it names, as
  `owner` asks -> {:status :body}: 200 {stream, keys} (every key the stream carries now),
  400, 403 (another's stream) or 410 (none such)."
  [owner {:strs [stream sources]}]
  (or (held stream owner)
      (let [add (keyed sources)
            s   (get (swap! streams (fn [m] (if (contains? m stream) (update-in m [stream :sources] merge add) m))) stream)]
        (if-not s
          (json-answer 410 {"error" "no such stream: open another" "stream" stream})
          (do (.offer ^LinkedBlockingQueue (:wake s) :subscribed)
              (json-answer 200 {"stream" stream "keys" (vec (sort (keys (:sources s))))}))))))

(defn unsubscribe!
  "Let go of the keys of `body` ({stream, keys}) on the stream it names, as `owner` asks
  -> as `subscribe!`."
  [owner {:strs [stream keys]}]
  (or (held stream owner)
      (let [gone (set (filter string? (when (sequential? keys) keys)))
            s    (get (swap! streams (fn [m] (if (contains? m stream) (update-in m [stream :sources] #(apply dissoc % gone)) m))) stream)]
        (if-not s
          (json-answer 410 {"error" "no such stream: open another" "stream" stream})
          (json-answer 200 {"stream" stream "keys" (vec (sort (clojure.core/keys (:sources s))))})))))

(defn open!
  "A stream opened for `owner`, carrying the sources of `body` ({sources?}) -> its id."
  [owner body]
  (let [id (str (UUID/randomUUID))]
    (swap! streams assoc id {:owner owner :sources (keyed (get body "sources")) :wake (LinkedBlockingQueue.)})
    id))

(defn stream!
  "Send the stream `id` by `frame!` until `:for` has gone by or its reader is gone (a
  throw out of `frame!`): {type open, stream} first, then, each turn, every source it
  carries whose payload changed, with its key — the graph (`snapshot-of`, fn [] -> the
  graph as the opening request may read it) read once a turn, every `:every` or as soon
  as a subscription comes; `:notice` (fn []) asked before each reading; {type alive}
  after `:alive` of quiet. Then the stream is forgotten."
  [snapshot-of id frame! opts]
  (let [{:keys [every alive notice] for* :for} (merge timing opts)
        ^LinkedBlockingQueue wake (get-in @streams [id :wake])
        clock #(System/currentTimeMillis)
        until (+ (clock) for*)]
    (try
      (frame! {"type" "open" "stream" id})
      (loop [last {} quiet-since (clock)]
        (when notice (notice))
        (let [sources (get-in @streams [id :sources] {})
              snap    (when (seq sources) (try (snapshot-of) (catch Exception exc exc)))
              now*    (into {} (for [[k src] sources]
                                 [k (if (instance? Exception snap)
                                      {"error" (or (ex-message snap) (str snap))}
                                      (now snap src))]))
              changed (filter (fn [[k p]] (not= p (get last k ::none))) now*)
              t       (clock)
              alive?  (and (empty? changed) (>= (- t quiet-since) alive))]
          (doseq [[k p] (sort-by key changed)] (frame! (assoc p "key" k)))
          (when alive? (frame! {"type" "alive"}))
          (when (and (contains? @streams id) (< t until))
            ;; (a subscription wakes the stream; otherwise it reads again after :every)
            (.poll wake (long every) TimeUnit/MILLISECONDS)
            (.clear wake)
            ;; (what was let go of is forgotten, so that following it again sends it again)
            (recur now* (if (or (seq changed) alive?) t quiet-since)))))
      (finally (swap! streams dissoc id)))))

(defn response
  "POST <api>/follow answered: the client's stream, as Server-Sent Events
  (co.fwoar.moldable.sse/response), opened for `owner` with the sources of `body` —
  see `stream!`."
  [snapshot-of owner body opts]
  (let [id (open! owner body)]
    (sse/response (fn [frame!] (stream! snapshot-of id frame! opts)))))

(defn route
  "The answer to a request of the follow routes, for an application that serves them
  over its own: `sub` is the path after <api>/follow (\"\", \"/subscribe\",
  \"/unsubscribe\") -> a streaming response (`response`), or {:status :body} with the
  body a map for the application to answer as JSON; nil for no such route."
  [sub snapshot-of owner body opts]
  (case sub
    ""             (response snapshot-of owner body opts)
    "/subscribe"   (subscribe! owner body)
    "/unsubscribe" (unsubscribe! owner body)
    nil))
