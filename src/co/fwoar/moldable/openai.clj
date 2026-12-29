(ns co.fwoar.moldable.openai
  "The OpenAI-style chat protocol (POST /v1/chat/completions, streamed), for the
  provider plugins that speak it — a local llama.cpp server, a router of many
  models. Not a provider itself: a plugin registers one built on these.

  `chat-stream` takes co.fwoar.moldable.models' options and deltas; `adapt` is
  what the provider adds: {:messages (fn [messages]) :payload (fn [payload])},
  applied to the request before it is sent."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import (java.net URI)
           (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers)
           (java.nio.charset StandardCharsets)
           (java.time Duration)))

(def ^:private client (delay (HttpClient/newHttpClient)))

(defn- send-once-more
  "Send a request; when the sending fails before any response came back (a pooled
  connection the server had closed: \"header parser received no bytes\"), send it
  once more on a fresh one. Nothing had reached the caller, so nothing is said
  twice; a timeout is not sent again."
  [^HttpClient c ^HttpRequest req handler]
  (try (.send c req handler)
       (catch java.net.http.HttpTimeoutException e (throw e))
       (catch java.io.IOException _ (.send c req handler))))

(defn base "An api-base without the slashes at its end." [api-base]
  (str/replace (str api-base) #"/+$" ""))

(defn- request
  ^HttpRequest [url api-key body timeout-seconds]
  (let [b (cond-> (-> (HttpRequest/newBuilder (URI/create url))
                      (.timeout (Duration/ofSeconds timeout-seconds))
                      (.header "Content-Type" "application/json"))
            (seq api-key) (.header "Authorization" (str "Bearer " api-key)))]
    (.build (if body
              (.POST b (HttpRequest$BodyPublishers/ofString (json/write-str body) StandardCharsets/UTF_8))
              (.GET b)))))

(def ^:private reasons
  {400 "Bad Request" 401 "Unauthorized" 403 "Forbidden" 404 "Not Found" 408 "Request Timeout"
   429 "Too Many Requests" 500 "Internal Server Error" 502 "Bad Gateway" 503 "Service Unavailable"
   504 "Gateway Timeout"})

(defn- http-error
  ([status] (http-error status nil))
  ([status body]
   (let [detail (when (and body (not (str/blank? body)))
                  (let [s (str/trim (str/replace body #"\s+" " "))]
                    (str " — " (if (> (count s) 500) (str (subs s 0 500) "…") s))))]
     (ex-info (str "HTTP Error " status (when-let [r (reasons status)] (str ": " r)) detail)
              {:http-status status :body body}))))

(defn send-json
  "-> the parsed JSON response; throws on any failure."
  [url api-key body timeout-seconds]
  (let [resp (.send ^HttpClient @client (request url api-key body timeout-seconds)
                    (HttpResponse$BodyHandlers/ofString StandardCharsets/UTF_8))]
    (when (>= (.statusCode resp) 400)
      (throw (http-error (.statusCode resp) (.body resp))))
    (json/read-str (.body resp))))

;; Which endpoints expose llama.cpp's /tokenize. Probed once each: a server
;; without one answers once, and is not asked again.
(def ^:private tokenize-ok (atom {}))

(defn count-tokens
  "Exact token count via llama.cpp's /tokenize, or nil where the server has none."
  [api-base api-key s]
  (let [b (base api-base)]
    (when-not (false? (get @tokenize-ok b))
      (try
        (let [out (send-json (str b "/tokenize") api-key {"content" s} 120)]
          (swap! tokenize-ok assoc b true)
          (count (if (map? out) (get out "tokens" out) out)))
        (catch Exception _
          (swap! tokenize-ok assoc b false)
          nil)))))

(defn detect-model
  "Best-effort: the first id from GET /v1/models (or a custom path), or nil."
  ([api-base api-key] (detect-model api-base api-key "/v1/models"))
  ([api-base api-key path]
   (try (get-in (send-json (str (base api-base) path) api-key nil 10) ["data" 0 "id"])
        (catch Exception _ nil))))

(defn normalize-tool-call-deltas
  "Assign collision-free integer `index` values to a batch of streamed OpenAI
  `delta.tool_calls` maps, returning `[next-state normalized-calls]`.

  Standard OpenAI streams give each parallel call its own `index` (0, 1, ...)
  and send continuation chunks with the same `index` and no `id`. Some
  OpenAI-compatible backends (notably Google Gemini's /v1beta/openai) omit
  `index` or send `index: 0` for every parallel call while giving each call a
  distinct `id`. When a delta starts a new call whose raw `index` is missing or
  already belongs to another call, allocate a fresh index and route subsequent
  continuation chunks for that raw `index` to it."
  [state tool-calls]
  (reduce
   (fn [[st out] tc]
     (let [raw-idx (get tc "index")
           raw-key (if (some? raw-idx) raw-idx ::none)
           id      (not-empty (get tc "id"))
           fname   (not-empty (get-in tc ["function" "name"]))
           free?   (fn [i]
                     (and (integer? i)
                          (not (contains? (:idx->id st) i))
                          (not (contains? (:named st) i))))
           out-idx (cond
                     ;; Same id seen earlier in this completion -> keep its slot.
                     (and id (contains? (:id->idx st) id))
                     (get-in st [:id->idx id])

                     ;; New id -> use raw-idx if present and free, else allocate.
                     id
                     (if (free? raw-idx) raw-idx (:next-idx st 0))

                     ;; No id, but carries a function name -> attach to an
                     ;; unnamed slot for this raw-idx (split id/name chunks),
                     ;; else use free raw-idx, else allocate.
                     fname
                     (let [cand (get-in st [:raw->last-idx raw-key]
                                        (when (integer? raw-idx) raw-idx))]
                       (cond
                         (and (some? cand) (not (contains? (:named st) cand))) cand
                         (free? raw-idx) raw-idx
                         :else (:next-idx st 0)))

                     ;; Pure continuation chunk (arguments delta).
                     :else
                     (or (get-in st [:raw->last-idx raw-key])
                         (when (integer? raw-idx) raw-idx)
                         0))
           st'     (cond-> (-> st
                               (assoc :next-idx (max (:next-idx st 0) (inc out-idx)))
                               (assoc-in [:raw->last-idx raw-key] out-idx))
                     id    (-> (assoc-in [:id->idx id] out-idx)
                               (assoc-in [:idx->id out-idx] id))
                     fname (update :named (fnil conj #{}) out-idx))]
       [st' (conj out (assoc tc "index" out-idx))]))
   [state []]
   tool-calls))

(defn chat-stream
  "Stream a chat completion, calling `on-delta` with [kind payload] for kind in
  \"reasoning\" \"content\" \"toolcall\" \"usage\". `extra-body` is merged under the
  core fields, so it can carry backend-specific parameters without overriding
  model/messages/stream."
  ([opts on-delta] (chat-stream opts on-delta nil))
  ([{:keys [api-base model api-key messages temperature max-tokens tools extra-body tool-choice]} on-delta adapt]
   (let [payload (cond-> (merge extra-body
                                {"model" model
                                 "messages" ((or (:messages adapt) identity) messages)
                                 "temperature" temperature
                                 "max_tokens" max-tokens
                                 "stream" true
                                 ;; ask the backend to report token usage in a final chunk
                                 "stream_options" {"include_usage" true}})
                   (seq tools) (assoc "tools" tools)
                   tool-choice (assoc "tool_choice" tool-choice)
                   (:payload adapt) ((:payload adapt)))
         resp    (send-once-more @client
                                 (request (str (base api-base) (or (:path adapt) "/v1/chat/completions")) api-key payload 600)
                                 (HttpResponse$BodyHandlers/ofLines))]
     (when (>= (.statusCode resp) 400)
       (let [err-body (with-open [lines ^java.util.stream.Stream (.body resp)]
                        (str/join "\n" (iterator-seq (.iterator lines))))]
         (throw (http-error (.statusCode resp) err-body))))
     (with-open [lines ^java.util.stream.Stream (.body resp)]
       (let [tc-state (volatile! {})]
         (loop [it (.iterator lines)]
           (when (.hasNext it)
             (let [line (str/trim (.next it))
                   data (when (str/starts-with? line "data:") (str/trim (subs line 5)))]
               (when-not (= data "[DONE]")
                 (when-let [obj (when data (try (json/read-str data) (catch Exception _ nil)))]
                   (when (seq (get obj "usage")) ; usage chunk (choices is usually empty here)
                     (on-delta ["usage" (get obj "usage")]))
                   (when-let [delta (get-in obj ["choices" 0 "delta"])]
                     (when-let [rc (or (not-empty (get delta "reasoning_content")) (not-empty (get delta "reasoning")))]
                       (on-delta ["reasoning" rc]))
                     (when-let [tcs (seq (get delta "tool_calls"))]
                       (let [[st' norm] (normalize-tool-call-deltas @tc-state tcs)]
                         (vreset! tc-state st')
                         (on-delta ["toolcall" norm])))
                     (when-let [piece (not-empty (get delta "content"))]
                       (if (get-in delta ["extra_content" "google" "thought"])
                         (when-let [s (not-empty (str/replace piece #"^<thought>|</thought>$" ""))]
                           (on-delta ["reasoning" s]))
                         (when-let [s (not-empty (str/replace piece #"^</thought>" ""))]
                           (on-delta ["content" s]))))))
                 (recur it))))))))))
