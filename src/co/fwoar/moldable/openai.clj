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

(defn- http-error [status]
  (ex-info (str "HTTP Error " status (when-let [r (reasons status)] (str ": " r))) {:http-status status}))

(defn send-json
  "-> the parsed JSON response; throws on any failure."
  [url api-key body timeout-seconds]
  (let [resp (.send ^HttpClient @client (request url api-key body timeout-seconds)
                    (HttpResponse$BodyHandlers/ofString StandardCharsets/UTF_8))]
    (when (>= (.statusCode resp) 400)
      (throw (http-error (.statusCode resp))))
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
  "Best-effort: the first id from GET /v1/models, or nil."
  [api-base api-key]
  (try (get-in (send-json (str (base api-base) "/v1/models") api-key nil 10) ["data" 0 "id"])
       (catch Exception _ nil)))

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
                   (:payload adapt) ((:payload adapt))
                   (seq tools) (assoc "tools" tools)
                   tool-choice (assoc "tool_choice" tool-choice))
         resp    (send-once-more @client
                                 (request (str (base api-base) "/v1/chat/completions") api-key payload 600)
                                 (HttpResponse$BodyHandlers/ofLines))]
     (when (>= (.statusCode resp) 400)
       (.close ^java.util.stream.Stream (.body resp))
       (throw (http-error (.statusCode resp))))
     (with-open [lines ^java.util.stream.Stream (.body resp)]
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
                   (when (seq (get delta "tool_calls"))
                     (on-delta ["toolcall" (get delta "tool_calls")]))
                   (when-let [piece (not-empty (get delta "content"))]
                     (on-delta ["content" piece]))))
               (recur it)))))))))
