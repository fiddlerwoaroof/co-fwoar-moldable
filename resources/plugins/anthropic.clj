(ns plugins.anthropic
  "Model provider: Anthropic's models through their own API (the Messages API),
  by the official Java SDK — beside the providers that speak the OpenAI-style
  chat protocol (plugins.local, plugins.openrouter).

  A models.json entry is an Anthropic one when its api_base is Anthropic's:

      {\"id\": \"claude-opus\", \"api_base\": \"https://api.anthropic.com\",
       \"key_env\": \"ANTHROPIC_API_KEY\", \"model\": \"claude-opus-5-5\"}

  `chat-stream` here has the contract of co.fwoar.moldable.models/chat-stream — the same
  options, the same `[kind payload]` deltas (\"reasoning\" \"content\" \"toolcall\"
  \"usage\") — so the Ask engine's tool loop, the summaries, the graph drafter and
  the moldable UIs' prompts run on an Anthropic model unchanged. What differs is
  translated here, both ways:

  - the conversation: OpenAI-shaped messages (a system message, assistant turns
    carrying tool_calls, one role \"tool\" message per result) become Messages API
    ones (a top-level system, tool_use blocks, the results of one turn gathered
    into one user message);
  - an assistant turn that used tools is sent back exactly as the model wrote it,
    its thinking blocks included, not rebuilt from what the engine kept: the API
    ties thinking to the turn it came with. `turns` remembers each such turn by
    its tool-call ids for that;
  - what these models do not take is not sent: no temperature, no forced tool
    choice (the choice is left to the model), and thinking is adaptive, shown in
    summary so the reasoning stream has something in it.

  From a models.json entry's extra_body: \"effort\" (low … max; \"high\" if absent)
  and \"fallbacks\": \"default\", which asks the API to re-run a request the model
  declines on another model in the same call (the server-side fallback beta)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [co.fwoar.moldable.models :as models])
  (:import (com.anthropic.client AnthropicClient)
           (com.anthropic.client.okhttp AnthropicOkHttpClient)
           (com.anthropic.core JsonValue ObjectMappers)
           (com.anthropic.core.http StreamResponse)
           (com.anthropic.errors AnthropicServiceException)
           (com.anthropic.helpers BetaMessageAccumulator)
           (com.anthropic.models.beta.messages BetaMessage BetaOutputConfig BetaOutputConfig$Effort
                                               BetaRawContentBlockDeltaEvent BetaRawContentBlockStartEvent
                                               BetaRawMessageStreamEvent BetaStopReason
                                               BetaThinkingConfigAdaptive BetaThinkingConfigAdaptive$Display
                                               MessageCreateParams)
           (java.util Optional)))

(def ^:private gateway-prefix
  "An api_base of anthropic+<url> is the Messages API at another address (a
  gateway; the tests' stand-in server)."
  "anthropic+")

(defn api?
  "Is this api_base Anthropic's API (and so this namespace's to speak to)?"
  [api-base]
  (let [b (str api-base)]
    (boolean (or (str/starts-with? b gateway-prefix)
                 (re-find #"^https://api\.anthropic\.com(/|$)" b)))))

(defn- base-url
  "The address to give the SDK, or nil for its own default."
  [api-base]
  (let [b (str api-base)]
    (when (str/starts-with? b gateway-prefix)
      (subs b (count gateway-prefix)))))

(defonce ^:private clients (atom {}))

(defn- client ^AnthropicClient [api-base api-key]
  (let [k [(base-url api-base) api-key]]
    (or (@clients k)
        (let [c (cond-> (-> (AnthropicOkHttpClient/builder) (.apiKey ^String api-key))
                  (first k) (.baseUrl ^String (first k))
                  true      (.build))]
          (swap! clients assoc k c)
          c))))

;; ------------------------------------------------------------- the conversation

(defonce ^{:doc "Assistant turns that called tools, as the model wrote them (their
  content blocks, as the API's JSON): {#{tool-call id ...} [block ...]}. Kept so a
  turn goes back with its thinking blocks; bounded, newest kept."}
  turns
  (atom {}))

(def ^:private max-turns 400)

(defn- remember-turn! [ids content]
  (swap! turns (fn [m]
                 (let [m (assoc m ids content)]
                   (if (> (count m) max-turns)
                     (into {} (take-last (quot max-turns 2) m))
                     m)))))

(defn- text-of
  "A message's content as text (a string, or OpenAI's list of text parts)."
  [content]
  (cond (string? content) content
        (sequential? content) (str/join "\n" (keep #(get % "text") content))
        :else ""))

(defn- image-block
  "OpenAI's image part (a data: URL) as the API's image block, or nil for any other
  part (an image by address is not fetched here)."
  [part]
  (when (= "image_url" (get part "type"))
    (let [url (str (get-in part ["image_url" "url"]))
          [_ media data] (re-find #"^data:([^;,]+);base64,(.*)$" url)]
      (when data {"type" "image" "source" {"type" "base64" "media_type" media "data" data}}))))

(defn- user-content
  "A user message's content for the API: its text, or — when the caller marked a
  part as a cache breakpoint (OpenAI's list of text parts, a part carrying
  \"cache_control\", as OpenRouter takes them for these models) or gave an image (a
  data: URL) — its parts as blocks, each mark kept where the caller put it."
  [content]
  (if (and (sequential? content) (some #(or (get % "cache_control") (= "image_url" (get % "type"))) content))
    (vec (for [part content
               :let [b (or (image-block part) (when (seq (get part "text")) {"type" "text" "text" (get part "text")}))]
               :when b]
           (cond-> b (get part "cache_control") (assoc "cache_control" (get part "cache_control")))))
    (text-of content)))

(defn- assistant-content
  "An assistant turn's content blocks: as remembered, when it called tools;
  otherwise rebuilt from its text and tool calls."
  [{:strs [content tool_calls]}]
  (or (when (seq tool_calls)
        (@turns (set (map #(get % "id") tool_calls))))
      (vec (concat
            (when-not (str/blank? (text-of content))
              [{"type" "text" "text" (text-of content)}])
            (for [{:strs [id function]} tool_calls]
              {"type" "tool_use" "id" id "name" (get function "name")
               "input" (let [a (get function "arguments")
                             a (if (string? a) (try (json/read-str a) (catch Exception _ {})) a)]
                         (if (map? a) a {}))})))))

(defn translate
  "OpenAI-shaped messages -> {:system text :messages [Messages API message ...]}.
  System messages become the top-level system; the tool results that follow an
  assistant turn are gathered into one user message, as the API wants them."
  [messages]
  (let [system (str/join "\n\n" (keep #(when (= "system" (get % "role")) (not-empty (text-of (get % "content"))))
                                      messages))
        out    (reduce
                (fn [out {:strs [role content tool_call_id] :as m}]
                  (case role
                    "system" out
                    "tool"
                    (let [result {"type" "tool_result" "tool_use_id" tool_call_id "content" (text-of content)}
                          prev   (peek out)]
                      (if (and prev (= "user" (get prev "role")) (::results (meta prev)))
                        (conj (pop out) (with-meta (update prev "content" conj result) {::results true}))
                        (conj out (with-meta {"role" "user" "content" [result]} {::results true}))))
                    "assistant"
                    (let [blocks (assistant-content m)]
                      (cond-> out (seq blocks) (conj {"role" "assistant" "content" blocks})))
                    (conj out {"role" "user" "content" (user-content content)})))
                []
                messages)]
    {:system system :messages out}))

(defn- tool-definitions
  "OpenAI tool definitions -> Messages API ones."
  [tools]
  (vec (for [{:strs [function]} tools :when function]
         {"name" (get function "name")
          "description" (get function "description" "")
          "input_schema" (or (get function "parameters") {"type" "object" "properties" {}})})))

;; the API takes four cache breakpoints in a request, and refuses one with more
(def ^:private most-breakpoints 4)

(defn- marks
  "How many of `messages`' blocks are marked as cache breakpoints."
  [messages]
  (count (for [m messages, b (let [c (get m "content")] (when (sequential? c) c)) :when (get b "cache_control")] b)))

(defn- keep-marks
  "`messages` with only the last `n` of their cache breakpoints: what an earlier one
  would have cached is the beginning of what a later one does."
  [messages n]
  (let [drop-count (volatile! (- (marks messages) n))]
    (mapv (fn [m]
            (if (sequential? (get m "content"))
              (update m "content"
                      (partial mapv (fn [b] (if (and (get b "cache_control") (pos? @drop-count))
                                              (do (vswap! drop-count dec) (dissoc b "cache_control"))
                                              b))))
              m))
          messages)))

(def ^:private fallback-beta "server-side-fallback-2026-07-01")

(defn request
  "The request for one completion -> MessageCreateParams. `max-tokens` below 16000
  is taken as tuned for a small local model and raised: thinking and the answer
  share the budget here, and a stream has no timeout to keep it short."
  ^MessageCreateParams [{:keys [model messages max-tokens tools extra-body cache-tail]}]
  (let [{:keys [system messages]} (translate messages)
        room   (- most-breakpoints (if cache-tail 1 0))
        messages (keep-marks messages room)
        effort (get extra-body "effort" "high")
        b (-> (MessageCreateParams/builder)
              (.model ^String model)
              (.maxTokens (long (if (and max-tokens (>= max-tokens 16000)) max-tokens 64000)))
              (.messages (JsonValue/from messages))
              ;; adaptive is the one thinking mode all of these models take; in
              ;; summary, or the reasoning would stream as nothing
              (.thinking (-> (BetaThinkingConfigAdaptive/builder)
                             (.display BetaThinkingConfigAdaptive$Display/SUMMARIZED)
                             (.build)))
              (.outputConfig (-> (BetaOutputConfig/builder)
                                 (.effort (BetaOutputConfig$Effort/of ^String effort))
                                 (.build))))]
    (when (seq system)
      ;; the conventions and the catalog lead every Ask request: a stable prefix, cached —
      ;; by a breakpoint of its own while there is one to spare, else by the messages' first
      (.system b (JsonValue/from [(cond-> {"type" "text" "text" system}
                                    (< (marks messages) room) (assoc "cache_control" {"type" "ephemeral"}))])))
    (when (seq tools)
      (.tools b (JsonValue/from (tool-definitions tools))))
    (when cache-tail
      ;; the conversation's end is a breakpoint too, moving as it grows (the API's
      ;; automatic caching): a loop that appends reads its last step back from the cache
      (.putAdditionalBodyProperty b "cache_control" (JsonValue/from {"type" "ephemeral"})))
    (when (= "default" (get extra-body "fallbacks"))
      (.addBeta b ^String fallback-beta)
      (.fallbacksDefault b))
    (.build b)))

;; ------------------------------------------------------------------- streaming

(defn- opt [^Optional o] (when (.isPresent o) (.get o)))

(defn- content-json
  "A finished message's content blocks as the API's JSON (to send back as they were)."
  [^BetaMessage message]
  (get (json/read-str (.writeValueAsString (ObjectMappers/jsonMapper) (.toParam message))) "content"))

(defn- fail [& msg] (throw (ex-info (apply str msg) {:wiki/error true})))

(defn chat-stream
  "Stream a completion from an Anthropic model, calling `on-delta` with [kind
  payload] as co.fwoar.moldable.models/chat-stream does: \"reasoning\" and \"content\" text as it
  arrives, \"toolcall\" deltas in the OpenAI shape the engine assembles
  ([{\"index\" i \"id\" … \"function\" {\"name\" … \"arguments\" partial-json}}]), and
  \"usage\" once at the end ({\"prompt_tokens\" \"completion_tokens\" \"total_tokens\"},
  cached input included, with what of it was read from the cache and what written to
  it). With `:cache-tail` the conversation's end is a cache breakpoint as well.
  Throws ex-info when the API refuses the request or the model declines to answer."
  [{:keys [api-base api-key] :as opts} on-delta]
  (when (str/blank? api-key)
    (fail "no API key for Anthropic (set the variable the model's key_env names)"))
  (let [acc (BetaMessageAccumulator/create)]
    (try
      (with-open [^StreamResponse stream (-> (client api-base api-key) (.beta) (.messages)
                                             (.createStreaming (request opts)))]
        (doseq [^BetaRawMessageStreamEvent event (iterator-seq (.iterator (.stream stream)))]
          (.accumulate acc event)
          (when-let [^BetaRawContentBlockStartEvent start (opt (.contentBlockStart event))]
            (when-let [tool (opt (.toolUse (.contentBlock start)))]
              (on-delta ["toolcall" [{"index" (.index start) "id" (.id tool)
                                      "function" {"name" (.name tool) "arguments" ""}}]])))
          (when-let [^BetaRawContentBlockDeltaEvent d (opt (.contentBlockDelta event))]
            (let [delta (.delta d)]
              (when-let [t (opt (.text delta))] (on-delta ["content" (.text t)]))
              (when-let [t (opt (.thinking delta))] (on-delta ["reasoning" (.thinking t)]))
              (when-let [j (opt (.inputJson delta))]
                (on-delta ["toolcall" [{"index" (.index d) "function" {"arguments" (.partialJson j)}}]]))))))
      (catch AnthropicServiceException e
        (fail "Anthropic API error " (.statusCode e) ": " (ex-message e))))
    (let [message (.message acc)
          usage   (.usage message)
          n       (fn [^Optional o] (long (or (opt o) 0)))
          read    (n (.cacheReadInputTokens usage))
          written (n (.cacheCreationInputTokens usage))
          input   (+ (.inputTokens usage) read written)
          output  (.outputTokens usage)
          content (content-json message)
          ids     (set (keep #(when (= "tool_use" (get % "type")) (get % "id")) content))]
      (when (seq ids) (remember-turn! ids content))
      (on-delta ["usage" {"prompt_tokens" input "completion_tokens" output "total_tokens" (+ input output)
                          ;; of the input, what was read from the cache (OpenAI's name for it)
                          ;; and what was written to it
                          "prompt_tokens_details" {"cached_tokens" read}
                          "cache_creation_input_tokens" written}])
      (when (= BetaStopReason/REFUSAL (opt (.stopReason message)))
        (fail "the model declined to answer"
              (when-let [details (opt (.stopDetails message))]
                (str (when-let [c (opt (.category details))] (str " (" (.asString c) ")"))
                     (when-let [x (opt (.explanation details))] (str ": " x))))))
      nil)))

;; The provider, registered as any plugin's is.
(models/provider! "anthropic"
  {:doc "Anthropic's Messages API, by the official SDK (api_base https://api.anthropic.com or anthropic+<url>)"
   :api? api?
   ;; a turn's thinking is bound to the conversation it was written in, its list
   ;; of tools included: a request that withdraws or swaps tools mid-conversation
   ;; is refused (400, "bound to a different conversation"). So the loop sends
   ;; the same tools on every step and says in a message what it wants instead.
   :fixed-tools true
   :chat-stream chat-stream})
