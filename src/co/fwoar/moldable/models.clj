(ns co.fwoar.moldable.models
  "Model providers: who speaks to a language model.

  The framework speaks to none itself. A *provider* is registered — by a plugin
  (co.fwoar.moldable.plugin), as any is — and a call names what it wants:

    (provider! \"local\" {:doc \"…\"
                        :api?        (fn [api-base]) -> does it speak for this address?
                        :default     true: it speaks where no provider claims the address
                        :chat-stream (fn [opts on-delta]) streams a completion
                        :detect-model (fn [api-base api-key]) -> a model's id   (optional)
                        :count-tokens (fn [api-base api-key text]) -> a count    (optional)
                        :fixed-tools true: its conversations may not change their tools})

  `chat-stream`'s options are :api-base :model :api-key :messages (OpenAI-shaped:
  role and content, assistant turns carrying tool_calls, one role \"tool\" message
  per result) :temperature :max-tokens :tools :extra-body :tool-choice; it calls
  `on-delta` with [kind payload] for kind in \"reasoning\" \"content\" \"toolcall\"
  \"usage\". A provider translates both ways."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.plugin :as plugin]))

(defn- fail [& msg] (throw (ex-info (apply str msg) {:wiki/error true})))

(defn provider!
  "Register a model provider under `id` (see the namespace docstring)."
  [id {:keys [chat-stream] :as spec}]
  (when-not (and (string? id) (seq id)) (fail "a provider needs an id"))
  (when-not (ifn? chat-stream) (fail "the provider " id " has no :chat-stream function"))
  (plugin/register! :provider id spec "provider"))

(defn providers "Every provider, in registration order." [] (plugin/registered :provider))

(defn provider-for
  "The provider that speaks for a model: the one its options name (:provider),
  else the last registered whose :api? accepts the api-base — so a later
  plugin's claim on an address is asked first — else the last registered
  :default. nil when there is none. An unknown name is an error, not a silent
  fallback."
  [{:keys [provider api-base]}]
  (let [ps (providers)]
    (if (seq (str provider))
      (or (first (filter #(= (str provider) (:id %)) ps))
          (fail "unknown model provider '" provider "' (known: " (str/join ", " (map :id ps)) ")"))
      (or (first (filter (fn [{:keys [api?]}] (and api? (api? api-base))) (reverse ps)))
          (first (filter :default (reverse ps)))))))

(defn chat-stream
  "Stream a chat completion from whichever provider speaks for the model."
  [opts on-delta]
  (if-let [p (provider-for opts)]
    ((:chat-stream p) opts on-delta)
    (fail "no model provider speaks for " (or (not-empty (str (:api-base opts))) "a model with no api_base")
          " (providers: " (or (not-empty (str/join ", " (map :id (providers)))) "none — is a provider plugin loaded?") ")")))

(defn detect-model
  "A model's id where the options give none: the provider's guess, else a
  harmless placeholder."
  ([api-base api-key] (detect-model api-base api-key nil))
  ([api-base api-key provider]
   (or (when-let [f (:detect-model (provider-for {:api-base api-base :provider provider}))]
         (f api-base api-key))
       "local-model")))

(defn count-tokens
  "How many tokens a text is to a model: the provider's count, else a quarter of
  its characters."
  ([api-base api-key s] (count-tokens api-base api-key s nil))
  ([api-base api-key s provider]
   (or (when-let [f (:count-tokens (provider-for {:api-base api-base :provider provider}))]
         (f api-base api-key s))
       (max 1 (quot (.codePointCount ^String s 0 (count s)) 4)))))

(defn chat-once
  "Collect a single completion's text (no tools)."
  ([api-base model api-key messages] (chat-once api-base model api-key messages nil))
  ([api-base model api-key messages {:keys [temperature max-tokens provider] :or {temperature 0.2 max-tokens 1500}}]
   (let [parts (volatile! [])]
     (chat-stream {:api-base api-base :model (or model (detect-model api-base api-key provider)) :api-key api-key
                   :provider provider
                   :messages messages :temperature temperature :max-tokens max-tokens}
                  (fn [[kind payload]] (when (= kind "content") (vswap! parts conj payload))))
     (str/trim (apply str @parts)))))
