(ns plugins.openrouter
  "Model provider: OpenRouter (https://openrouter.ai/api), a router of many
  vendors' models behind the OpenAI-style chat protocol.

  A models.json entry is OpenRouter's when its api_base is (or it names the
  provider: \"provider\": \"openrouter\"). What differs from a plain server:

  - the (large, stable) system prompt is marked cacheable, for the models behind
    it that honour explicit breakpoints (Anthropic's);
  - usage is asked for in the stream, and reasoning is switched on."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.openai :as openai]))

(defn api?
  "Is this api-base OpenRouter's?"
  [api-base]
  (str/includes? (str api-base) "openrouter"))

(defn- cache-prefix
  "The system message as a cacheable block."
  [messages]
  (let [sys (first messages)]
    (if (and (= "system" (get sys "role")) (string? (get sys "content")))
      (assoc (vec messages) 0 {"role" "system"
                               "content" [{"type" "text" "text" (get sys "content")
                                           "cache_control" {"type" "ephemeral"}}]})
      messages)))

(defn chat-stream [opts on-delta]
  (openai/chat-stream opts on-delta
                      {:messages cache-prefix
                       :payload  (fn [payload] (assoc payload "usage" {"include" true} "reasoning" {"enabled" true}))}))

(models/provider! "openrouter"
  {:doc "OpenRouter (api_base https://openrouter.ai/api): cached system prompt, usage and reasoning in the stream"
   :api? api?
   :chat-stream chat-stream
   :detect-model openai/detect-model})
