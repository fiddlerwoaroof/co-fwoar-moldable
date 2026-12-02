(ns plugins.local
  "Model provider: an OpenAI-style chat server with nothing particular about it —
  a local llama.cpp, or any other that speaks POST /v1/chat/completions.

  It is the default: a models.json entry that names no provider, and whose
  api_base no other provider claims, is spoken to by this one. A local server
  may leave the model unnamed (it is asked which it serves) and counts tokens
  itself where it has llama.cpp's /tokenize."
  (:require [co.fwoar.moldable.models :as models]
            [co.fwoar.moldable.openai :as openai]))

(models/provider! "local"
  {:doc "an OpenAI-compatible chat server (llama.cpp and the like): the default, where no other provider claims the address"
   :default true
   :chat-stream openai/chat-stream
   :detect-model openai/detect-model
   :count-tokens openai/count-tokens})
