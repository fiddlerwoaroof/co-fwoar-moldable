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
  \"usage\". A provider translates both ways.

  Two providers come with the framework, as plugins on its classpath
  (resources/plugins/): `anthropic` (Anthropic's API, by the official Java SDK)
  and `openrouter`. `activate!` loads them for an environment — a map, which an
  entry point read and passed in; nothing here reads the process's own — each
  when the variable that holds its key is there. An application adds its own
  (a local server's, say) as plugins of its own.

  **No request goes to a model the person was not shown and could not change.**
  `catalog` is what a picker offers (Anthropic's Haiku chosen to begin with);
  whatever asks a model shows that choice before it sends anything, and sends
  the model chosen."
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

(def bundled
  "The providers that come with the framework, in the order they are loaded:
  :name (the plugin, resources/plugins/<name>.clj), :env (the variable whose
  presence activates it; none: always) and :claims (does it speak for this
  api-base? — asked of one that is not active, to say so plainly instead of
  sending its model's calls to the default)."
  [{:name "anthropic" :env "ANTHROPIC_API_KEY"
    :claims (fn [b] (boolean (or (str/starts-with? b "anthropic+") (re-find #"^https://api\.anthropic\.com(/|$)" b))))}
   {:name "openrouter" :env "OPENROUTER_API_KEY"
    :claims (fn [b] (str/includes? b "openrouter"))}])

(defonce ^:private secrets (atom {}))

(defn activate!
  "Load the framework's providers for an environment (a map of variable name ->
  value, as an entry point read it): `anthropic` and `openrouter`, each when
  the variable holding its key is set. One whose variable
  is missing is not loaded — and what it registered before is dropped.
  -> [{:name :file :bundled? true, and :inactive why | :error why} ...]."
  [env]
  ;; the keys are kept for the calls `asker` makes; they are never printed or sent anywhere
  ;; but to the provider they belong to
  (reset! secrets (into {} (for [{:keys [name] :as p} bundled
                                 :let [k (str (get env (:env p)))]
                                 :when (and (:env p) (not (str/blank? k)))]
                             [name k])))
  (plugin/load-bundled!
   (map :name bundled)
   (into {} (for [{:keys [name] :as p} bundled
                  :let [env-var (:env p)]
                  :when (and env-var (str/blank? (str (get env env-var))))]
              [name (str env-var " is not set")]))))

(def default-model
  "The model a picker starts on, where its provider is active: Anthropic's Haiku."
  "claude-haiku-5-5")

(defn catalog
  "The models there are to choose from, as a picker is given them:
  {\"default\" id \"models\" [{\"id\" \"label\" \"provider\" \"api_base\" \"model\"} ...]} —
  Anthropic's when its provider is active, Haiku the one chosen to begin with.
  (OpenRouter routes to models the framework does not list: an application
  names those it wants.)"
  []
  (let [ms (when (some #(= "anthropic" (:id %)) (providers))
             (vec (for [[id label] [[default-model "Claude Haiku 5.5"]
                                    ["claude-sonnet-5-5" "Claude Sonnet 5.5"]
                                    ["claude-opus-5-5" "Claude Opus 5.5"]]]
                    {"id" id "label" label "provider" "anthropic"
                     "api_base" "https://api.anthropic.com" "model" id})))]
    {"default" (if (seq ms) default-model "") "models" (or ms [])}))

(defn- idle-for
  "The bundled provider that would speak for this api-base but is not active, or nil."
  [api-base]
  (let [idle (into {} (keep (fn [{:keys [name inactive]}] (when inactive [name inactive]))) (plugin/loaded :bundled))]
    (first (for [{:keys [name claims]} bundled
                 :when (and claims (contains? idle name) (claims (str api-base)))]
             {:name name :why (idle name)}))))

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
  (when-let [{:keys [name why]} (when-not (seq (str (:provider opts))) (idle-for (:api-base opts)))]
    (fail "the " name " provider is not active: " why " in the environment the program was started with"))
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

(defn asker
  "(fn [messages]) -> the reply's text, from the catalogue's model `id`. The
  model is the one the person chose: with none named, or one the catalogue has
  not, this refuses — nothing is asked of a model nobody chose."
  [id]
  (when (str/blank? (str id)) (fail "no model was chosen: choose the model to ask"))
  (let [m (or (first (filter #(= (str id) (get % "id")) (get (catalog) "models")))
              (fail "unknown model '" id "' (there are: "
                    (or (not-empty (str/join ", " (map #(get % "id") (get (catalog) "models")))) "none") ")"))]
    (fn [messages]
      (let [parts (volatile! [])]
        (chat-stream {:api-base (get m "api_base") :provider (get m "provider") :model (get m "model")
                      :api-key (get @secrets (get m "provider")) :messages messages :max-tokens 6000}
                     (fn [[kind payload]] (when (= kind "content") (vswap! parts conj payload))))
        (let [text (str/trim (apply str @parts))]
          (when (str/blank? text) (fail "the model gave no answer"))
          text)))))
