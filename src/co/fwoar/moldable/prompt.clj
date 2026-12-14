(ns co.fwoar.moldable.prompt
  "Prompting a model to change a moldable UI. The model does not write the
  document: it is given the document, the component vocabulary, the designer's
  command table and the graph's schema, and answers with designer commands
  (co.fwoar.moldable.ui/edit-commands) — the same ones a palette click or a drag
  issues — which are applied to a copy, checked and drawn as a proposal for the
  person to accept or discard.

  Nothing here speaks to a model or chooses one: `propose` and `explain` are
  given `ask-fn`, (fn [messages]) -> the reply's text, by whoever knows which
  model the person chose (co.fwoar.moldable.models/asker).

  The prompts are data: resources/co/fwoar/moldable/prompt.json, or the
  application's own (the :config option). What the model is told of the graph
  is `schema-text` here — its attributes and kinds, read from the graph itself
  — or the application's (:schema-text, (fn [snapshot]) -> text)."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.ui :as ui]))

(def default-config
  "The framework's prompts (resources/co/fwoar/moldable/prompt.json)."
  (delay (json/read-str (slurp (io/resource "co/fwoar/moldable/prompt.json")))))

(def ^:dynamic *config* "The prompts in use (bound by `propose`); nil: the framework's." nil)

(defn- config [] (or *config* @default-config))

(defn- components-text
  "The components, each with its own props; the props every component takes are
  said once, after them."
  [vocabulary]
  (str/join
   "\n"
   (concat
    (for [{:keys [tag kind doc props presents accepts edits provides]} vocabulary
          :let [props (remove :common props)]]
      (str "- " (name tag) " (" (name kind) (when presents (str ", a view of " (name presents)))
           (when (keyword? accepts) (str ", gathers the arguments of the command " (name accepts)))
           (when (and (map? accepts) (:command accepts))
             (str ", gathers the arguments of the command " (name (:command accepts))
                  (when (:ui accepts) (str " of the document " (name (:ui accepts))))))
           (when (and (map? accepts) (:type accepts)) (str ", is how an argument of the type " (name (:type accepts)) " is asked for in a sheet"))
           (when edits (str ", edits values of the kind " edits)) "): " doc
           (when (seq props)
             (str "\n" (str/join "\n" (for [{:keys [name type required] pdoc :doc} props]
                                        (str "    " (clojure.core/name name) " — " (clojure.core/name type)
                                             (when required ", required") (when pdoc (str ": " pdoc)))))))
           (when (seq provides)
             (str "\n" (str/join "\n" (for [{:keys [relation live] rdoc :doc} provides]
                                        (str "    provides " (name relation) (when live " (live: read in the browser)")
                                             (when rdoc (str " — " rdoc))
                                             "; name the node with `as` and read it with set-data-source")))))))
    [(str "Every component also takes: "
          (str/join "; " (for [[k {:keys [doc]}] (sort-by key ui/common-props)] (str (name k) " — " doc))))])))

(defn- commands-text []
  (str/join "\n" (for [[n {:keys [args doc]}] (sort-by key ui/edit-commands)]
                   (str "- " n " " (str/join ", " (map #(str "<" % ">") args)) " — " doc))))

(defn- app-commands-text
  "The commands every UI inherits, as a model is told of them: what a :command
  prop, a translator or a view's :accepts may name."
  []
  (str/join "\n"
            (for [[n {:keys [doc args sheet]}] (sort-by (comp str key) (ui/app-commands))]
              (str "- " (name n)
                   (when (seq args) (str " " (str/join " " (for [[a t] args] (str (name a) " " (name t))))))
                   " — " doc (when sheet " (asks for its arguments in a sheet: a view that :accepts it is that sheet)")))))

(defn- effects-text []
  (str/join "\n"
            ;; (an effect that takes one of several numbers of arguments: a line for each)
            (for [[eff {:keys [doc arity]}] (sort-by (comp str key) (ui/effect-specs))
                  n (if (set? arity) (sort arity) [(or arity 0)])]
              (str "- [" eff (apply str (for [i (range n)] (str " arg" (inc i)))) "] — " doc))))

(defn schema-text
  "The graph's attributes — each an entity of the graph, with what it is for —
  and how many objects there are of each kind: what a query may be written
  against. Attributes marked sensitive are left out."
  [{:keys [db]}]
  (let [attrs (sort (d/q '[:find ?a ?kind ?doc
                           :where [?s :attr/ident ?a] [(get-else $ ?s :attr/kind "value") ?kind]
                           [(get-else $ ?s :attr/doc "") ?doc] (not [?s :attr/sensitive true])]
                         db))
        ;; what a view may change, and the values such an attribute may hold
        writable (set (d/q '[:find [?a ...] :where [?s :attr/ident ?a] [?s :attr/writable true]] db))
        values   (reduce (fn [m [a v]] (update m a (fnil conj (sorted-set)) (str v))) {}
                         (d/q '[:find ?a ?v :where [?s :attr/ident ?a] [?s :attr/values ?v]] db))]
    (str (str/join "\n" (for [[a kind doc] attrs]
                          (str "- " a (when (= "ref" kind) " (→ entity)")
                               (when (writable a) " (writable: a view may change it with the change command)")
                               (when-let [vs (seq (values a))] (str " (one of: " (str/join ", " vs) ")"))
                               (when (seq doc) (str " — " doc)))))
         "\n\nKinds of thing ([?e :entity/isa \"kind\"]; a kind includes its subkinds) and how many of each: "
         (str/join ", " (for [[t n] (sort-by (comp - second)
                                             (d/q '[:find ?t (count ?e) :where [?e :entity/isa ?t]] db))]
                          (str t " " n))))))

(defn- outline-text [o]
  (letfn [(walk [{:strs [path tag props text children]}]
            (cons (str (json/write-str path) " " tag
                       (when (seq props) (str " " (pr-str (into (sorted-map) props))))
                       (when (seq text) (str " " (pr-str (first text)))))
                  (mapcat walk children)))]
    (str/join "\n" (walk o))))

(def ^:private max-history "How many earlier requests a model is told of." 8)

(defn- history-text
  "The designer's earlier requests in this session, as a model is told of them:
  each request, what became of the answer (accepted, discarded, set aside, could
  not be used…) and the commands it was. `history` is what the client sent — a
  sequence of maps with request, outcome and commands, keyed by strings or
  keywords — and anything else in it is left out."
  [history]
  (let [field (fn [h k] (get h (name k) (get h k)))
        clip  (fn [s n] (if (> (count s) n) (str (subs s 0 n) "…") s))]
    (str/join "\n"
              (for [h (take-last max-history (if (sequential? history) history []))
                    :when (map? h)
                    :let [request (str (or (field h :request) ""))
                          outcome (str (or (field h :outcome) ""))
                          cmds    (field h :commands)]
                    :when (seq request)]
                (str "- " (pr-str (clip request 500)) " → " (if (seq outcome) (clip outcome 300) "no answer")
                     (when (and (sequential? cmds) (seq cmds))
                       (str "\n    " (clip (json/write-str cmds) 1200))))))))

(defn messages
  "The conversation for one request: the system prompt, then everything the model
  may use and the document as it stands."
  [snapshot doc library {:keys [request selected problems history] describe :schema-text}]
  [{"role" "system" "content" (get (config) "system")}
   {"role" "user"
    "content"
    (str/join
     "\n\n"
     (remove nil?
             [(str "## Components\n" (components-text (ui/vocabulary library)))
              (str "## Designer commands\n" (commands-text))
              (str "## Application commands (what a :command prop, a translator or a view's :accepts may name)\n"
                   (app-commands-text))
              (str "## Command effects (for :do in :ui/commands)\n" (effects-text))
              (str "## Graph schema (attributes a query may use)\n" ((or describe schema-text) snapshot))
              (when-let [h (not-empty (history-text history))]
                (str "## Earlier requests in this session (oldest first; the document now already holds what was accepted or taken)\n" h))
              (str "## The document now\n" (pr-str doc))
              (when-let [o (ui/outline doc library)]
                (str "## Its layout, by path\n" (outline-text o)))
              (when (seq selected)
                (str "## Selected in the designer\nThe node at path " (json/write-str selected)
                     " (\"this\", \"it\", \"here\" mean that node)."))
              (when (seq problems)
                (str "## Problems the document has now\n"
                     (str/join "\n" (for [{:keys [path message]} problems]
                                      (str "- " (str/join " " (map pr-str path)) " — " message)))))
              (str "## Request\n" request)
              "Answer with the JSON array of commands now."]))}])

(defn lenient-json
  "A model's JSON with what models commonly break mended, from its first `[`:
  a comma before a closing bracket (or at the end) dropped, a bare nil made null, and brackets
  (and a string) left open at the end closed. -> the mended text, or nil when
  there is nothing to mend. Only ever a second reading: what it gives is parsed
  and applied like any answer."
  [text]
  (when-let [start (str/index-of (str text) "[")]
    (let [t (subs (str text) start) n (count t) sb (StringBuilder.)]
      (loop [i 0 in-str? false esc? false stack []]
        (if (>= i n)
          (do (when in-str? (.append sb \"))
              (doseq [c (rseq stack)] (.append sb (if (= c \[) \] \})))
              (let [out (str sb)] (when (not= out t) out)))
          (let [c (.charAt t i)]
            (cond
              in-str? (do (.append sb c)
                          (recur (inc i) (not (and (= c \") (not esc?))) (and (= c \\) (not esc?)) stack))
              (= c \") (do (.append sb c) (recur (inc i) true false stack))
              (or (= c \[) (= c \{)) (do (.append sb c) (recur (inc i) false false (conj stack c)))
              (or (= c \]) (= c \})) (if (seq stack)
                                       (do (.append sb c) (recur (inc i) false false (pop stack)))
                                       (recur n false false stack)) ; past the last value: stop
              (= c \,) (let [j (loop [j (inc i)] (if (and (< j n) (Character/isWhitespace (.charAt t j))) (recur (inc j)) j))]
                         (when-not (or (>= j n) (#{\] \}} (.charAt t j))) (.append sb c))
                         (recur (inc i) false false stack))
              (and (str/starts-with? (subs t i) "nil")
                   (not (and (pos? i) (Character/isLetterOrDigit (.charAt t (dec i)))))
                   (not (and (< (+ i 3) n) (Character/isLetterOrDigit (.charAt t (+ i 3))))))
              (do (.append sb "null") (recur (+ i 3) false false stack))
              :else (do (.append sb c) (recur (inc i) false false stack)))))))))

(declare parse-commands*)

(defn parse-commands
  "The commands in a model's reply: a JSON array of command arrays, or — as
  models also answer — one command array after another, with or without a code
  fence or prose around them. JSON that cannot be read is read again mended
  (`lenient-json`). Throws ex-info when there is none."
  [reply]
  (try (parse-commands* reply)
       (catch clojure.lang.ExceptionInfo e
         (if-let [mended (lenient-json (str/replace (str reply) #"```(?:json)?" ""))]
           (try (parse-commands* mended) (catch clojure.lang.ExceptionInfo _ (throw e)))
           (throw e)))))

(defn- parse-commands*
  [reply]
  (let [text (str/replace (str reply) #"```(?:json)?" "")
        rdr  (java.io.PushbackReader. (java.io.StringReader. text) 64)
        command? #(and (vector? %) (string? (first %)))
        values (loop [out []]
                 (let [c (.read rdr)]
                   (cond
                     (neg? c) out
                     (= (char c) \[) (do (.unread rdr c)
                                         (recur (conj out (try (json/read rdr)
                                                               (catch Exception e
                                                                 (throw (ex-info (str "the answer is not valid JSON: " (ex-message e))
                                                                                 {:moldable/error true})))))))
                     :else (recur out))))
        commands (vec (mapcat (fn [v] (cond (command? v) [v]
                                            (and (vector? v) (every? command? v)) v
                                            :else []))
                              values))]
    (when (and (empty? commands) (not (some #(= [] %) values)))
      (throw (ex-info "no JSON array of commands in the answer" {:moldable/error true})))
    commands))

(defn- try-apply
  "The commands applied in order -> [doc nil], or [nil why] at the first that cannot."
  [doc library commands]
  (try [(reduce #(ui/edit %1 library %2) doc commands) nil]
       (catch clojure.lang.ExceptionInfo e [nil (ex-message e)])))

(def ^:private max-looks "How many times a model may look at the data before answering." 3)

(def ^:private max-repairs
  "How many times an answer that cannot be used — not JSON, a command that does
  not apply, a result that does not hold up — goes back to the model, told why." 2)

(defn- look-ups
  "The queries a reply asks to have run: [\"query\", \"[:find …]\"] entries."
  [commands]
  (vec (for [[cmd q] commands :when (and (= "query" cmd) (string? q))] q)))

(defn- converse
  "Ask, and while the model answers with look-ups (and `look` can run them, and
  it has looks left) run them (noting each in the atom `looked`), show it what
  they found and ask again -> [reply messages-so-far]. `look` is (fn [datalog]) -> text: the caller's, which runs a
  query with the reader's authority and prints a few rows."
  [ask-fn look looked msgs]
  (loop [msgs msgs left max-looks checked? false]
    (let [reply    (ask-fn msgs)
          commands (try (parse-commands reply) (catch Exception _ []))
          queries  (look-ups commands)
          ;; a model that did not look is shown, once, what the queries it proposes
          ;; find (those that need no input): it cannot have known, and a small
          ;; model will not ask
          ;; (whatever it looked at before: the queries it now proposes are others)
          proposed (when (and look (empty? queries) (not checked?))
                     (vec (for [[cmd _ query inputs] commands
                                :when (and (= "set-source" cmd) (string? query) (str/blank? (str inputs))
                                           (not (some #{query} @looked)))]
                            query)))]
      (cond
        (seq proposed)
        (do (swap! looked into proposed)
            (recur (conj msgs
                         {"role" "assistant" "content" reply}
                         {"role" "user"
                          "content" (str (str/join "\n\n" (for [q proposed] (str "## " q "\n" (look q))))
                                         "\n\n" (get (config) "checked"))})
                   left true))

        (and look (seq queries) (pos? left))
        (recur (do (swap! looked into queries)
                   (conj msgs
                     {"role" "assistant" "content" reply}
                     {"role" "user"
                      "content" (str (str/join "\n\n" (for [q queries] (str "## " q "\n" (look q))))
                                     "\n\n" (str/replace (get (config) "looked") "{left}" (str (dec left))))}))
               (dec left) checked?)

        :else [reply msgs]))))

(defn propose
  "Ask a model for the commands that carry out `request` on a document ->
  {:commands [...] :doc (the document with them applied) :reply (the model's
  text) :error (when its answer could not be read or applied, or — `verify`
  given — the result does not hold up, after one chance to correct it)}.
  `verify` is (fn [doc]) -> what is wrong with a resulting document, or nil
  (the caller's: it draws the document and reports a query that fails).
  `advise` is (fn [doc]) -> what looks amiss in a document that is nonetheless
  usable — a query that finds nothing, a graph given no entities — or nil: the
  model is told once and may correct it; what is still amiss in what it then
  answers is returned as :advice, for the reader. `look`
  is (fn [datalog]) -> what a query finds, as text: with it the model may ask to
  see data before it answers (up to `max-looks` rounds of [\"query\", …]).
  `ask-fn` takes the messages and returns the reply: the caller's, for the model
  the person chose. opts also: :config (the prompts, in place of the
  framework's) and :schema-text."
  [snapshot doc library {:keys [verify advise look] :as opts} ask-fn]
  (binding [*config* (or (:config opts) *config*)]
    (let [attempt (fn [reply]
                    (try (let [commands (vec (remove #(= "query" (first %)) (parse-commands reply)))
                               [after why] (try-apply doc library commands)]
                           (if-let [why (or why (when (and verify (seq commands)) (verify after)))]
                             {:commands commands :error why}
                             {:commands commands :doc after}))
                         (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))
          ;; the model may look at the data first (`look`): its queries are run and
          ;; shown to it, and only then does it answer with commands
          looked (atom [])
          [reply msgs] (converse ask-fn look looked (messages snapshot doc library opts))
          first-try (attempt reply)]
      (if-not (:error first-try)
        (let [amiss (when (and advise (:doc first-try) (seq (:commands first-try))) (advise (:doc first-try)))]
          (if-not amiss
            (assoc first-try :reply reply :looked @looked)
            ;; usable, but something in it shows nothing: the model is told, and may look
            ;; again and correct it; a correction that cannot be used leaves the first
            (let [[reply2 _] (converse ask-fn look looked
                                       (conj msgs
                                             {"role" "assistant" "content" reply}
                                             {"role" "user" "content" (str/replace (get (config) "advise") "{error}" amiss)}))
                  second-try (attempt reply2)
                  kept       (if (or (:error second-try) (empty? (:commands second-try))) first-try second-try)]
              (assoc kept :reply (if (= kept second-try) reply2 reply) :advised true :looked @looked
                     :advice (advise (:doc kept))))))
        ;; a few chances to correct it, each told what went wrong
        (loop [msgs msgs reply reply result first-try n 0]
          (if (or (not (:error result)) (>= n max-repairs))
            (assoc result :reply reply :retried true :repairs n :looked @looked)
            (let [msgs (conj msgs
                             {"role" "assistant" "content" reply}
                             {"role" "user" "content" (str/replace (get (config) "repair") "{error}" (:error result))})
                  reply (ask-fn msgs)]
              (recur msgs reply (attempt reply) (inc n)))))))))

;; ----------------------------------------------------------------- explaining

(defonce ^{:doc "Explanations already given: [model query inputs] -> text."} explained (atom {}))

(defn explain
  "A model's plain account of what a Datalog query finds, for a reader who does
  not read Datalog -> the text. Given the attributes the query uses with what
  each is for (`attr-doc`: (fn [\":ns/name\"]) -> its doc, nil for one the
  schema has not), and its inputs. Asked once per query and model (`model` is
  the name it is remembered under). opts: :config."
  [query inputs model ask-fn {:keys [attr-doc] :as opts}]
  (let [k [model query inputs]]
    (or (@explained k)
        (let [used (for [attr (distinct (re-seq #":[a-z-]+/[a-z-]+" query))
                         :let [doc (when attr-doc (attr-doc attr))]
                         :when (some? doc)]
                     (str "- " attr " — " doc))
              msgs [{"role" "system" "content" (get (or (:config opts) (config)) "explain")}
                    {"role" "user"
                     "content" (str "## Attributes it uses\n" (if (seq used) (str/join "\n" used) "(none from the schema)")
                                    (when (seq inputs) (str "\n\n## Its inputs now\n" inputs))
                                    "\n\n## The query\n" query)}]
              text (str/trim (ask-fn msgs))]
          (when (seq text) (swap! explained assoc k text))
          text))))
