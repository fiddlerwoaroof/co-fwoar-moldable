(ns co.fwoar.moldable.designer
  "The designer — /ui/<name>?design=1 (the wiki page moldable-ui).

  A working copy of a UI document is edited here and nowhere written until
  Save. The designer never rewrites the document itself: every action — a
  palette click, an inspector field, the outline's arrows, the EDN pane — is a
  *command* (`[\"set-prop\" path prop value]`, `[\"add-node\" …]`; the table is
  wiki.ui/edit-commands) posted with the current text to POST /api/ui-draft,
  which applies it, checks the result and draws it, each node of the layout
  boxed with its path. So there is one way a document changes, the server is the
  one place that gives a document its meaning, and undo is the list of texts.

  A prompt is one more way of issuing commands: POST /api/ui-prompt has a model
  answer a request with commands, which come back applied to a copy and drawn —
  a proposal, shown on the canvas with the commands listed, to accept (one undo
  step) or discard.

  Design mode: a click on the canvas selects the node it is in. \"Try it\" hands
  the canvas to the ordinary interaction (co.fwoar.moldable.client) on the draft."
  (:require [cljs.reader :as edn]
            [clojure.string :as str]
            [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.grid]
            [co.fwoar.moldable.route :as route]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc enc]]
            [co.fwoar.moldable.interact :as interact]))

(defonce ^{:doc "The working copy: :name, :source (its text now) and :saved (as
  last saved), :draft (the server's last answer: html, problems, outline,
  sources, slots, keys, table, state), :vocab (the components), :selected (a
  path or nil), :undo / :redo (texts), :pane, :source-name, :trying?, :can-save?,
  :models (the model picker's), :asking? and :proposal (a model's answer: the
  draft with its commands applied, plus \"commands\" and \"model\"), :given (the state
  the working copy is drawn in that the document does not hold: the object an
  existing view was opened on), :canvas (how the canvas was last drawn: :design
  or :try), and — opened over the UI it was reached from — :box (the element it
  is in) and :back (that UI's address, which closing returns to)."}
  ud
  (atom {}))

(defn- view-tag
  "The composite a name of the form view:<tag> stands for, or nil. Under that
  name a component is designed as a document (wiki.ui/view->doc): its props are
  slots holding an example, and saving writes ui/components/<tag>.edn."
  [name]
  (second (re-matches #"view:([A-Za-z0-9_-]+)" (str name))))

(defn- skeleton
  "The text a new UI starts from. A new view starts on the object in hand (the
  address's ?object=, of the type ?presents=): one source, everything said of it."
  [name params]
  (if-let [tag (view-tag name)]
    (let [{:strs [object presents]} params]
      (str "{:ui/title " (pr-str tag) "\n"
           " :ui/view {" (when-not (str/blank? presents) (str ":presents " (keyword presents))) "}\n"
           " :ui/state {:object " (if (str/blank? object) "nil" (pr-str object)) "}\n"
           " :ui/sources {:facts {:query [:find ?attribute ?value :in $ ?x :where [?x ?attribute ?value]]\n"
           "                      :inputs [[:state :object]]}}\n"
           " :ui/layout [:stack [:table {:source :facts :title \"Everything said of it\"}]]}\n"))
    (str "{:ui/title " (pr-str name) "\n"
         " :ui/sources {}\n"
         " :ui/layout [:stack [:text \"A new screen. Add a source on the right (a query that finds what to show) — or ask for what you want in the box above. Click a component on the left to place it, and Save. The Guide has ideas.\"]]}\n")))

(declare draw! apply!)

;; --------------------------------------------------------------------- reading

(defn- node-at
  "The outline node at a path."
  ([path] (node-at path (get-in @ud [:draft "outline"])))
  ([path node]
   (cond
     (nil? node)   nil
     (empty? path) node
     :else (recur (rest path)
                  (first (filter #(= (first path) (peek (get % "path"))) (get node "children")))))))

(defn- path-key [path] (str/join "," path))
(defn- read-path [s] (if (str/blank? s) [] (mapv js/Number (str/split s #","))))
(defn- spec-of [tag] (first (filter #(= (str ":" tag) (get % "tag")) (:vocab @ud))))
(defn- bare [s] (str/replace (str s) #"^:" ""))

(defn- here?
  "Is the designer still what is shown? (An answer that arrives after it has
  gone is dropped.)"
  []
  (boolean (and (get (dom/current) "design") (dom/mount ".ud"))))

(defn- status! [text bad?]
  (when-let [el ($ "#ud-status")]
    (dom/text! el text)
    (dom/class! el "ud-bad" bad?)))

;; --------------------------------------------------------------------- drawing

(defn- side-key [side] (str "moldable.designer." side))

(defn- side!
  "Show or fold away a side of the designer (\"left\": the outline and the
  components; \"right\": the selected component, the sources, the state) —
  `shown?` nil turns it over. It is remembered, here, for the next time."
  [side shown?]
  (when-let [el (dom/mount ".ud")]
    (let [off    (str "ud-no-" side)
          shown? (if (nil? shown?) (dom/matches? el (str "." off)) shown?)]
      (dom/class! el off (not shown?))
      (some-> ($ (str "[data-side=\"" side "\"]")) (.setAttribute "aria-pressed" (str (boolean shown?))))
      (try (.setItem js/localStorage (side-key side) (if shown? "1" "0")) (catch :default _ nil)))))

(defn- side-shown?
  "Whether a side starts shown: as it was left, else where the window has room
  for it beside the canvas."
  [side]
  (let [kept (try (.getItem js/localStorage (side-key side)) (catch :default _ nil))]
    (case kept
      "1" true
      "0" false
      (>= (.-innerWidth js/window) 1000))))

(defn- draw-outline! []
  (let [selected (:selected @ud)
        row (fn row [n]
              (let [{:strs [path tag props text children]} n
                    hint (or (get props "title") (get props "source") (get props "slot") (first text) "")]
                (str "<li><div class=\"ud-row" (when (= selected path) " ud-selected") "\" data-select=\"" (path-key path) "\""
                     (when (seq path) " draggable=\"true\"") ">"
                     "<code>" (esc tag) "</code> <span>" (esc (subs (str hint) 0 (min 40 (count (str hint))))) "</span></div>"
                     (when (seq children) (str "<ul>" (str/join (map row children)) "</ul>"))
                     "</li>")))]
    (dom/html! ($ "#ud-outline")
               (if-let [o (get-in @ud [:draft "outline"])]
                 (str "<ul class=\"ud-tree\">" (row o) "</ul>")
                 "<p class=\"g-empty\">no layout</p>"))))

(def ^:private kinds-open
  "The kinds of component the palette shows opened: what a document is mostly made of."
  #{"container" "view" "text" "control"})

(defn- draw-palette!
  "The components there are, by kind, each kind folding. Drawn once: what there is
  does not change while designing, and a kind opened stays open. A view of a type
  is not listed: it is what an :object-view shows (its :view)."
  []
  (when-let [el ($ "#ud-palette")]
    (when-not (.-firstElementChild el)
      (dom/html!
       el
       (str/join
        (for [kind ["container" "view" "text" "control" "island" "behaviour" "composite"]
              :let [cs (filter #(and (= (str ":" kind) (get % "kind")) (not (get % "presents"))) (:vocab @ud))]
              :when (seq cs)]
          (str "<details class=\"ud-kinds\"" (when (kinds-open kind) " open") ">"
               "<summary class=\"ud-kind mono\">" kind " <span>" (count cs) "</span></summary>"
               (str/join (for [{:strs [tag doc]} cs]
                           (str "<button class=\"ud-comp\" draggable=\"true\" data-add=\"" (esc (bare tag)) "\" title=\"" (esc (or doc "")) "\">"
                                (esc (bare tag)) "</button>")))
               "</details>")))))))

(declare held-type fits? type-names)

(defn- field
  "One published prop as a form field: a menu of the sources or slots there are,
  a number, text, or EDN for the rest."
  [{:strs [name type required doc] kind "is"} value sources slots props]
  (let [n     (bare name)
        id    (str "ud-prop-" n)
        label (str "<label for=\"" id "\"><code>" (esc n) "</code>" (when required " *")
                   " <span class=\"ud-doc\">" (esc (or doc "")) "</span></label>")
        menu  (fn [xs]
                (str "<select id=\"" id "\" data-prop=\"" n "\"><option value=\"\">—</option>"
                     (str/join (for [x xs]
                                 (str "<option value=\"" (esc x) "\"" (when (= (str ":" x) value) " selected") ">"
                                      (esc x) "</option>")))
                     "</select>"))]
    (str label
         (cond
           ;; a property that says what kind of value it holds is edited by the view
           ;; registered for that kind (a composite that :edits it), where there is one:
           ;; its place is drawn here and the view put in it (`draw-editors!`)
           (and kind (some #(= kind (get % "edits")) (:vocab @ud)))
           (str "<div class=\"ud-editor\" data-editor-prop=\"" n "\" data-kind=\"" (esc kind) "\" data-value=\"" (esc (or value "")) "\">"
                "<span class=\"ud-doc\">…</span></div>")
           ;; a view of an object's type, by its component's name: the views there are
           ;; (those that fit what the node's object is said to be — the type of the
           ;; slot it is read from — where that is said; the one already named stays)
           (= kind "view")
           (let [holds (held-type (get props "object"))]
             (str "<select id=\"" id "\" data-prop=\"" n "\"><option value=\"\">— the first of its type's —</option>"
                  (str/join (for [{:strs [tag presents]} (:vocab @ud) :when presents
                                  :let [x (bare tag)]
                                  :when (or (nil? holds) (= x (bare value)) (fits? (bare presents) holds))]
                              (str "<option value=\"" (esc x) "\"" (when (= x (bare value)) " selected") ">"
                                   (esc x) " · " (esc (bare presents)) "</option>")))
                  "</select>"
                  (when holds
                    (str "<span class=\"ud-doc\">views of " (esc holds) ", the type of its slot</span>"))))
           :else
           (case type
           ":source" (menu sources)
           ":slot"   (menu slots)
           (str "<input id=\"" id "\" data-prop=\"" n "\" type=\"" (if (= type ":number") "number" "text") "\""
                " value=\"" (esc (or value "")) "\" placeholder=\"" (if (#{":string" ":number"} type) "" "EDN") "\" />"))))))

(defn- held-type
  "The type of what a node's object is, where the document says: the object is
  `[:state slot]` (as its EDN text) and the slot says what it holds."
  [object]
  (let [v (try (edn/read-string (str object)) (catch :default _ nil))]
    (when (and (vector? v) (= :state (first v)) (keyword? (second v)))
      ;; (a slot that holds a sequence — "[entity]" — holds no one object)
      (let [t (get-in @ud [:draft "slot-types" (name (second v))])]
        (when-not (and t (str/starts-with? t "[")) t)))))

(defn- fits?
  "May a view that presents one type show an object of another? Where one is the
  other or among its supertypes (co.fwoar.moldable.ui/types-fit?), by the draft's
  table of types."
  [presents holds]
  (let [table (get-in @ud [:draft "table"])
        chain (fn [t] (interact/ancestors-of table t))]
    (boolean (or (some #{holds} (chain presents)) (some #{presents} (chain holds))))))

(defn- type-names
  "Every presentation type the draft's table knows, by name."
  []
  (let [types (get-in @ud [:draft "table" "types"])]
    (sort (distinct (concat (keys types) (mapcat val types))))))

(defn- draw-editors!
  "Put, in each place the Component pane left for one, the view that edits that
  kind of value, drawn by the server with the value as it stands. The value it
  holds is read from its live source when it changes (`on-change`)."
  []
  (doseq [box ($$ js/document "#ud-pane .ud-editor")]
    (-> (dom/fetch-json (str (dom/api "ui-editor?") (dom/query-string {:kind (dom/data box "kind") :value (dom/data box "value")})))
        (.then (fn [out]
                 (when (.-isConnected box)
                   (.setAttribute box "data-live-value" (get out "value"))
                   ;; changed where it differs: the field being typed in keeps the focus
                   (dom/draw! box (get out "html")))))
        (.catch (fn [e] (dom/html! box (str "<span class=\"g-err mono\">" (esc (.-message e)) "</span>")))))))

(defn- run-source!
  "Run the query in the Sources pane as a table (only one with no inputs: one fed
  from the state has nothing to run on here)."
  []
  (let [out ($ "#ud-src-out")
        q   (some-> ($ "#ud-src-query") .-value str/trim)]
    (when (and out (seq q))
      (if (seq (str/trim (.-value ($ "#ud-src-inputs"))))
        (dom/html! out "<p class=\"ud-doc\">Fed by inputs: try it on the canvas.</p>")
        (do (dom/html! out "<span class=\"mono g-status\">querying…</span>")
            (-> (dom/render-into! out q "table")
                (.catch (fn [e] (dom/html! out (str "<span class=\"g-err mono\">" (esc (.-message e)) "</span>"))))))))))

;; ------------------------------------------------------------------ digging
;;
;; From an object in hand toward a query. The Dig pane shows what the graph says
;; of one entity — its attributes with a few values, and what points at it —
;; and following a reference shows the same of what it leads to, the attributes
;; followed kept as a path. Any attribute along the way can be made a source:
;; the query is written from the path (co.fwoar.moldable.interact/path-query), starting
;; either from the object a slot holds or from everything of its type. It is
;; one more way of issuing set-source.

(declare draw-pane!)

(defn- slot-refs
  "The slots that hold something, as [slot text]: a slot's value read from its EDN."
  []
  (for [[slot text] (get-in @ud [:draft "slots"])
        ;; the object the designer was opened on, where the document holds another
        :let [v (or (get-in @ud [:given slot])
                    (try (edn/read-string text) (catch :default _ nil)))]
        :when (string? v)]
    [slot v]))

(defn- dig!
  "Show the entity called `ref` in the Dig pane; `steps` is how it was reached
  from the root (empty: it is the root)."
  [ref steps]
  (swap! ud update :dig merge {:loading ref})
  (-> (dom/post-json (dom/api "ui-attributes") {:ref ref})
      (.then (fn [data]
               (swap! ud update :dig
                      (fn [dig]
                        (cond-> (assoc dig :data data :steps steps :loading nil :error nil)
                          (empty? steps) (assoc :root ref :root-type (get data "type") :root-title (get data "title")))))
               (draw-pane!)))
      (.catch (fn [e]
                (swap! ud update :dig assoc :error (.-message e) :loading nil)
                (draw-pane!)))))

(defn- dig-html []
  (let [{:keys [root root-type root-title steps data error]} (:dig @ud)
        rooted   (first (for [[slot v] (slot-refs) :when (= v root)] slot))
        value    (fn [attr dir v]
                   (if (map? v)
                     (str "<button class=\"ud-dig-go\" data-dig-go=\"" (esc (get v "ref")) "\" data-dig-attr=\"" (esc attr)
                          "\" data-dig-dir=\"" dir "\" title=\"dig into " (esc (get v "ref")) "\">" (esc (get v "title")) "</button>")
                     (str "<span class=\"ud-dig-value\">" (esc (str v)) "</span>")))
        row      (fn [dir {:strs [attr doc count values]}]
                   (str "<tr><td><code title=\"" (esc doc) "\">" (esc attr) "</code>"
                        (when (> count (clojure.core/count values)) (str " <span class=\"ud-doc\">" count "</span>"))
                        "</td><td>" (str/join " " (map #(value attr dir %) values)) "</td><td class=\"ud-dig-make\">"
                        (when rooted
                          (str "<button data-dig-source=\"slot\" data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                               "\" title=\"a source for the " (esc rooted) " this UI holds\">＋ this</button>"))
                        (when root-type
                          (str "<button data-dig-source=\"type\" data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                               "\" title=\"a source over every " (esc root-type) "\">＋ every " (esc root-type) "</button>"))
                        "</td></tr>"))]
    (str "<p class=\"ud-doc\">Dig from an object to what is worth showing: follow a reference to see what it leads to; "
         "<strong>＋</strong> makes the path to an attribute a source.</p>"
         "<div class=\"ud-slot\"><input id=\"ud-dig-ref\" list=\"ud-dig-refs\" spellcheck=\"false\" placeholder=\"the id of an object, as its address has it\" value=\""
         (esc (or root "")) "\" /><datalist id=\"ud-dig-refs\">"
         (str/join (for [[slot v] (slot-refs)] (str "<option value=\"" (esc v) "\">" (esc slot) "</option>")))
         "</datalist><button data-dig-root>look</button></div>"
         (when error (str "<p class=\"g-err mono\">" (esc error) "</p>"))
         (when data
           (str "<div class=\"ud-dig-path mono\">"
                "<button data-dig-back=\"0\">" (esc (or root-title root)) "</button>"
                (str/join (map-indexed (fn [i {:strs [attr dir title]}]
                                         (str " " (if (= dir "in") "←" "→") " <code>" (esc attr) "</code> "
                                              "<button data-dig-back=\"" (inc i) "\">" (esc title) "</button>"))
                                       steps))
                "</div>"
                "<p class=\"ud-doc\">" (esc (str/join " · " (get data "types")))
                (when-not rooted " — no slot of this UI holds the starting object, so a source can only be over every one of its type")
                "</p>"
                "<h4>Says of it</h4><table class=\"ud-dig\"><tbody>" (str/join (map #(row "out" %) (get data "out"))) "</tbody></table>"
                (when (seq (get data "in"))
                  (str "<h4>Points at it</h4><table class=\"ud-dig\"><tbody>" (str/join (map #(row "in" %) (get data "in"))) "</tbody></table>")))))))

(defn- dig-source!
  "Make the path to an attribute a source: from the slot that holds the root
  (`from` \"slot\") or over every entity of the root's type."
  [attr dir from]
  (let [{:keys [root root-type steps]} (:dig @ud)
        rooted (first (for [[slot v] (slot-refs) :when (= v root)] slot))
        {:keys [name query inputs]}
        (interact/path-query {:steps (conj (mapv #(select-keys % ["attr" "dir"]) steps) {"attr" attr "dir" dir})
                              :slot  (when (= from "slot") rooted)
                              :type  root-type})
        taken  (set (map #(get % "name") (get-in @ud [:draft "sources"])))
        name   (first (remove taken (cons name (map #(str name "-" %) (iterate inc 2)))))]
    (-> (apply! [["set-source" name query inputs]])
        (.then (fn [ok?]
                 (when ok?
                   (swap! ud assoc :source-name name)
                   (status! (str "added the source " name ": place a component and give it this source") false)))))))

(defn- pane!
  "Draw the pane: changed where it differs from what it showed, so a field being
  typed in keeps the focus; the place of a property's editor is that editor's."
  [el html]
  (dom/draw! el html {:keep ".ud-editor"}))

(defn- draw-pane! []
  (let [{:keys [pane draft selected source-name source]} @ud
        {:strs [problems sources slots keys]} draft
        source-names (map #(get % "name") sources)
        slot-names   (clojure.core/keys slots)
        el ($ "#ud-pane")]
    (doseq [b ($$ js/document ".ud-tabs button")]
      (dom/class! b "active" (= pane (dom/data b "pane"))))
    (case pane
      "node"
      (if-let [n (and selected (node-at selected))]
        (let [{:strs [tag kind path props text]} n
              spec  (spec-of tag)
              root? (empty? path)]
          (pane!
           el
           (str "<h4><code>" (esc tag) "</code> <span class=\"mono ud-doc\">" (esc kind) "</span></h4>"
                "<p class=\"ud-doc\">" (esc (or (get spec "doc") "")) "</p>"
                (when (= kind "text")
                  (str "<label for=\"ud-text\">text <span class=\"ud-doc\">one string per line</span></label>"
                       "<textarea id=\"ud-text\" rows=\"4\">" (esc (str/join "\n" text)) "</textarea>"))
                (str/join (for [p (remove #(get % "common") (get spec "props"))]
                            (field p (get props (bare (get p "name"))) source-names slot-names props)))
                ;; what every component takes: out of the way until wanted, open where set
                (let [common (filter #(get % "common") (get spec "props"))]
                  (when (seq common)
                    (str "<details class=\"ud-common\"" (when (some #(get props (bare (get % "name"))) common) " open") ">"
                         "<summary>id and class</summary>"
                         (str/join (for [p common]
                                     (field p (get props (bare (get p "name"))) source-names slot-names props)))
                         "</details>")))
                "<div class=\"ud-actions\">"
                "<button data-move=\"-1\"" (when root? " disabled") " title=\"Move earlier\">↑</button>"
                "<button data-move=\"1\"" (when root? " disabled") " title=\"Move later\">↓</button>"
                "<button data-out" (when (< (count path) 2) " disabled") " title=\"Move out of its container\">⇤</button>"
                "<button data-wrap=\"row\" title=\"Put it in a row\">in row</button>"
                "<button data-wrap=\"stack\" title=\"Put it in a stack\">in stack</button>"
                "<button data-wrap=\"section\" title=\"Put it in a section\">in section</button>"
                "<button data-remove" (when root? " disabled") " class=\"ud-danger\">remove</button>"
                "</div>")))
        (pane!
         el
         (str "<p class=\"g-empty\">Click a component on the canvas or in the outline. A palette click adds one.</p>"
              (when (seq problems)
                (str "<h4>Problems</h4><ul class=\"ud-problems\">"
                     (str/join (for [{:strs [path message]} problems]
                                 (str "<li><code>" (esc (str/join " " path)) "</code> — " (esc message) "</li>")))
                     "</ul>")))))

      "sources"
      (let [cur (first (filter #(= source-name (get % "name")) sources))]
        (pane!
         el
         (str "<div class=\"ud-list\">"
              (str/join (for [{:strs [name]} sources]
                          (str "<button data-source=\"" (esc name) "\"" (when (= name source-name) " class=\"active\"") ">"
                               (esc name) "</button>")))
              "<button data-source=\"\">＋ new</button></div>"
              "<label for=\"ud-src-name\">name</label>"
              "<input id=\"ud-src-name\" value=\"" (esc (or (get cur "name") "")) "\"" (when cur " readonly") " placeholder=\"works\" />"
              "<label for=\"ud-src-query\">query <span class=\"ud-doc\">Datalog</span></label>"
              "<textarea id=\"ud-src-query\" rows=\"7\" spellcheck=\"false\" "
              "placeholder=\"[:find ?w ?year :where [?w :work/year ?year]]\">" (esc (or (get cur "query") "")) "</textarea>"
              "<label for=\"ud-src-inputs\">inputs <span class=\"ud-doc\">for its :in — e.g. [[:state :author]]; the source waits until each slot holds something, unless the input is [:optional [:state :venue]], which gives the query nil while the slot is empty</span></label>"
              "<input id=\"ud-src-inputs\" value=\"" (esc (or (get cur "inputs") "")) "\" spellcheck=\"false\" />"
              "<div class=\"ud-actions\">"
              "<button data-src-apply class=\"ud-primary\">" (if cur "Apply" "Add") "</button>"
              "<button data-src-run>Run</button>"
              (when cur "<button data-src-remove class=\"ud-danger\">remove</button>")
              "</div><div id=\"ud-src-out\" class=\"ud-out\"></div>"))
        (when (and cur (str/blank? (get cur "inputs")))
          (run-source!)))

      "dig"
      (do (pane! el (dig-html))
          ;; the first time, start from the object this UI holds, if it holds one
          (when (and (nil? (:dig @ud)) (seq (slot-refs)))
            (dig! (second (first (slot-refs))) [])))

      "state"
      (pane!
       el
       (str "<h4>Slots</h4>"
            "<p class=\"ud-doc\">A slot remembers a choice — which composer was clicked. What is written here is "
            "what the screen <em>starts</em> with: leave it empty for nothing chosen, or type an object's id "
            "(as its address has it) to start with that one chosen.</p>"
            (str/join (for [s slot-names]
                        (str "<div class=\"ud-slot\"><code>" (esc s) "</code>"
                             "<input data-slot-value=\"" (esc s) "\" value=\"" (esc (get slots s)) "\" placeholder=\"starts empty — or an object's id, or a value\" />"
                             ;; what it holds: its type (a view's object is what the view presents)
                             (let [held (get (get draft "slot-types") s)]
                               (if (and (= s "object") (get draft "presents"))
                                 (str "<span class=\"ud-doc\">" (esc (or held "")) "</span>")
                                 (str "<select data-slot-type=\"" (esc s) "\" title=\"what the slot holds\">"
                                      "<option value=\"\">holds anything</option>"
                                      (str/join (for [t (type-names)]
                                                  (str "<option value=\"" (esc t) "\"" (when (= t held) " selected") ">"
                                                       (esc t) "</option>")))
                                      ;; a slot that holds a sequence (a path), as the document says it
                                      (when (and held (str/starts-with? held "["))
                                        (str "<option value=\"" (esc held) "\" selected>a path of "
                                             (esc (subs held 1 (dec (count held)))) "</option>"))
                                      "</select>")))
                             "<button data-slot-remove=\"" (esc s) "\" class=\"ud-danger\">✕</button></div>"
                             ;; drawn on another object than the one it keeps (the one the
                             ;; designer was opened on): said, and kept only when asked
                             (let [on (get-in @ud [:given s])]
                               (when (and on (not= (pr-str on) (get slots s)))
                                 (str "<div class=\"ud-slot ud-given\"><span class=\"ud-doc\">drawn here on <code>" (esc on)
                                      "</code>, the object it was opened on</span>"
                                      "<button data-slot-example=\"" (esc s) "\" title=\"Keep this object as what the slot starts with: a view's example\">"
                                      "keep it</button></div>"))))))
            "<div class=\"ud-slot\"><input id=\"ud-slot-new\" placeholder=\"a new slot's name\" /><button data-slot-add>add</button></div>"
            "<p class=\"ud-doc\">A source reads a slot with <code>[:state :slot]</code> among its inputs (and waits "
            "until the slot holds something); a command sets one with <code>[:set :slot :arg]</code>.</p>"
            (str/join
             (for [[k what hint] [["commands" "What a click can do. Each has a name, the arguments it takes — a name and the type of thing it must be — and what it does with them: usually, put one in a slot."
                                   "name → {:doc :key :args [[name type]] :do [[effect …]]}"]
                                  ["translators" "Which command a click runs, said for a type of thing: a click on any composer, wherever one is shown, runs the command named, with :object standing for the one clicked."
                                   "[{:from type :gesture :select :command [name :object] :when query}]"]
                                  ["types" "Rarely needed: the types of plain values (a year, a word) this screen makes clickable. Objects have their types already."
                                   "{type {:isa supertype}}"]]]
               (str "<h4>" k "</h4><p class=\"ud-doc\">" (esc what) "</p><p class=\"ud-doc\"><code>" (esc hint) "</code></p>"
                    "<textarea data-key=\"" k "\" rows=\"" (if (= k "types") 2 6) "\" spellcheck=\"false\">"
                    (esc (or (get keys k) "")) "</textarea>")))))

      (pane!
       el
       (str "<textarea id=\"ud-edn\" rows=\"28\" spellcheck=\"false\">" (esc source) "</textarea>"
            "<div class=\"ud-actions\"><button data-edn-apply class=\"ud-primary\">Apply</button></div>"))))
  ;; the views that edit a property are put in their places
  (draw-editors!))

(defn- draw-proposal!
  "The model's proposal, above the canvas that shows it: what it would do, as
  the commands themselves, to accept or discard."
  []
  (let [{:keys [proposal]} @ud
        el ($ "#ud-proposal")]
    (set! (.-hidden el) (nil? proposal))
    (when proposal
      (let [{:strs [commands model problems]} proposal]
        (dom/html!
         el
         (str "<div class=\"ud-proposal-head\"><strong>Proposed" (when (seq model) (str " by " (esc model))) "</strong> — "
              (count commands) " command" (when (not= 1 (count commands)) "s")
              (when (seq problems) (str ", leaving " (count problems) " problem" (when (> (count problems) 1) "s")))
              ". The canvas shows the result."
              "<span class=\"ud-spacer\"></span>"
              "<button data-accept class=\"ud-primary\">Accept</button><button data-discard>Discard</button></div>"
              "<ol class=\"ud-commands mono\">"
              (str/join (for [c commands] (str "<li>" (esc (js/JSON.stringify (clj->js c))) "</li>")))
              "</ol>"))))))

(defn- draw-canvas!
  "Draw the working copy on the canvas. It is drawn again by its difference
  from the last drawing (`dom/draw!`), never put in whole over one: what did
  not change keeps its elements — the focus, where a box is scrolled to, a graph
  being dragged — and what goes is evicted, so a graph's simulation is stopped
  rather than left running on elements no longer on the page. Only between
  designing and trying is it put in whole (`dom/put!`, which evicts too): the
  one is a picture, the other the UI running."
  [canvas]
  (let [{:keys [source trying? selected name proposal draft]} @ud
        html  (get (or proposal draft) "html")
        mode  (if trying? :try :design)
        same? (and (= mode (:canvas @ud)) (some? (.-firstElementChild canvas)))]
    (if trying?
      ;; the ordinary interaction, on the draft: it is the draft that is redrawn,
      ;; and its state stays out of the address
      (let [root ($ canvas ".ui-root")]
        (if (and same? root)
          ;; running already: drawn again as the client draws any UI again
          (do (swap! client/rt assoc :table (get draft "table") :source source)
              (client/apply-ui! root (assoc draft "html" html)))
          (do (dom/put! canvas html)
              (client/start! ($ canvas ".ui-root") draft name
                             {:source source
                              :draw (fn [state]
                                      (swap! client/rt assoc :state state)
                                      (apply! [] false))}))))
      ;; Designing: the canvas is a picture of the UI. Nothing on it is given its
      ;; live behaviour — no command loop (co.fwoar.moldable.client/interact!), no graph to
      ;; drag — and the stylesheet takes the pointer away from everything inside
      ;; a node, so a click or a drag anywhere lands on the node itself.
      (do (if same? (dom/draw! canvas html) (dom/put! canvas html))
          (swap! client/rt assoc :draw nil :source nil :table nil)
          ;; what the designer adds to the picture is not in either drawing, so it
          ;; is put right here: every node but the root can be dragged to another
          ;; place, and the selected one is marked
          (doseq [node ($$ canvas ".ui-node")]
            (if (seq (dom/data node "path"))
              (.setAttribute node "draggable" "true")
              (.removeAttribute node "draggable"))
            (dom/class! node "ud-selected" false))
          (some-> (and selected ($ canvas (str ".ui-node[data-path=\"" (path-key selected) "\"]")))
                  (dom/class! "ud-selected" true))))
    (swap! ud assoc :canvas mode)))

(defn- draw! []
  (let [{:keys [source saved undo redo can-save? trying? proposal]} @ud
        draft    (:draft @ud)
        problems (get draft "problems")
        dirty?   (not= source saved)
        canvas   ($ "#ud-canvas")]
    (status! (cond (seq problems) (str (count problems) " problem" (when (> (count problems) 1) "s"))
                   dirty?         "unsaved changes"
                   :else          "saved")
             (seq problems))
    (set! (.-disabled ($ "#ud-undo")) (empty? undo))
    (set! (.-disabled ($ "#ud-redo")) (empty? redo))
    (set! (.-disabled ($ "#ud-save")) (or (not dirty?) (not can-save?)))
    (set! (.-title ($ "#ud-save")) (if can-save? "" "this session may not design (the 'design' operation)"))
    (dom/class! canvas "ud-designing" (not trying?))
    (dom/class! canvas "ud-proposed" (some? proposal))
    (draw-proposal!)
    (draw-canvas! canvas)
    (draw-outline!)
    (draw-palette!)
    (draw-pane!)))

;; -------------------------------------------------------------------- history

(def ^:private pending "proposed, not yet accepted or discarded")

(defn- remember!
  "Note a request to the model and what became of its answer, for the next Ask."
  [request out outcome]
  (swap! ud update :history (fnil conj [])
         {:request request :commands (or (get out "commands") []) :outcome outcome}))

(defn- settle!
  "Say what became of the proposal still pending (the last request's)."
  [outcome]
  (swap! ud (fn [{:keys [history] :as m}]
              (let [i (dec (count history))]
                (if (and (>= i 0) (= pending (get-in history [i :outcome])))
                  (assoc-in m [:history i :outcome] outcome)
                  m)))))

;; -------------------------------------------------------------------- changing

(defn- apply!
  "Post commands with the working text and take the result as the new working
  copy -> a promise of whether they applied."
  ([commands] (apply! commands true))
  ([commands undoable?]
   (let [before (:source @ud)]
     (when (:proposal @ud) (settle! "set aside: the designer changed the document by hand instead"))
     (swap! ud dissoc :proposal) ; any edit of one's own sets a proposal aside
     (-> (dom/post-json (dom/api "ui-draft")
                        {:source before
                         :commands commands
                         ;; what it is drawn on: the object in hand, and — tried —
                         ;; what has been chosen since
                         :state (merge (:given @ud) (when (:trying? @ud) (:state @client/rt)))})
         (.then
          (fn [out]
            (cond
              (not (here?)) false
              (get out "error") (do (status! (get out "error") true) false)
              :else
              (do
                (swap! ud (fn [m]
                            (cond-> (assoc m :source (get out "source") :draft out)
                              (and undoable? (seq commands) (not= before (get out "source")))
                              (-> (update :undo conj before) (assoc :redo [])))))
                (when (and (:selected @ud) (not (node-at (:selected @ud))))
                  (swap! ud assoc :selected nil))
                (draw!)
                true))))
         (.catch (fn [e] (status! (.-message e) true) false))))))

(defn- select! [path]
  (swap! ud assoc :selected path :pane "node")
  (draw!))

(defn- target
  "Where a new component goes: into the selected container, else after the
  selected node, else at the end of the root -> [parent-path index]."
  []
  (let [n (some-> (:selected @ud) node-at)
        path (get n "path")]
    (cond
      (nil? n)                       [[] nil]
      (= "container" (get n "kind")) [path nil]
      :else                          [(vec (butlast path)) (inc (peek path))])))

(defn- on-click [ev]
  (let [t  (.-target ev)
        on #(dom/closest t %)
        n  (some-> (:selected @ud) node-at)
        path   (get n "path")
        parent (vec (butlast path))
        i      (when (seq path) (peek path))
        then-select (fn [promise p] (.then promise (fn [ok?] (when ok? (select! p)))))]
    (cond
      (and (on "#ud-undo") (seq (:undo @ud)))
      (do (swap! ud (fn [m] (-> m (update :redo conj (:source m)) (assoc :source (peek (:undo m))) (update :undo pop))))
          (apply! [] false))

      (and (on "#ud-redo") (seq (:redo @ud)))
      (do (swap! ud (fn [m] (-> m (update :undo conj (:source m)) (assoc :source (peek (:redo m))) (update :redo pop))))
          (apply! [] false))

      ;; a proposal accepted is one undoable change, like any other
      (and (on "[data-accept]") (:proposal @ud))
      (do (settle! "accepted")
          (swap! ud (fn [{:keys [proposal source] :as m}]
                      (-> m
                          (update :undo conj source)
                          (assoc :redo [] :source (get proposal "source") :draft proposal :selected nil)
                          (dissoc :proposal))))
          (draw!))

      (on "[data-discard]")
      (do (when (:proposal @ud) (settle! "discarded"))
          (swap! ud dissoc :proposal) (draw!))

      (on "#ud-save")
      (-> (dom/post-json (dom/api "ui-save") {:name (:name @ud) :source (:source @ud)})
          (.then (fn [out]
                   (swap! ud assoc :saved (:source @ud))
                   (draw!)
                   (let [n (get out "problems")]
                     (status! (if (pos? n) (str "saved, with " n " problem(s)") "saved") (pos? n)))))
          (.catch (fn [e] (status! (.-message e) true))))

      ;; closing with changes unsaved is asked about first, in a sheet like any
      ;; other question (never the browser's own confirm()); accepted, the link
      ;; is followed
      (on "#ud-close")
      (when (not= (:source @ud) (:saved @ud))
        (let [href (.getAttribute (on "#ud-close") "href")]
          (.preventDefault ev)
          (.stopPropagation ev)
          (-> (client/ask! {:title "Close the designer"
                            :html  "<p>The working copy has changes that are not saved. Leave without saving them?</p>"
                            :ok    "Leave without saving"}
                           (on "#ud-close"))
              (.then (fn [_]
                       ;; left on purpose: nothing more to warn about
                       (swap! ud assoc :saved (:source @ud))
                       (dom/navigate! href)))
              (.catch (fn [_] nil)))))

      (on ".ud-tabs [data-pane]")
      (do (swap! ud assoc :pane (dom/data (on ".ud-tabs [data-pane]") "pane")) (draw-pane!))

      (on "[data-select]")
      (select! (read-path (dom/data (on "[data-select]") "select")))

      (on "[data-add]")
      (let [[parent index] (target)
            before (count (get (node-at parent) "children"))]
        (then-select (apply! [["add-node" parent index (dom/data (on "[data-add]") "add")]])
                     (conj parent (or index before)))) ; what was added

      (and n (on "[data-move]"))
      (let [to (+ i (js/Number (dom/data (on "[data-move]") "move")))]
        (when (< -1 to (count (get (node-at parent) "children")))
          ;; move-node takes the index among the siblings as they stand
          (then-select (apply! [["move-node" path parent (if (> to i) (inc to) to)]]) (conj parent to))))

      (and n (on "[data-out]"))
      (let [grand (vec (butlast parent))
            at    (inc (peek parent))]
        (then-select (apply! [["move-node" path grand at]]) (conj grand at)))

      (and n (on "[data-wrap]"))
      (then-select (apply! [["wrap-node" path (dom/data (on "[data-wrap]") "wrap")]]) (conj path 0))

      (and n (on "[data-remove]"))
      (do (swap! ud assoc :selected nil) (apply! [["remove-node" path]]))

      (on "[data-source]")
      (do (swap! ud assoc :source-name (not-empty (dom/data (on "[data-source]") "source"))) (draw-pane!))

      (on "[data-src-apply]")
      (let [name (str/trim (.-value ($ "#ud-src-name")))]
        (.then (apply! [["set-source" name (.-value ($ "#ud-src-query")) (.-value ($ "#ud-src-inputs"))]])
               (fn [ok?] (when ok? (swap! ud assoc :source-name name) (draw-pane!)))))

      (on "[data-src-run]") (run-source!)

      (on "[data-src-remove]")
      (let [name (:source-name @ud)]
        (swap! ud assoc :source-name nil)
        (apply! [["remove-source" name]]))

      (on "[data-dig-root]")
      (let [ref (str/trim (.-value ($ "#ud-dig-ref")))]
        (when (seq ref) (dig! ref [])))

      (on "[data-dig-go]")
      (let [b (on "[data-dig-go]")]
        (dig! (dom/data b "dig-go")
              (conj (vec (get-in @ud [:dig :steps]))
                    {"attr" (dom/data b "dig-attr") "dir" (dom/data b "dig-dir") "title" (.-textContent b)
                     "ref" (dom/data b "dig-go")})))

      (on "[data-dig-back]")
      (let [n     (js/Number (dom/data (on "[data-dig-back]") "dig-back"))
            steps (vec (take n (get-in @ud [:dig :steps])))]
        (dig! (if (zero? n) (get-in @ud [:dig :root]) (get (peek steps) "ref")) steps))

      (on "[data-dig-source]")
      (let [b (on "[data-dig-source]")]
        (dig-source! (dom/data b "dig-attr") (dom/data b "dig-dir") (dom/data b "dig-source")))

      (on "#ud-full")
      (do (swap! ud assoc :prompt-first? false)
          (dom/class! (dom/mount ".ud") "ud-prompt-first" false))

      ;; a side of the designer folded away, or brought back: the canvas has the room
      (on "[data-side]")
      (side! (dom/data (on "[data-side]") "side") nil)

      (on "[data-slot-add]") (apply! [["set-slot" (str/trim (.-value ($ "#ud-slot-new"))) ""]])
      (on "[data-slot-remove]") (apply! [["remove-slot" (dom/data (on "[data-slot-remove]") "slot-remove")]])
      ;; the object in hand kept as what the slot starts with (a view's example)
      (on "[data-slot-example]")
      (let [slot (dom/data (on "[data-slot-example]") "slot-example")]
        (when-let [v (get-in @ud [:given slot])]
          (apply! [["set-slot" slot (pr-str v)]])))
      (on "[data-edn-apply]") (apply! [["replace" (.-value ($ "#ud-edn"))]])

      ;; the canvas, in design mode: a click selects the node it is in
      (and (not (:trying? @ud)) (on "#ud-canvas .ui-node"))
      (do (.preventDefault ev)
          (.stopPropagation ev)
          (select! (read-path (dom/data (on "#ud-canvas .ui-node") "path"))))

      ;; …and nothing on it navigates
      (and (not (:trying? @ud)) (on "#ud-canvas a"))
      (do (.preventDefault ev) (.stopPropagation ev)))))

(defn- on-change [ev]
  (let [t (.-target ev)
        n (some-> (:selected @ud) node-at)
        path (get n "path")]
    (cond
      ;; a property edited by a view: the value is the view's own data, as written
      (and n (dom/closest t ".ud-editor"))
      (let [box (dom/closest t ".ud-editor")
            v   (some-> ($ box (str "[data-live=\"" (dom/data box "live-value") "\"]")) .-value)]
        (when (some? v)
          (apply! [["set-prop" path (dom/data box "editor-prop") (when (seq v) v)]])))

      (and n (dom/data t "prop"))
      (let [v (.-value t)]
        (apply! [["set-prop" path (dom/data t "prop")
                  (cond (= "" v) nil
                        (= "number" (.-type t)) (js/Number v)
                        :else v)]]))

      (and n (= "ud-text" (.-id t)))
      (apply! [["set-text" path (vec (remove str/blank? (str/split-lines (.-value t))))]])

      (dom/data t "slot-value") (apply! [["set-slot" (dom/data t "slot-value") (.-value t)]])
      (dom/data t "slot-type")  (apply! [["set-slot-type" (dom/data t "slot-type") (.-value t)]])
      (dom/data t "key")        (apply! [["set-key" (dom/data t "key") (.-value t)]]))))

;; ------------------------------------------------------------------- prompting

(defn- ask!
  "Have a model answer a request with commands; show what comes back as a proposal."
  [request]
  (when (and (seq request) (not (:asking? @ud)))
    (let [model (some-> ($ "#ud-model") .-value)]
      (swap! ud assoc :asking? true)
      (swap! ud dissoc :proposal)
      (status! (str "asking " (or (not-empty model) "the model") "…") false)
      (set! (.-disabled ($ "#ud-ask button")) true)
      (-> (dom/post-json (dom/api "ui-prompt")
                         {:source (:source @ud) :prompt request :model model
                          :selected (:selected @ud) :state (or (:given @ud) {})
                          :history (vec (take-last 8 (:history @ud)))})
          (.then
           (fn [out]
             (cond
               (not (here?)) nil
               (get out "error")
               (do (remember! request out (str "could not be used: " (get out "error")))
                   (draw!)
                   (status! (str "the model's answer could not be applied: " (get out "error")) true))
               (empty? (get out "commands"))
               (do (remember! request out "no change proposed")
                   (draw!) (status! "the model proposed no change" true))
               ;; prompt first: what was asked for from nothing is simply taken (it can
               ;; be undone, or asked for again); later answers are proposals as usual
               (:take-next? @ud)
               (do (remember! request out "taken")
                   (swap! ud (fn [{:keys [source] :as m}]
                               (-> m
                                   (update :undo conj source)
                                   (assoc :redo [] :source (get out "source") :draft out :selected nil :take-next? false))))
                   (draw!)
                   ;; what the server found amiss in what it drew (a query that finds nothing) is said
                   (if-let [advice (get out "advice")]
                     (status! (str (count (get out "commands")) " change(s) made, but " advice) true)
                     (status! (str (count (get out "commands")) " change(s) made — ask for more, or save") false)))
               :else
               (do (remember! request out pending)
                   (swap! ud assoc :proposal out)
                   (draw!)
                   (if-let [advice (get out "advice")]
                     (status! (str "a proposal: accept or discard — but " advice) true)
                     (status! "a proposal: accept or discard" false))))))
          (.catch (fn [e] (remember! request nil (str "failed: " (.-message e))) (status! (.-message e) true)))
          (.finally (fn []
                      (swap! ud assoc :asking? false)
                      (some-> ($ "#ud-ask button") (-> .-disabled (set! false)))))))))

;; ----------------------------------------------------------------- drag and drop
;;
;; A component dragged from the palette is placed; a node dragged on the canvas
;; or in the outline is moved. Either way the drop is one more way of issuing a
;; command (add-node, move-node): where the pointer is in the node under it says
;; before, after or into (co.fwoar.moldable.interact/drop-zone), shown while dragging.

(defn- drop-target
  "The node a drag is over and the zone the pointer is in -> {:el :path :zone}."
  [ev]
  (when-let [el (or (dom/closest (.-target ev) "#ud-canvas .ui-node")
                    (dom/closest (.-target ev) "#ud-outline [data-select]"))]
    (let [path    (read-path (or (dom/data el "path") (dom/data el "select")))
          node    (node-at path)
          parent  (when (seq path) (node-at (vec (butlast path))))
          rect    (.getBoundingClientRect el)
          ;; siblings run across in a row (on the canvas), down everywhere else
          across? (and (= "row" (get parent "tag")) (dom/matches? el ".ui-node"))
          along   (if across?
                    (/ (- (.-clientX ev) (.-left rect)) (max 1 (.-width rect)))
                    (/ (- (.-clientY ev) (.-top rect)) (max 1 (.-height rect))))]
      (when node
        {:el el :path path
         :zone (interact/drop-zone along (= "container" (get node "kind")) (empty? path))}))))

(defn- clear-drop-marks! []
  (doseq [el ($$ js/document ".ud-drop-before, .ud-drop-after, .ud-drop-into")]
    (doseq [c ["ud-drop-before" "ud-drop-after" "ud-drop-into"]] (dom/class! el c false))))

(defn- on-dragstart [ev]
  (when-not (:trying? @ud)
    (let [t (.-target ev)
          payload (cond
                    (dom/closest t "[data-add]") {:add (dom/data (dom/closest t "[data-add]") "add")}
                    (dom/closest t "#ud-outline [data-select]")
                    {:move (read-path (dom/data (dom/closest t "#ud-outline [data-select]") "select"))}
                    (dom/closest t "#ud-canvas .ui-node")
                    {:move (read-path (dom/data (dom/closest t "#ud-canvas .ui-node") "path"))})]
      (when (and payload (not= [] (:move payload)))
        (swap! ud assoc :drag payload)
        (.stopPropagation ev) ; the innermost node is the one dragged
        (some-> (.-dataTransfer ev) (.setData "text/plain" (pr-str payload)))))))

(defn- on-dragover [ev]
  (when-let [drag (:drag @ud)]
    (clear-drop-marks!)
    (when-let [{:keys [el path zone]} (drop-target ev)]
      (when (interact/drop-command drag path zone)
        (.preventDefault ev) ; this is a place it can be dropped
        (dom/class! el (str "ud-drop-" (name zone)) true)))))

(defn- on-drop [ev]
  (when-let [drag (:drag @ud)]
    (let [{:keys [path zone]} (drop-target ev)
          command (when path (interact/drop-command drag path zone))]
      (clear-drop-marks!)
      (swap! ud dissoc :drag)
      (when command
        (.preventDefault ev)
        (swap! ud assoc :selected nil)
        (apply! [command])))))

(defn- on-dragend [_]
  (clear-drop-marks!)
  (swap! ud dissoc :drag))

;; --------------------------------------------------------------------- showing

(defn show
  "The designer on the UI called `name` (a new one starts from a skeleton).
  `over` is given where it is opened over the UI it was reached from, which
  stays as it is underneath (co.fwoar.moldable.client/set-aside!): {:box the
  element the designer is put in, :back that UI's address — where closing
  returns to}. Without it the designer takes the place."
  [name {:keys [box back]}]
  (dom/current! {:kind "ui" :name name :design true})
  (when-not box
    (dom/showing! {:kind "ui" :name name :design true :label "moldable ui · designer"})
    (route/current! "ui" nil))
  (dom/title! (str "Designing " name))
  (-> (js/Promise.all
       #js [(-> (dom/fetch-json (dom/api "ui/" (enc name))) (.catch (fn [_] nil)))
            (dom/fetch-json (dom/api "ui"))
            (dom/fetch-json (dom/api "session"))
            (-> (dom/fetch-json (dom/api "models")) (.catch (fn [_] nil)))])
      (.then
       (fn [results]
         (let [[page listing session models] (array-seq results)
               can-ask? (boolean (some #{"ask"} (get session "ops")))
               params   (dom/search-params)
               object   (get params "object")
               place!   (fn [html] (if box (dom/put! box html) (dom/set-content! html)))]
           (reset! ud {:name name
                       :box box :back back
                       ;; an existing view opened from an object is drawn on that
                       ;; object, and keeps the example it was saved with: the object
                       ;; in hand is what it is drawn in, not a change to the document
                       :given (when (and (view-tag name) page (not (str/blank? object)))
                                {"object" object})
                       :source (if page (get page "source") (skeleton name params))
                       :saved (if page (get page "source") "")
                       :existing? (some? page)
                       :vocab (get listing "components")
                       :can-save? (boolean (some #{"design"} (get session "ops")))
                       :draft nil :selected nil :undo [] :redo [] :pane "node" :source-name nil
                       :trying? false
                       ;; this session's requests to the model and what became of each:
                       ;; sent with the next Ask, so a request can build on the last
                       :history []
                       ;; prompt first (?first=prompt): the designer with only its prompt
                       ;; and the result, the rest a click away
                       :prompt-first? (= "prompt" (get params "first"))})
           (place!
            (str "<div class=\"ud" (when (:prompt-first? @ud) " ud-prompt-first")
                 (when-not (side-shown? "left") " ud-no-left") (when-not (side-shown? "right") " ud-no-right") "\">"
                 ;; one bar: what is designed, the working copy, a request to a model, the sides, saving
                 "<div class=\"ud-bar\">"
                 "<strong class=\"ud-name\">" (esc (if-let [tag (view-tag name)] (str "view · " tag) name)) "</strong>"
                 "<span class=\"ud-group\">"
                 "<button id=\"ud-undo\" title=\"Undo\" aria-label=\"Undo\">↶</button>"
                 "<button id=\"ud-redo\" title=\"Redo\" aria-label=\"Redo\">↷</button></span>"
                 "<label class=\"ud-try\" title=\"Use the UI as a reader would, on the working copy\">"
                 "<input type=\"checkbox\" id=\"ud-trying\" /> try it</label>"
                 "<span id=\"ud-status\" class=\"mono\"></span>"
                 "<form id=\"ud-ask\" class=\"ud-ask\">"
                 "<input id=\"ud-prompt\" autocomplete=\"off\" aria-label=\"Ask a model for a change\""
                 " placeholder=\"Ask for a change — “add a timeline of people by birth year” (about the selected component)\" />"
                 "<select id=\"ud-model\" aria-label=\"Model\">"
                 (str/join (for [{:strs [id label available]} (get models "models")
                                 :when (not (false? available))]
                             (str "<option value=\"" (esc id) "\"" (when (= id (get models "default")) " selected") ">"
                                  (esc (or label id)) "</option>")))
                 "</select><button class=\"ud-primary\"" (when-not can-ask? " disabled title=\"this session may not ask a model (the 'ask' operation)\"") ">Ask</button></form>"
                 "<button id=\"ud-full\" title=\"Outline, palette, sources, state\">show the designer</button>"
                 "<span class=\"ud-group ud-sides\">"
                 "<button data-side=\"left\" aria-pressed=\"" (side-shown? "left") "\" title=\"The outline and the components\">outline</button>"
                 "<button data-side=\"right\" aria-pressed=\"" (side-shown? "right") "\" title=\"The selected component, the sources, the state\">properties</button></span>"
                 "<button id=\"ud-save\" class=\"ud-primary\">Save</button>"
                 "<a class=\"wl\" id=\"ud-close\" href=\""
                 (esc (or back ; opened over a UI: closed onto it, as it was left
                          (str (dom/ui-href name)
                               ;; a view is closed onto the object it was being designed on
                               (when (and (view-tag name) (not (str/blank? object))) (str "?object=" (enc object))))))
                 "\">close</a>"
                 ;; every command by name, last in the bar: a gadget (the one listener
                 ;; runs it), so the designer has the visible way to the palette itself
                 "<button id=\"ud-commands\" title=\"Run a command by name\""
                 " data-command='[\"command-palette\"]'>commands</button></div>"
                 "<div id=\"ud-proposal\" class=\"ud-proposal\" hidden></div>"
                 "<div class=\"ud-body\">"
                 "<aside class=\"ud-left\"><h3>Outline</h3><div id=\"ud-outline\"></div>"
                 "<h3>Components</h3><div id=\"ud-palette\"></div></aside>"
                 "<section class=\"ud-canvas\"><div id=\"ud-canvas\"></div></section>"
                 "<aside class=\"ud-right\"><div class=\"ud-tabs\">"
                 "<button data-pane=\"node\">Component</button><button data-pane=\"sources\">Sources</button>"
                 "<button data-pane=\"dig\">Dig</button>"
                 "<button data-pane=\"state\">State</button><button data-pane=\"edn\">EDN</button>"
                 "</div><div id=\"ud-pane\"></div></aside></div></div>"))
           (let [el (dom/mount ".ud")]
             (dom/on! el "click" on-click)
             (dom/on! el "change" on-change)
             (dom/on! el "dragstart" on-dragstart)
             (dom/on! el "dragover" on-dragover)
             (dom/on! el "drop" on-drop)
             (dom/on! el "dragend" on-dragend))
           (dom/on! ($ "#ud-ask") "submit"
                    (fn [ev]
                      (.preventDefault ev)
                      (ask! (str/trim (.-value ($ "#ud-prompt"))))))
           (dom/on! ($ "#ud-trying") "change"
                    (fn [ev]
                      (swap! ud assoc :trying? (.-checked (.-target ev)))
                      (draw!)))
           (.then (apply! [] false)
                  (fn [_]
                    ;; the server prints a document its own way: an untouched one is not a change
                    (when (and (:existing? @ud) (:draft @ud))
                      (swap! ud assoc :saved (:source @ud))
                      (draw!))
                    (let [asked (get params "ask")]
                      (-> (js/Promise.resolve true)
                          ;; arrived with a request (?ask=…): it is put in the prompt, beside the
                          ;; model picker, and waits there — nothing goes to a model the person
                          ;; was not shown and could not change; Ask (or Enter) sends it
                          (.then (fn [_]
                                   (if (str/blank? asked)
                                     (when (:prompt-first? @ud) (some-> ($ "#ud-prompt") .focus))
                                     (do (set! (.-value ($ "#ud-prompt")) asked)
                                         (swap! ud assoc :take-next? true)
                                         (status! "choose a model, then Ask" false)
                                         (some-> ($ "#ud-model") .focus))))))))))))
      (.catch (fn [e]
                (let [html (str "<h1>" (esc name) "</h1><p class=\"g-empty\">" (esc (.-message e)) "</p>")]
                  (if box (dom/put! box html) (dom/set-content! html)))))))

(reset! client/designer show)

(defonce ^{:doc "Warn before leaving with unsaved changes; installed once."} unload-guard
  (do (dom/on! js/window "beforeunload"
               (fn [ev]
                 (when (and (get (dom/current) "design") (not= (:source @ud) (:saved @ud)))
                   (.preventDefault ev))))
      true))

;; for the end-to-end test: the working copy, to read
(unchecked-set js/window "udTestState"
               (fn [] (clj->js (assoc (:draft @ud) "selected" (:selected @ud) "given" (:given @ud)
                                      "over" (some? (:box @ud))))))
