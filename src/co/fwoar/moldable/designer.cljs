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
  the canvas to the ordinary interaction (co.fwoar.moldable.client) on the draft.

  What the designer itself does is commands too, of a table of its own that is
  in force while it is shown (the page's *mode*: co.fwoar.moldable.client/mode!)
  and run by the one command loop: its bar is parts of the toolbar (`commands`,
  `bar-part`), and every row, chip, tab, button and field of its panes is a
  gadget naming one (`edits`). It has no listener that decides what a click or
  a change means — only the canvas's, which issues `design-select`, and the
  drag's and the prompt's, which issue `design-edit` and `design-ask`. The
  working copy is said as live relations (co.fwoar.moldable.designing), which
  the outline and the palette follow; a property a view edits comes drawn
  through :edit with the draft."
  (:require [cljs.reader :as edn]
            [clojure.string :as str]
            [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.grid]
            [co.fwoar.moldable.route :as route]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc enc]]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.live :as live]
            [co.fwoar.moldable.toolbar :as toolbar]))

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

;; ----------------------------------------------------------------- the commands
;;
;; What the designer's bar does is commands, as any bar's is: while the designer
;; is shown the page is in its mode (co.fwoar.moldable.client/mode!), these in
;; force over the frame's own, and the bar's parts follow the commands in force
;; that name their groups (co.fwoar.moldable.toolbar) — nothing in the bar is a
;; button written here. A command that depends on the working copy (something
;; to undo, something to save) says it is conditional, and the designer answers
;; for it after each drawing (`holds`).

(def ^:private commands
  "The designer's own commands, as a command table says them."
  {"designer-undo"  {"doc" "Undo" "args" [] "do" [["designer-undo"]] "tested" true
                     "toolbar" "design-history" "label" "Undo" "short-label" "↶"
                     "symbol" "arrow.uturn.backward" "order" 10}
   "designer-redo"  {"doc" "Redo" "args" [] "do" [["designer-redo"]] "tested" true
                     "toolbar" "design-history" "label" "Redo" "short-label" "↷"
                     "symbol" "arrow.uturn.forward" "order" 20}
   "designer-try"   {"doc" "Use the UI as a reader would, on the working copy — or go back to designing it"
                     "args" [] "do" [["designer-try"]]
                     "toolbar" "design-try" "label" "Try It" "short-label" "try it" "symbol" "play"}
   "designer-save"  {"doc" "Save the working copy" "args" [] "do" [["designer-save"]] "tested" true
                     "toolbar" "design" "label" "Save" "symbol" "square.and.arrow.down" "order" 10}
   "designer-close" {"doc" "Close the designer" "args" [] "do" [["designer-close"]]
                     "toolbar" "design" "label" "Close" "short-label" "close" "symbol" "xmark" "order" 20}})

(defn- holds
  "Which of the designer's conditional commands apply to the working copy as it
  stands: {name true}."
  []
  (let [{:keys [source saved undo redo can-save?]} @ud]
    (cond-> {}
      (seq undo) (assoc "designer-undo" true)
      (seq redo) (assoc "designer-redo" true)
      (and can-save? (not= source saved)) (assoc "designer-save" true))))

(defn- bar-part
  "A part of the designer's bar: the commands in force that name one of
  `groups`, drawn and kept current by the command loop (the toolbar's follower:
  co.fwoar.moldable.client/toolbar-source), each keeping its place where its
  command does not apply."
  [class label groups]
  (str "<span class=\"" class "\" role=\"toolbar\" aria-label=\"" (esc label) "\""
       " data-follows=\"" client/toolbar-source "\" data-rows=\"toolbar\""
       " data-only=\"" (esc (str/join " " groups)) "\" data-idle=\"disabled\"></span>"))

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

(def ^:private gadget designing/gadget)
(def ^:private value-gadget designing/value-gadget)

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

;; The outline and the palette are followers of the working copy
;; (co.fwoar.moldable.designing): the designer says the copy's relations as live
;; sources after each drawing, and each of the two is drawn again from its rows
;; by its difference from the last drawing — so a kind of component opened in
;; the palette stays open, and a row keeps its element while it does not change.

(live/drawer! "design-outline" (fn [rows _] (designing/outline-html rows)))
(live/drawer! "design-palette" (fn [rows _] (designing/palette-html rows)))

(defn- publish!
  "Say the working copy as it stands to whatever follows it: its relations, each
  under its live name (`designing/source`)."
  []
  (doseq [[relation rows] (designing/relations (:draft @ud) (:vocab @ud) (:selected @ud))]
    (live/publish! (designing/source relation) rows)))

(declare held-type fits? type-names)

(defn- field
  "One published prop as a form field: a menu of the sources or slots there are,
  a number, text, or EDN for the rest."
  [{:strs [name type required doc] kind "is"} value sources slots props editors]
  (let [n     (bare name)
        id    (str "ud-prop-" n)
        label (str "<label for=\"" id "\"><code>" (esc n) "</code>" (when required " *")
                   " <span class=\"ud-doc\">" (esc (or doc "")) "</span></label>")
        menu  (fn [xs]
                (str "<select id=\"" id "\" data-prop=\"" n "\"" (value-gadget ["design-set-prop" n]) "><option value=\"\">—</option>"
                     (str/join (for [x xs]
                                 (str "<option value=\"" (esc x) "\"" (when (= (str ":" x) value) " selected") ">"
                                      (esc x) "</option>")))
                     "</select>"))]
    (str label
         (cond
           ;; a property that says what kind of value it holds is edited by the view
           ;; registered for that kind (a composite that :edits it), where there is one.
           ;; It is drawn through :edit, by the store with the working copy
           ;; (the draft's "editors"): the view, under a wrapper that names the value it
           ;; holds and the command a change of it runs — design-set-prop, which the
           ;; command loop runs as it runs any :edit's. Nothing here draws the view
           ;; or reads what it holds.
           (get editors n)
           (str "<div class=\"ud-editor\" data-editor-prop=\"" n "\" data-kind=\"" (esc kind) "\">"
                (get editors n) "</div>")
           ;; a view of an object's type, by its component's name: the views there are
           ;; (those that fit what the node's object is said to be — the type of the
           ;; slot it is read from — where that is said; the one already named stays)
           (= kind "view")
           (let [holds (held-type (get props "object"))]
             (str "<select id=\"" id "\" data-prop=\"" n "\"" (value-gadget ["design-set-prop" n]) "><option value=\"\">— the first of its type's —</option>"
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
           (str "<input id=\"" id "\" data-prop=\"" n "\"" (value-gadget ["design-set-prop" n]) " type=\"" (if (= type ":number") "number" "text") "\""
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
                     (str "<button class=\"ud-dig-go\" data-dig-go=\"" (esc (get v "ref")) "\"" (gadget ["design-dig-into" (get v "ref")]) " data-dig-attr=\"" (esc attr)
                          "\" data-dig-dir=\"" dir "\" title=\"dig into " (esc (get v "ref")) "\">" (esc (get v "title")) "</button>")
                     (str "<span class=\"ud-dig-value\">" (esc (str v)) "</span>")))
        row      (fn [dir {:strs [attr doc count values]}]
                   (str "<tr><td><code title=\"" (esc doc) "\">" (esc attr) "</code>"
                        (when (> count (clojure.core/count values)) (str " <span class=\"ud-doc\">" count "</span>"))
                        "</td><td>" (str/join " " (map #(value attr dir %) values)) "</td><td class=\"ud-dig-make\">"
                        (when rooted
                          (str "<button data-dig-source=\"slot\"" (gadget ["design-dig-source" attr dir "slot"])
                               " data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                               "\" title=\"a source for the " (esc rooted) " this UI holds\">＋ this</button>"))
                        (when root-type
                          (str "<button data-dig-source=\"type\"" (gadget ["design-dig-source" attr dir "type"])
                               " data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                               "\" title=\"a source over every " (esc root-type) "\">＋ every " (esc root-type) "</button>"))
                        "</td></tr>"))]
    (str "<p class=\"ud-doc\">Dig from an object to what is worth showing: follow a reference to see what it leads to; "
         "<strong>＋</strong> makes the path to an attribute a source.</p>"
         "<div class=\"ud-slot\"><input id=\"ud-dig-ref\" list=\"ud-dig-refs\" spellcheck=\"false\" placeholder=\"the id of an object, as its address has it\" value=\""
         (esc (or root "")) "\" /><datalist id=\"ud-dig-refs\">"
         (str/join (for [[slot v] (slot-refs)] (str "<option value=\"" (esc v) "\">" (esc slot) "</option>")))
         "</datalist><button data-dig-root" (gadget ["design-dig"]) ">look</button></div>"
         (when error (str "<p class=\"g-err mono\">" (esc error) "</p>"))
         (when data
           (str "<div class=\"ud-dig-path mono\">"
                "<button data-dig-back=\"0\"" (gadget ["design-dig-back" 0]) ">" (esc (or root-title root)) "</button>"
                (str/join (map-indexed (fn [i {:strs [attr dir title]}]
                                         (str " " (if (= dir "in") "←" "→") " <code>" (esc attr) "</code> "
                                              "<button data-dig-back=\"" (inc i) "\"" (gadget ["design-dig-back" (inc i)]) ">" (esc title) "</button>"))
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
  typed in keeps the focus."
  [el html]
  (dom/draw! el html))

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
              ;; its properties that a view edits, each drawn through :edit
              editors (get-in draft ["editors" (path-key path)])
              root? (empty? path)]
          (pane!
           el
           (str "<h4><code>" (esc tag) "</code> <span class=\"mono ud-doc\">" (esc kind) "</span></h4>"
                "<p class=\"ud-doc\">" (esc (or (get spec "doc") "")) "</p>"
                (when (= kind "text")
                  (str "<label for=\"ud-text\">text <span class=\"ud-doc\">one string per line</span></label>"
                       "<textarea id=\"ud-text\"" (value-gadget ["design-set-text"]) " rows=\"4\">" (esc (str/join "\n" text)) "</textarea>"))
                (str/join (for [p (remove #(get % "common") (get spec "props"))]
                            (field p (get props (bare (get p "name"))) source-names slot-names props editors)))
                ;; what every component takes: out of the way until wanted, open where set
                (let [common (filter #(get % "common") (get spec "props"))]
                  (when (seq common)
                    (str "<details class=\"ud-common\"" (when (some #(get props (bare (get % "name"))) common) " open") ">"
                         "<summary>id and class</summary>"
                         (str/join (for [p common]
                                     (field p (get props (bare (get p "name"))) source-names slot-names props editors)))
                         "</details>")))
                "<div class=\"ud-actions\">"
                "<button data-move=\"-1\"" (gadget ["design-move" -1]) (when root? " disabled") " title=\"Move earlier\">↑</button>"
                "<button data-move=\"1\"" (gadget ["design-move" 1]) (when root? " disabled") " title=\"Move later\">↓</button>"
                "<button data-out" (gadget ["design-move-out"]) (when (< (count path) 2) " disabled") " title=\"Move out of its container\">⇤</button>"
                "<button data-wrap=\"row\"" (gadget ["design-wrap" "row"]) " title=\"Put it in a row\">in row</button>"
                "<button data-wrap=\"stack\"" (gadget ["design-wrap" "stack"]) " title=\"Put it in a stack\">in stack</button>"
                "<button data-wrap=\"section\"" (gadget ["design-wrap" "section"]) " title=\"Put it in a section\">in section</button>"
                "<button data-remove" (gadget ["design-remove"]) (when root? " disabled") " class=\"ud-danger\">remove</button>"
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
                          (str "<button data-source=\"" (esc name) "\"" (gadget ["design-source" name]) (when (= name source-name) " class=\"active\"") ">"
                               (esc name) "</button>")))
              "<button data-source=\"\"" (gadget ["design-source" ""]) ">＋ new</button></div>"
              "<label for=\"ud-src-name\">name</label>"
              "<input id=\"ud-src-name\" value=\"" (esc (or (get cur "name") "")) "\"" (when cur " readonly") " placeholder=\"works\" />"
              "<label for=\"ud-src-query\">query <span class=\"ud-doc\">Datalog</span></label>"
              "<textarea id=\"ud-src-query\" rows=\"7\" spellcheck=\"false\" "
              "placeholder=\"[:find ?w ?year :where [?w :work/year ?year]]\">" (esc (or (get cur "query") "")) "</textarea>"
              "<label for=\"ud-src-inputs\">inputs <span class=\"ud-doc\">for its :in — e.g. [[:state :author]]; the source waits until each slot holds something, unless the input is [:optional [:state :venue]], which gives the query nil while the slot is empty</span></label>"
              "<input id=\"ud-src-inputs\" value=\"" (esc (or (get cur "inputs") "")) "\" spellcheck=\"false\" />"
              "<div class=\"ud-actions\">"
              "<button data-src-apply" (gadget ["design-source-apply"]) " class=\"ud-primary\">" (if cur "Apply" "Add") "</button>"
              "<button data-src-run" (gadget ["design-source-run"]) ">Run</button>"
              (when cur (str "<button data-src-remove" (gadget ["design-source-remove"]) " class=\"ud-danger\">remove</button>"))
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
                             "<input data-slot-value=\"" (esc s) "\"" (value-gadget ["design-slot-value" s]) " value=\"" (esc (get slots s)) "\" placeholder=\"starts empty — or an object's id, or a value\" />"
                             ;; what it holds: its type (a view's object is what the view presents)
                             (let [held (get (get draft "slot-types") s)]
                               (if (and (= s "object") (get draft "presents"))
                                 (str "<span class=\"ud-doc\">" (esc (or held "")) "</span>")
                                 (str "<select data-slot-type=\"" (esc s) "\"" (value-gadget ["design-slot-type" s]) " title=\"what the slot holds\">"
                                      "<option value=\"\">holds anything</option>"
                                      (str/join (for [t (type-names)]
                                                  (str "<option value=\"" (esc t) "\"" (when (= t held) " selected") ">"
                                                       (esc t) "</option>")))
                                      ;; a slot that holds a sequence (a path), as the document says it
                                      (when (and held (str/starts-with? held "["))
                                        (str "<option value=\"" (esc held) "\" selected>a path of "
                                             (esc (subs held 1 (dec (count held)))) "</option>"))
                                      "</select>")))
                             "<button data-slot-remove=\"" (esc s) "\"" (gadget ["design-slot-remove" s]) " class=\"ud-danger\">✕</button></div>"
                             ;; drawn on another object than the one it keeps (the one the
                             ;; designer was opened on): said, and kept only when asked
                             (let [on (get-in @ud [:given s])]
                               (when (and on (not= (pr-str on) (get slots s)))
                                 (str "<div class=\"ud-slot ud-given\"><span class=\"ud-doc\">drawn here on <code>" (esc on)
                                      "</code>, the object it was opened on</span>"
                                      "<button data-slot-example=\"" (esc s) "\"" (gadget ["design-slot-example" s]) " title=\"Keep this object as what the slot starts with: a view's example\">"
                                      "keep it</button></div>"))))))
            "<div class=\"ud-slot\"><input id=\"ud-slot-new\" placeholder=\"a new slot's name\" /><button data-slot-add" (gadget ["design-slot-add"]) ">add</button></div>"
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
                    "<textarea data-key=\"" k "\"" (value-gadget ["design-key" k]) " rows=\"" (if (= k "types") 2 6) "\" spellcheck=\"false\">"
                    (esc (or (get keys k) "")) "</textarea>")))))

      (pane!
       el
       (str "<textarea id=\"ud-edn\" rows=\"28\" spellcheck=\"false\">" (esc source) "</textarea>"
            "<div class=\"ud-actions\"><button data-edn-apply" (gadget ["design-edn-apply"]) " class=\"ud-primary\">Apply</button></div>")))))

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
              "<button data-accept" (gadget ["design-accept"]) " class=\"ud-primary\">Accept</button>"
              "<button data-discard" (gadget ["design-discard"]) ">Discard</button></div>"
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
  (let [{:keys [source saved trying? proposal]} @ud
        draft    (:draft @ud)
        problems (get draft "problems")
        dirty?   (not= source saved)
        canvas   ($ "#ud-canvas")]
    (status! (cond (seq problems) (str (count problems) " problem" (when (> (count problems) 1) "s"))
                   dirty?         "unsaved changes"
                   :else          "saved")
             (seq problems))
    ;; what the bar's commands can do now, and that the copy is being tried
    (client/mode-holds! (holds))
    (some-> ($ ".ud-bar [data-key=\"designer-try\"]") (.setAttribute "aria-pressed" (str (boolean trying?))))
    (dom/class! canvas "ud-designing" (not trying?))
    (dom/class! canvas "ud-proposed" (some? proposal))
    (draw-proposal!)
    (draw-canvas! canvas)
    (publish!)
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
     (-> (client/busy! ; the page's doing: `when-drawn` covers a preview drawn
          (dom/post-json (dom/api "ui-draft")
                         {:source before
                          :commands commands
                          ;; what it is drawn on: the object in hand, and — tried —
                          ;; what has been chosen since
                          :state (merge (:given @ud) (when (:trying? @ud) (:state @client/rt)))}))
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

(defn- saved-message
  "What the status line says of a save: the problems and the warnings counted
  apart, as `ui --check` counts them (a warning stops nothing, and is not shown
  as an error)."
  [problems warnings]
  (let [said (cond-> []
               (pos? problems) (conj (str problems " problem(s)"))
               (pos? warnings) (conj (str warnings " warning(s)")))]
    (if (seq said) (str "saved, with " (str/join ", " said)) "saved")))

;; what the bar's commands do (the effects of `commands`)

(defn- undo! []
  (when (seq (:undo @ud))
    (swap! ud (fn [m] (-> m (update :redo conj (:source m)) (assoc :source (peek (:undo m))) (update :undo pop))))
    (apply! [] false)))

(defn- redo! []
  (when (seq (:redo @ud))
    (swap! ud (fn [m] (-> m (update :undo conj (:source m)) (assoc :source (peek (:redo m))) (update :redo pop))))
    (apply! [] false)))

(defn- try!
  "Hand the canvas to the ordinary interaction, on the working copy — or, tried,
  take it back to design."
  []
  (swap! ud update :trying? not)
  (draw!))

(defn- save! []
  (-> (dom/post-json (dom/api "ui-save") {:name (:name @ud) :source (:source @ud)})
      (.then (fn [out]
               (swap! ud assoc :saved (:source @ud))
               (draw!)
               (let [n (or (get out "problems") 0)]
                 (status! (saved-message n (or (get out "warnings") 0)) (pos? n)))))
      (.catch (fn [e] (status! (.-message e) true)))))

(defn- close!
  "Leave the designer for the address it closes onto. With changes unsaved it
  is asked about first, in a sheet like any other question (never the browser's
  own confirm())."
  [at]
  (let [href (:close @ud)]
    (if (= (:source @ud) (:saved @ud))
      (dom/navigate! href)
      (-> (client/ask! {:title "Close the designer"
                        :html  "<p>The working copy has changes that are not saved. Leave without saving them?</p>"
                        :ok    "Leave without saving"}
                       at)
          (.then (fn [_]
                   ;; left on purpose: nothing more to warn about
                   (swap! ud assoc :saved (:source @ud))
                   (dom/navigate! href)))
          (.catch (fn [_] nil))))))

(client/effect! "designer-undo"  (fn [_ _] (undo!) false))
(client/effect! "designer-redo"  (fn [_ _] (redo!) false))
(client/effect! "designer-try"   (fn [_ _] (try!) false))
(client/effect! "designer-save"  (fn [_ _] (save!) false))
(client/effect! "designer-close" (fn [_ at] (close! at) false))

;; ------------------------------------------------------------- the edits
;;
;; Everything else the designer does is a command too, run by the one command
;; loop as any gadget's is (`edit-commands`, in the designer's mode with the
;; bar's): an outline row, a palette chip, a tab, a field of the pane names its
;; command (data-command; data-value-command where it is a value that changes)
;; and the loop runs it — the designer has no listener that decides what a click
;; or a change means. What a command does to the document is, as ever, an edit
;; command posted with the working text (`apply!`); the rest only changes what
;; the designer shows (a selection, a pane, a side).

(declare ask!)

(defn- selected-node [] (some-> (:selected @ud) node-at))

(defn- then-select [promise p]
  (.then promise (fn [ok?] (when ok? (select! p)))))

(defn- add!
  "Place a component: into the selected container, else after the selected
  node, else at the end (`target`); what was added is selected."
  [tag]
  (let [[parent index] (target)
        before (count (get (node-at parent) "children"))]
    (then-select (apply! [["add-node" parent index tag]]) (conj parent (or index before)))))

(defn- move!
  "Move the selected node `by` places among its siblings."
  [by]
  (when-let [path (not-empty (get (selected-node) "path"))]
    (let [parent (vec (butlast path))
          i      (peek path)
          to     (+ i by)]
      (when (< -1 to (count (get (node-at parent) "children")))
        ;; move-node takes the index among the siblings as they stand
        (then-select (apply! [["move-node" path parent (if (> to i) (inc to) to)]]) (conj parent to))))))

(defn- move-out!
  "Move the selected node out of its container, to after it."
  []
  (let [path (get (selected-node) "path")]
    (when (>= (count path) 2)
      (let [parent (vec (butlast path))
            grand  (vec (butlast parent))
            at     (inc (peek parent))]
        (then-select (apply! [["move-node" path grand at]]) (conj grand at))))))

(defn- set-prop!
  "Give a property of the selected node the value a control holds (`at`: a
  number where the control is one's; nothing clears it)."
  [prop v at]
  (when-let [n (selected-node)]
    (apply! [["set-prop" (get n "path") prop
              (cond (= "" v) nil
                    (and at (= "number" (.-type at))) (js/Number v)
                    :else v)]])))

(def ^:private edits
  "The designer's edits: name -> [what it does, its arguments, (fn [args at])].
  An argument arrives as the command loop binds it; `plain` and `text` read it."
  (let [plain client/plain
        text  client/value-text]
    {"design-select"        ["Select a component of the layout" ["path"]
                             (fn [[path] _] (select! (read-path (str (plain path)))))]
     "design-add"           ["Place a component" ["component"]
                             (fn [[tag] _] (add! (str (plain tag))))]
     "design-move"          ["Move the selected component among its siblings" ["by"]
                             (fn [[by] _] (move! (js/Number (plain by))))]
     "design-move-out"      ["Move the selected component out of its container" []
                             (fn [_ _] (move-out!))]
     "design-wrap"          ["Put the selected component in a container" ["container"]
                             (fn [[in] _]
                               (when-let [path (get (selected-node) "path")]
                                 (then-select (apply! [["wrap-node" path (str (plain in))]]) (conj path 0))))]
     "design-remove"        ["Remove the selected component" []
                             (fn [_ _]
                               (when-let [path (get (selected-node) "path")]
                                 (swap! ud assoc :selected nil)
                                 (apply! [["remove-node" path]])))]
     "design-set-prop"      ["Set a property of the selected component" ["property" "value"]
                             (fn [[prop value] at] (set-prop! (str (plain prop)) (text value) at))]
     "design-set-text"      ["Set the selected component's text" ["value"]
                             (fn [[value] _]
                               (when-let [n (selected-node)]
                                 (apply! [["set-text" (get n "path")
                                           (vec (remove str/blank? (str/split-lines (text value))))]])))]
     ;; a change to the document as an edit command itself (what a drop makes)
     "design-edit"          ["Change the document by an edit command" ["command"]
                             (fn [[command] _]
                               (swap! ud assoc :selected nil)
                               (apply! [(vec (plain command))]))]
     "design-pane"          ["Show a pane of the properties" ["pane"]
                             (fn [[pane] _] (swap! ud assoc :pane (str (plain pane))) (draw-pane!))]
     "design-source"        ["Show a source in the Sources pane" ["source"]
                             (fn [[source] _] (swap! ud assoc :source-name (not-empty (str (plain source)))) (draw-pane!))]
     "design-source-apply"  ["Add the source the Sources pane holds, or change it" []
                             (fn [_ _]
                               (let [name (str/trim (.-value ($ "#ud-src-name")))]
                                 (.then (apply! [["set-source" name (.-value ($ "#ud-src-query")) (.-value ($ "#ud-src-inputs"))]])
                                        (fn [ok?] (when ok? (swap! ud assoc :source-name name) (draw-pane!))))))]
     "design-source-run"    ["Run the query the Sources pane holds" [] (fn [_ _] (run-source!))]
     "design-source-remove" ["Remove the source shown" []
                             (fn [_ _]
                               (let [name (:source-name @ud)]
                                 (swap! ud assoc :source-name nil)
                                 (apply! [["remove-source" name]])))]
     "design-dig"           ["Dig from the object named" []
                             (fn [_ _]
                               (let [ref (str/trim (.-value ($ "#ud-dig-ref")))]
                                 (when (seq ref) (dig! ref []))))]
     ;; (the reference followed is what the gadget shows: its attribute, its direction)
     "design-dig-into"      ["Dig into what a reference leads to" ["object"]
                             (fn [[ref] at]
                               (dig! (str (plain ref))
                                     (conj (vec (get-in @ud [:dig :steps]))
                                           {"attr" (dom/data at "dig-attr") "dir" (dom/data at "dig-dir")
                                            "title" (.-textContent at) "ref" (str (plain ref))})))]
     "design-dig-back"      ["Go back along the path dug" ["steps"]
                             (fn [[n] _]
                               (let [n     (js/Number (plain n))
                                     steps (vec (take n (get-in @ud [:dig :steps])))]
                                 (dig! (if (zero? n) (get-in @ud [:dig :root]) (get (peek steps) "ref")) steps)))]
     "design-dig-source"    ["Make the path to an attribute a source" ["attribute" "direction" "from"]
                             (fn [[attr dir from] _] (dig-source! (str (plain attr)) (str (plain dir)) (str (plain from))))]
     "design-full"          ["Show the whole designer" []
                             (fn [_ _]
                               (swap! ud assoc :prompt-first? false)
                               (dom/class! (dom/mount ".ud") "ud-prompt-first" false))]
     ;; a side of the designer folded away, or brought back: the canvas has the room
     "design-side"          ["Show or fold away a side of the designer" ["side"]
                             (fn [[side] _] (side! (str (plain side)) nil))]
     "design-slot-add"      ["Add the slot named in the State pane" []
                             (fn [_ _] (apply! [["set-slot" (str/trim (.-value ($ "#ud-slot-new"))) ""]]))]
     "design-slot-remove"   ["Remove a slot" ["slot"]
                             (fn [[slot] _] (apply! [["remove-slot" (str (plain slot))]]))]
     ;; the object in hand kept as what the slot starts with (a view's example)
     "design-slot-example"  ["Keep the object in hand as what a slot starts with" ["slot"]
                             (fn [[slot] _]
                               (let [slot (str (plain slot))]
                                 (when-let [v (get-in @ud [:given slot])]
                                   (apply! [["set-slot" slot (pr-str v)]]))))]
     "design-slot-value"    ["Set what a slot starts with" ["slot" "value"]
                             (fn [[slot value] _] (apply! [["set-slot" (str (plain slot)) (text value)]]))]
     "design-slot-type"     ["Say what a slot holds" ["slot" "type"]
                             (fn [[slot type] _] (apply! [["set-slot-type" (str (plain slot)) (text type)]]))]
     "design-key"           ["Set the document's commands, translators or types" ["key" "value"]
                             (fn [[k value] _] (apply! [["set-key" (str (plain k)) (text value)]]))]
     "design-edn-apply"     ["Take the EDN pane's text as the document" []
                             (fn [_ _] (apply! [["replace" (.-value ($ "#ud-edn"))]]))]
     ;; a proposal accepted is one undoable change, like any other
     "design-accept"        ["Accept the model's proposal" []
                             (fn [_ _]
                               (when (:proposal @ud)
                                 (settle! "accepted")
                                 (swap! ud (fn [{:keys [proposal source] :as m}]
                                             (-> m
                                                 (update :undo conj source)
                                                 (assoc :redo [] :source (get proposal "source") :draft proposal :selected nil)
                                                 (dissoc :proposal))))
                                 (draw!)))]
     "design-discard"       ["Discard the model's proposal" []
                             (fn [_ _]
                               (when (:proposal @ud) (settle! "discarded"))
                               (swap! ud dissoc :proposal)
                               (draw!))]
     "design-ask"           ["Ask the model chosen for the change the prompt holds" []
                             (fn [_ _] (ask! (str/trim (.-value ($ "#ud-prompt")))))]}))

(def ^:private edit-commands
  "The designer's edits as commands of its table: each a gadget's own
  (unlisted: it acts on what the designer shows, and is not run by name)."
  (into {} (for [[name [doc args _]] edits]
             [name {"doc" doc "args" (mapv (fn [a] [a "any"]) args) "unlisted" true
                    "do" [(into [name] args)]}])))

(doseq [[name [_ _ f]] edits]
  (client/effect! name (fn [args at] (f args at) false)))

(defn- on-canvas-click
  "The canvas, in design mode, is a picture: nothing on it acts, and it is no
  part of what the command loop hears. A click there selects the node it is in
  — the command, issued here — and nothing on it navigates."
  [ev]
  (when-not (:trying? @ud)
    (let [t (.-target ev)]
      (cond
        (dom/closest t "#ud-canvas .ui-node")
        (do (.preventDefault ev)
            (.stopPropagation ev)
            (client/run-command! ["design-select" (dom/data (dom/closest t "#ud-canvas .ui-node") "path")]))

        (dom/closest t "#ud-canvas a")
        (do (.preventDefault ev) (.stopPropagation ev))))))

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
        (client/run-command! ["design-edit" command])))))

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
                       ;; where closing goes: the UI it was opened over, as it was left;
                       ;; else the UI designed (a view: on the object it was designed on)
                       :close (or back
                                  (str (dom/ui-href name)
                                       (when (and (view-tag name) (not (str/blank? object))) (str "?object=" (enc object)))))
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
                 (bar-part "ud-group" "Undo and redo" ["design-history"])
                 (bar-part "ud-try" "Try it" ["design-try"])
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
                 "<button id=\"ud-full\"" (gadget ["design-full"]) " title=\"Outline, palette, sources, state\">show the designer</button>"
                 "<span class=\"ud-group ud-sides\">"
                 "<button data-side=\"left\"" (gadget ["design-side" "left"]) " aria-pressed=\"" (side-shown? "left") "\" title=\"The outline and the components\">outline</button>"
                 "<button data-side=\"right\"" (gadget ["design-side" "right"]) " aria-pressed=\"" (side-shown? "right") "\" title=\"The selected component, the sources, the state\">properties</button></span>"
                 ;; saving, closing and — the frame's own, last — every command by name
                 (bar-part "ud-tools" "Commands" ["design" toolbar/frame-group])
                 "</div>"
                 "<div id=\"ud-proposal\" class=\"ud-proposal\" hidden></div>"
                 "<div class=\"ud-body\">"
                 "<aside class=\"ud-left\"><h3>Outline</h3>"
                 "<div id=\"ud-outline\" data-follows=\"" (designing/source :outline) "\" data-rows=\"design-outline\"></div>"
                 "<h3>Components</h3>"
                 "<div id=\"ud-palette\" data-follows=\"" (designing/source :components) "\" data-rows=\"design-palette\"></div></aside>"
                 "<section class=\"ud-canvas\"><div id=\"ud-canvas\"></div></section>"
                 "<aside class=\"ud-right\"><div class=\"ud-tabs\">"
                 (str/join (for [[pane label] [["node" "Component"] ["sources" "Sources"] ["dig" "Dig"] ["state" "State"] ["edn" "EDN"]]]
                             (str "<button data-pane=\"" pane "\"" (gadget ["design-pane" pane]) ">" label "</button>")))
                 "</div><div id=\"ud-pane\"></div></aside></div></div>"))
           (let [el (dom/mount ".ud")]
             (dom/on! el "click" on-canvas-click)
             (dom/on! el "dragstart" on-dragstart)
             (dom/on! el "dragover" on-dragover)
             (dom/on! el "drop" on-drop)
             (dom/on! el "dragend" on-dragend))
           (dom/on! ($ "#ud-ask") "submit"
                    (fn [ev]
                      (.preventDefault ev)
                      (client/run-command! ["design-ask"])))
           ;; the designer's commands are in force from here until it is left
           (client/mode! {"commands" (merge commands edit-commands)} (holds) here?)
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
                                      "over" (some? (:box @ud)) "close" (:close @ud)
                                      "trying" (boolean (:trying? @ud))))))
