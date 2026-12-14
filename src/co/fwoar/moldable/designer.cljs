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
  and run by the one command loop: those that name a toolbar group are the
  frame's toolbar's items while it is shown (`commands`), and every row, chip,
  tab, button and field of its panes is a
  gadget naming one (`edits`). It has no listener that decides what a click or
  a change means — only the canvas's, which issues `design-select`, and the
  drag's, which issues `design-edit`. (The prompt is a gadget too: its form
  names `design-ask`, which the loop issues when it is submitted.) The
  working copy is said as live relations (co.fwoar.moldable.designing), which
  the outline and the palette follow; every property comes drawn through
  :edit with the draft."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.grid]
            [co.fwoar.moldable.route :as route]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc enc]]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.live :as live]
            [co.fwoar.moldable.ui :as ui]))

(defonce ^{:doc "The working copy: :name, :source (its text now) and :saved (as
  last saved), :draft (the server's last answer: html, problems, outline,
  sources, slots, keys, table, state), :vocab (the components), :undo / :redo
  (texts), :history (the requests to a model), :can-save?, :proposal (a model's
  answer: the draft with its commands applied, plus \"commands\" and \"model\"),
  :frame (the frame's document), :given (the state
  the working copy is drawn in that the document does not hold: the object an
  existing view was opened on), :canvas (how the canvas was last drawn: :design
  or :try), and — opened in the place of the UI it was reached from — :box (the element it
  is in) and :back (that UI's address, which closing returns to). What the
  frame shows of the designer — the pane, the node selected, the source shown,
  whether it is tried, which sides are shown, prompt first, how the copy stands,
  a request under way, the models — is not here: it is the frame's state, held
  by the command loop as the mode's (`frame`)."}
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
;; force over the frame's own, and the frame's own toolbar holds those that name a
;; group (co.fwoar.moldable.toolbar) — the designer draws no bar. Each says when it
;; applies: one that depends on the working copy (something to undo, something to
;; save) or on what the designer shows (being tried, a side folded away) is
;; conditional, and the designer answers for it after each drawing (`holds`). Where
;; a switch has two states it is two commands, one applying in each — Try It and
;; Design, Hide Outline and Show Outline — so the bar says what a click will do.
;; The groups sort as the bar has them: the history, trying, the view, the work.
;;
;; Those that only change what the frame shows (trying, the sides, prompt first)
;; set the frame's state, as a UI's commands set its state: the frame is the mode's
;; own document, its state held by the loop beside the state of the copy tried on
;; the canvas (co.fwoar.moldable.client/mode!), and drawn again from it.

(def ^:private commands
  "The designer's own commands, as a command table says them."
  {"designer-undo"  {"doc" "Undo" "args" [] "do" [["designer-undo"]] "tested" true
                     "toolbar" "design-edits" "label" "Undo" "short-label" "↶"
                     "symbol" "arrow.uturn.backward" "order" 10}
   "designer-redo"  {"doc" "Redo" "args" [] "do" [["designer-redo"]] "tested" true
                     "toolbar" "design-edits" "label" "Redo" "short-label" "↷"
                     "symbol" "arrow.uturn.forward" "order" 20}
   "designer-try"   {"doc" "Use the UI as a reader would, on the working copy" "args" [] "do" [["set" "trying" true]] "tested" true
                     "toolbar" "design-try" "label" "Try It" "symbol" "play" "order" 10}
   "designer-design" {"doc" "Go back to designing the working copy" "args" [] "do" [["set" "trying" false]] "tested" true
                      "toolbar" "design-try" "label" "Design" "symbol" "pencil.and.outline" "order" 20}
   "designer-hide-outline"    {"doc" "Fold away the outline and the components" "args" [] "do" [["set" "left" false]] "tested" true
                               "toolbar" "design-view" "label" "Hide Outline" "symbol" "sidebar.left" "order" 10}
   "designer-show-outline"    {"doc" "Show the outline and the components" "args" [] "do" [["set" "left" true]] "tested" true
                               "toolbar" "design-view" "label" "Show Outline" "symbol" "sidebar.left" "order" 10}
   "designer-hide-properties" {"doc" "Fold away the selected component, the sources, the state" "args" [] "do" [["set" "right" false]] "tested" true
                               "toolbar" "design-view" "label" "Hide Properties" "symbol" "sidebar.right" "order" 20}
   "designer-show-properties" {"doc" "Show the selected component, the sources, the state" "args" [] "do" [["set" "right" true]] "tested" true
                               "toolbar" "design-view" "label" "Show Properties" "symbol" "sidebar.right" "order" 20}
   "designer-full"  {"doc" "Show the whole designer: the outline, the palette, the sources, the state" "args" [] "do" [["set" "prompt-first" false]] "tested" true
                     "toolbar" "design-view" "label" "Show the Designer" "symbol" "rectangle.split.3x1" "order" 30}
   "designer-save"  {"doc" "Save the working copy" "args" [] "do" [["designer-save"]] "tested" true
                     "toolbar" "design-work" "label" "Save" "symbol" "square.and.arrow.down" "order" 10}
   "designer-close" {"doc" "Close the designer" "args" [] "do" [["designer-close"]]
                     "toolbar" "design-work" "label" "Close" "symbol" "xmark" "order" 20}})

(declare side-open? frame)

(defn- holds
  "Which of the designer's conditional commands apply as it stands: {name true}.
  Prompt first, there is only the prompt and the result: the rest — the history,
  trying, the sides — is a click away (Show the Designer)."
  []
  (let [{:keys [source saved undo redo can-save?]} @ud
        trying?       (true? (frame "trying"))
        prompt-first? (true? (frame "prompt-first"))
        full? (not prompt-first?)
        side  (fn [s hide show] (when full? (if (side-open? s) hide show)))]
    (cond-> {}
      (and full? (seq undo)) (assoc "designer-undo" true)
      (and full? (seq redo)) (assoc "designer-redo" true)
      (and full? trying?) (assoc "designer-design" true)
      (and full? (not trying?)) (assoc "designer-try" true)
      (side "left" true false) (assoc "designer-hide-outline" true)
      (side "left" false true) (assoc "designer-show-outline" true)
      (side "right" true false) (assoc "designer-hide-properties" true)
      (side "right" false true) (assoc "designer-show-properties" true)
      prompt-first? (assoc "designer-full" true)
      (and can-save? (not= source saved)) (assoc "designer-save" true))))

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

;; The frame's state: what the frame (the document `designer`) shows of the
;; designer, slot by slot as its :ui/state names them. The command loop holds it,
;; as the state of the page's mode (co.fwoar.moldable.client/mode!): the
;; commands that change only what is shown set it (`set`), and the frame is drawn
;; again from it (`frame-drawn!`); what the designer says of itself — how the copy
;; stands, a request under way — it puts there (`frame!`) and draws.

(defn- frame "What the frame's state holds in `slot`." [slot] (get (client/mode-state) slot))

(defn- frame!
  "Put values in the frame's state (slot value ...), without drawing it."
  [& kvs]
  (client/mode-state! #(apply assoc % kvs)))

(defn- selected
  "The path of the node selected, or nil. (The frame holds it as text, the
  root's being the empty text, which a `set` keeps: `design-select`.)"
  []
  (some-> (frame "selected") read-path))


(defn- here?
  "Is the designer still what is shown? (An answer that arrives after it has
  gone is dropped.)"
  []
  (boolean (and (get (dom/current) "design") (dom/mount ".ud"))))

(declare draw-frame!)

(defn- status!
  "Say how the working copy stands, in the head line: state the frame holds."
  [text bad?]
  (frame! "status" text "bad" (boolean bad?))
  (draw-frame!))

;; --------------------------------------------------------------------- drawing

(defn- side-key [side] (str "moldable.designer." side))

(defn- side-open?
  "Is a side of the designer shown (\"left\": the outline and the components;
  \"right\": the selected component, the sources, the state)? The frame's state,
  which the bar's commands set."
  [side]
  (not (false? (frame side))))

(defn- side-shown?
  "Whether a side starts shown: as it was left, else where the window has room
  for it beside the canvas."
  [side]
  (let [kept (try (.getItem js/localStorage (side-key side)) (catch :default _ nil))]
    (case kept
      "1" true
      "0" false
      (>= (.-innerWidth js/window) 1000))))

(defn- remember-sides!
  "Remember, here, for the next time, a side shown or folded away otherwise than
  it would start."
  []
  (doseq [side ["left" "right"]
          :let [shown? (side-open? side)]
          :when (not= shown? (side-shown? side))]
    (try (.setItem js/localStorage (side-key side) (if shown? "1" "0")) (catch :default _ nil))))

;; The outline and the palette are followers of the working copy
;; (co.fwoar.moldable.designing): the designer says the copy's relations as live
;; sources after each drawing, and each of the two is drawn again from its rows
;; by its difference from the last drawing — so a kind of component opened in
;; the palette stays open, and a row keeps its element while it does not change.

(live/drawer! "design-outline" (fn [rows _] (designing/outline-html rows)))
(live/drawer! "design-palette" (fn [rows _] (designing/palette-html rows)))


;; The panes' followers, as a document draws them (the components :design-problems
;; … of co.fwoar.moldable.designing): what one shows besides its rows it says on its
;; hook — the source shown, the live names of what else it reads (the types a slot
;; may hold, the node's fields, what the store says of what was dug).
(defn- read-live [el attr] (get @live/live (dom/data el attr)))

(live/drawer! "design-problems" (fn [rows _] (designing/problems-html rows)))
(live/drawer! "design-sources" (fn [rows el] (designing/sources-html rows (not-empty (dom/data el "shown")))))
(live/drawer! "design-slots" (fn [rows el] (designing/slots-html rows (map first (read-live el "types")))))
(live/drawer! "design-keys" (fn [rows _] (designing/keys-html rows)))
;; the whole State pane: the slots it follows, then the interaction's parts, read by
;; the names its hook says (data-keys, data-types)
(live/drawer! "design-state" (fn [rows el] (designing/state-html rows (read-live el "keys") (map first (read-live el "types")))))
;; the Component pane of the node selected, Dig, EDN
(live/drawer! "design-node" (fn [rows el] (if (seq rows) (designing/node-html (first rows) (read-live el "fields")) "")))
(live/drawer! "design-dig" (fn [rows el] (designing/dig-html rows (read-live el "attributes") (read-live el "slots"))))
(live/drawer! "design-edn" (fn [rows _] (designing/edn-html rows)))

(defn- relations
  "The working copy as relations (co.fwoar.moldable.designing/relations), with
  what the designer holds beside it: the working text, what was dug."
  []
  (designing/relations (:draft @ud) (:vocab @ud) (selected) (:given @ud)
                       {:source (:source @ud) :dig (:dig @ud)}))

(defn- publish!
  "Say the working copy as it stands to whatever follows it: its relations, each
  under its live name (`designing/source`), what a follower reads beside its own
  before what it follows (`designing/published`)."
  []
  (let [rel (relations)]
    (doseq [relation designing/published]
      (live/publish! (designing/source relation) (get rel relation)))))

(defn- slot-refs
  "The slots that hold an object, as [slot ref]."
  []
  (designing/slot-refs (:slots (relations))))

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

(declare refresh!)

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
               (refresh!)))
      (.catch (fn [e]
                (swap! ud update :dig assoc :error (.-message e) :loading nil)
                (refresh!)))))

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
                   (frame! "shown" name)
                   (status! (str "added the source " name ": place a component and give it this source") false)))))))

(defonce ^:private empty-graph (delay {:db (d/empty-db) :schema {}}))

(defn- frame-state
  "The state the frame (the document `designer`) is drawn with: its own
  (`state`, {slot value}), and what it shows of the working copy — what is
  designed, a proposal — read from the copy as it is drawn."
  [state]
  (let [{:keys [name proposal]} @ud]
    (assoc (into {} (for [[k v] state] [(keyword k) v]))
           :name     (if-let [tag (view-tag name)] (str "view · " tag) name)
           :proposal (when proposal (select-keys proposal ["commands" "model" "problems"])))))

(defn- frame-html
  "The frame drawn from its document in `state` (its own; the frame's state
  as the loop holds it, unless given), as the framework's renderer draws any
  document — here, in the browser — and without the root a UI is drawn in: the
  frame is what the main region holds."
  [& [state]]
  (let [html (:html (ui/render @empty-graph (:frame @ud) {:state (frame-state (or state (client/mode-state)))}))
        open "<div class=\"ui-root\">"]
    (if (and (str/starts-with? html open) (str/ends-with? html "</div>"))
      (subs html (count open) (- (count html) (count "</div>")))
      html)))

(def ^:private kept
  "What of the frame is another drawing's — the canvas (the working copy), the
  pane and the followers (drawn from the relations they follow): the frame says
  only their attributes."
  "#ud-canvas, [data-follows]")

(defn- draw-frame!
  "Draw the frame again by its difference from the last drawing: what the state
  changed, and nothing else."
  []
  (when-let [el (and (:frame @ud) (client/mode-state) (or (:box @ud) (dom/mount)))]
    (when (dom/mount ".ud")
      (dom/draw! el (frame-html) {:keep kept}))))

(defn- after-pane!
  "What the pane shown starts once it is drawn: a source with no inputs is run
  as a table; Dig, the first time, starts from the object this UI holds."
  []
  (case (frame "pane")
    "sources" (let [cur (first (filter #(= (frame "shown") (first %)) (:sources (relations))))]
                (when (and cur (str/blank? (nth cur 2)))
                  (run-source!)))
    "dig"     (when (and (nil? (:dig @ud)) (seq (slot-refs)))
                (dig! (second (first (slot-refs))) []))
    nil))

(defn- refresh!
  "The frame drawn again with the state as it stands, the relations published
  (so the pane, whichever it follows, is drawn from its rows), and what the pane
  starts."
  []
  (draw-frame!)
  (publish!)
  (after-pane!))

(declare draw-canvas!)

(defn- frame-drawn!
  "The frame drawn again from its state, as a command of the mode's has set it
  (the node selected, a pane, a source shown, trying, a side, prompt first): the bar's switches
  turned over, the frame by its difference, the canvas as it is now to be
  shown, the relations published and what the pane starts. A side shown
  otherwise than it would start is remembered."
  [_]
  (remember-sides!)
  (client/mode-holds! (holds))
  (draw-frame!)
  (some-> ($ "#ud-canvas") draw-canvas!)
  (publish!)
  (after-pane!))

(defn- draw-canvas!
  "Draw the working copy on the canvas. It is drawn again by its difference
  from the last drawing (`dom/draw!`), never put in whole over one: what did
  not change keeps its elements — the focus, where a box is scrolled to, a graph
  being dragged — and what goes is evicted, so a graph's simulation is stopped
  rather than left running on elements no longer on the page. Only between
  designing and trying is it put in whole (`dom/put!`, which evicts too): the
  one is a picture, the other the UI running."
  [canvas]
  (let [{:keys [source name proposal draft]} @ud
        trying?  (true? (frame "trying"))
        selected (selected)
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
  (let [{:keys [source saved]} @ud
        draft    (:draft @ud)
        problems (get draft "problems")
        dirty?   (not= source saved)]
    (frame! "status" (cond (seq problems) (str (count problems) " problem" (when (> (count problems) 1) "s"))
                           dirty?         "unsaved changes"
                           :else          "saved")
            "bad" (boolean (seq problems)))
    ;; what the bar's commands can do now
    (client/mode-holds! (holds))
    ;; the frame: the head line, the proposal, the canvas's classes, the tabs, what the pane follows
    (draw-frame!)
    (draw-canvas! ($ "#ud-canvas"))
    (publish!)
    (after-pane!)))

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
                          :state (merge (:given @ud) (when (true? (frame "trying")) (:state @client/rt)))}))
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
                (when (and (selected) (not (node-at (selected))))
                  (frame! "selected" nil))
                (draw!)
                true))))
         (.catch (fn [e] (status! (.-message e) true) false))))))

(defn- select! [path]
  (frame! "selected" (path-key path) "pane" "node")
  (draw!))

(defn- target
  "Where a new component goes: into the selected container, else after the
  selected node, else at the end of the root -> [parent-path index]."
  []
  (let [n (some-> (selected) node-at)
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

(defn- selected-node [] (some-> (selected) node-at))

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
  "Give a property of the selected node the value a control holds (`at`: the
  :edit whose view holds it — a number where the control is one's; nothing
  clears it)."
  [prop v at]
  (when-let [n (selected-node)]
    ;; (the element that holds the value: `at` itself where it carries the :edit's
    ;; command, else the one inside the :edit's wrapper)
    (let [control (if (and at (dom/matches? at "[data-live]")) at (or ($ at "[data-live]") at))]
      (apply! [["set-prop" (get n "path") prop
                (cond (= "" v) nil
                      (and control (= "number" (.-type control))) (js/Number v)
                      :else v)]]))))

(def ^:private edits
  "The designer's edits: name -> [what it does, its arguments, (fn [args at])].
  An argument arrives as the command loop binds it; `plain` and `text` read it."
  (let [plain client/plain
        text  client/value-text]
    {"design-add"           ["Place a component" ["component"]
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
                                 (frame! "selected" nil)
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
                               (frame! "selected" nil)
                               (apply! [(vec (plain command))]))]
     "design-source-apply"  ["Add the source the Sources pane holds, or change it" []
                             (fn [_ _]
                               (let [name (str/trim (.-value ($ "#ud-src-name")))]
                                 (.then (apply! [["set-source" name (.-value ($ "#ud-src-query")) (.-value ($ "#ud-src-inputs"))]])
                                        (fn [ok?] (when ok? (frame! "shown" name) (refresh!))))))]
     "design-source-run"    ["Run the query the Sources pane holds" [] (fn [_ _] (run-source!))]
     "design-source-remove" ["Remove the source shown" []
                             (fn [_ _]
                               (let [name (not-empty (frame "shown"))]
                                 (frame! "shown" nil)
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
                                 (frame! "selected" nil)
                                 (swap! ud (fn [{:keys [proposal source] :as m}]
                                             (-> m
                                                 (update :undo conj source)
                                                 (assoc :redo [] :source (get proposal "source") :draft proposal)
                                                 (dissoc :proposal))))
                                 (draw!)))]
     "design-discard"       ["Discard the model's proposal" []
                             (fn [_ _]
                               (when (:proposal @ud) (settle! "discarded"))
                               (swap! ud dissoc :proposal)
                               (draw!))]
     ;; (the prompt is a gadget: submitted, its form issues this with what it holds)
     "design-ask"           ["Ask the model chosen for the change the prompt holds" ["request"]
                             (fn [[request] _] (ask! (str/trim (str (plain request)))))]}))

(def ^:private edit-commands
  "The designer's edits as commands of its table: each a gadget's own
  (unlisted: it acts on what the designer shows, and is not run by name). Those
  that only choose what the frame shows — the node selected, a pane, a source
  in Sources — set the frame's state."
  (merge
   (into {} (for [[name [doc args _]] edits]
              [name {"doc" doc "args" (mapv (fn [a] [a "any"]) args) "unlisted" true
                     "do" [(into [name] args)]}]))
   {;; (a node's path as text, the root's the empty text: what a set keeps)
    "design-select" {"doc" "Select a component of the layout" "args" [["path" "any"]] "unlisted" true
                     "do" [["set" "selected" "path"] ["set" "pane" "node"]]}
    "design-pane"   {"doc" "Show a pane of the properties" "args" [["pane" "any"]] "unlisted" true
                     "do" [["set" "pane" "pane"]]}
    ;; (the empty name — ＋ new — is no source: a new one is written)
    "design-source" {"doc" "Show a source in the Sources pane" "args" [["source" "any"]] "unlisted" true
                     "do" [["set" "shown" "source"]]}}))

(doseq [[name [_ _ f]] edits]
  (client/effect! name (fn [args at] (f args at) false)))

(defn- on-canvas-click
  "The canvas, in design mode, is a picture: nothing on it acts, and it is no
  part of what the command loop hears. A click there selects the node it is in
  — the command, issued here — and nothing on it navigates."
  [ev]
  (when-not (true? (frame "trying"))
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
  (when (and (seq request) (not (true? (frame "asking"))))
    (let [model (some-> ($ "#ud-model") .-value)]
      (frame! "asking" true)
      (swap! ud dissoc :proposal)
      ;; (the frame draws Ask disabled while one is under way)
      (status! (str "asking " (or (not-empty model) "the model") "…") false)
      (-> (dom/post-json (dom/api "ui-prompt")
                         {:source (:source @ud) :prompt request :model model
                          :selected (selected) :state (or (:given @ud) {})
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
                   (frame! "selected" nil)
                   (swap! ud (fn [{:keys [source] :as m}]
                               (-> m
                                   (update :undo conj source)
                                   (assoc :redo [] :source (get out "source") :draft out :take-next? false))))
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
                      (frame! "asking" false)
                      (draw-frame!)))))))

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
  (when-not (true? (frame "trying"))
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

(defonce ^:private listening
  (js/WeakSet.))

(defn show
  "The designer on the UI called `name` (a new one starts from a skeleton),
  drawn in the main region by difference with what is there. `over` is given
  where it is opened in the place of the UI it was reached from, which is kept
  as it is, not shown (co.fwoar.moldable.client/set-aside!): {:box the element
  the designer is drawn in, :back that UI's address — where closing returns
  to}. Without it the designer takes the place."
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
            (-> (dom/fetch-json (dom/api "models")) (.catch (fn [_] nil)))
            ;; the frame: the framework's document `designer` (an application's own by
            ;; that name, where it has one)
            (dom/fetch-json (dom/api "ui/designer"))])
      (.then
       (fn [results]
         (let [[page listing session models frame] (array-seq results)
               can-ask? (boolean (some #{"ask"} (get session "ops")))
               params   (dom/search-params)
               object   (get params "object")
               ;; the design view is drawn in the main region: in the place of what was
               ;; there, or — molding in place — in the box set beside the UI set aside
               place!   (fn [html] (if box (dom/draw! box html) (dom/set-content! html)))]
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
                       :draft nil :undo [] :redo []
                       ;; the frame
                       :frame (ui/parse (get frame "source"))
                       ;; this session's requests to the model and what became of each:
                       ;; sent with the next Ask, so a request can build on the last
                       :history []})
           ;; the frame, drawn from its document in the state it starts in: its
           ;; document's, with what the designer finds — the models one may ask,
           ;; the sides as they were left, prompt first (?first=prompt: the
           ;; designer with only its prompt and the result, the rest a click away)
           (let [state (merge (ui/plain (:ui/state (:frame @ud)))
                              {"models" models "can-ask" can-ask?
                               "left" (side-shown? "left") "right" (side-shown? "right")
                               "prompt-first" (= "prompt" (get params "first"))})]
             (place! (frame-html state))
             ;; the designer's commands are in force from here until it is left, and
             ;; the frame's state is the mode's: held by the loop, drawn again from it
             (client/mode! {"commands" (merge commands edit-commands)} {} here?
                           {:state state :draw frame-drawn!}))
           ;; drawn by difference, the design view may be the one already there (its
           ;; address shown again): what listens on it is given it once
           (let [el (dom/mount ".ud")]
             (when-not (.has listening el)
               (.add listening el)
               (dom/on! el "click" on-canvas-click)
               (dom/on! el "dragstart" on-dragstart)
               (dom/on! el "dragover" on-dragover)
               (dom/on! el "drop" on-drop)
               (dom/on! el "dragend" on-dragend)))
           (client/mode-holds! (holds))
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
                                     (when (true? (frame "prompt-first")) (some-> ($ "#ud-prompt") .focus))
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
               (fn [] (clj->js (assoc (:draft @ud) "selected" (selected) "given" (:given @ud)
                                      "over" (some? (:box @ud)) "close" (:close @ud)
                                      "trying" (true? (frame "trying"))))))
