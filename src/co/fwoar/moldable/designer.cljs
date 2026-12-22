(ns co.fwoar.moldable.designer
  "The designer — /ui/<name>?design=1 (the wiki page moldable-ui) — as the browser
  shows it.

  A working copy of a UI document is edited here and nowhere written until
  Save. The designer never rewrites the document itself: every action — a
  palette click, an inspector field, the outline's arrows, the EDN pane — is a
  *command* (`[\"set-prop\" path prop value]`, `[\"add-node\" …]`; the table is
  co.fwoar.moldable.ui/edit-commands) posted with the current text to POST
  /api/ui-draft, which applies it, checks the result and draws it, each node of the
  layout boxed with its path. So there is one way a document changes, the server is
  the one place that gives a document its meaning, and undo is the list of texts.

  A prompt is one more way of issuing commands: POST /api/ui-prompt has a model
  answer a request with commands, which come back applied to a copy and drawn —
  a proposal, shown on the canvas with the commands listed, to accept (one undo
  step) or discard.

  **What each command does is not here**: the working copy, its history, the
  proposals, digging, what applies now and what is asked of the store are a pure
  function of the designer's state and a command (co.fwoar.moldable.working-copy/run),
  the same on a page and in a native port. This namespace holds that state, runs the
  function (`step!`) and does what it says is to be done (`perform!`): it posts, it
  draws, it listens on the canvas.

  Design mode: a click on the canvas selects the node it is in. \"Try it\" hands
  the canvas to the ordinary interaction (co.fwoar.moldable.client) on the draft.

  What the designer itself does is commands too, of a table of its own that is
  in force while it is shown (the page's *mode*: co.fwoar.moldable.client/mode!)
  and run by the one command loop: those that name a toolbar group are the
  frame's toolbar's items while it is shown, and every row, chip, tab, button and
  field of its panes is a gadget naming one. It has no listener that decides what a
  click or a change means — only the canvas's, which issues `design-select`, and the
  drag's, which issues `design-edit` — and it reads no field: what was typed is the
  command's argument, read by the loop where the pane holds it
  (co.fwoar.moldable.designing/taking-gadget). The working copy is said as live
  relations (co.fwoar.moldable.designing), which the panes follow; every property
  comes drawn through :edit with the draft."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.grid]
            [co.fwoar.moldable.route :as route]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc enc]]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.live :as live]
            [co.fwoar.moldable.ui :as ui]
            [co.fwoar.moldable.working-copy :as copy]))

(defonce ^{:doc "The designer's state, as co.fwoar.moldable.working-copy has it — but
  for what the command loop holds: the frame's state, which is the mode's, and that of
  the copy being tried, which is the running UI's (`now`)."}
  held
  (atom {}))

(defonce ^{:private true
           :doc "Where this page has the designer: :document (the frame's, parsed),
  :canvas (how the canvas was last drawn: :design or :try), and — opened in the place of
  the UI it was reached from — :box (the element it is in) and :back (that UI's address,
  which closing returns to)."}
  place
  (atom {}))

(defn- now
  "The designer's state as it stands, with what the command loop holds of it."
  []
  (assoc @held "frame" (client/mode-state) "tried" (:state @client/rt)))

(defn- here?
  "Is the designer still what is shown? (An answer that arrives after it has
  gone is dropped.)"
  []
  (boolean (and (get (dom/current) "design") (dom/mount ".ud"))))

;; --------------------------------------------------------------------- running

(declare perform!)

(defn- step!
  "Run a command of the designer's (co.fwoar.moldable.working-copy/run): take the
  state it leaves, and do what it says is to be done -> a promise of all of that,
  what was asked of the store and what its answer did included (but not what a pane
  starts of itself once it is drawn). `at` is the element
  the command came from."
  ([command] (step! command nil))
  ([command at]
   (let [{:strs [state effects]} (copy/run (now) command)]
     (reset! held (dissoc state "frame" "tried"))
     (client/mode-state! (fn [_] (get state "frame")))
     ;; (what is designed, how it stands, the request to a model: the bar's, drawn
     ;; again where they changed — co.fwoar.moldable.designing's views of commands)
     (client/commands!)
     (js/Promise.all (into-array (mapv #(perform! % at) effects))))))

;; what the designer's commands do, as effects of the command loop's
(doseq [name copy/own]
  (client/effect! name (fn [args at] (step! (into [name] (map client/plain) args) at) false)))

(defn- post!
  "Ask the store, and run `command` with what it answered."
  [path body command]
  (let [asked (dom/post-json (dom/api path) body)]
    ;; (a drawing of the copy is the page's doing: `when-drawn` covers a preview drawn)
    (-> (if (= "ui-draft" path) (client/busy! asked) asked)
        (.then (fn [out] {"answer" out}) (fn [e] {"failed" (.-message e)}))
        (.then (fn [answer] (when (here?) (step! (conj command answer)))))
        (.catch (fn [e] (when (here?) (step! ["went-wrong" (.-message e)])))))))

(defn- confirm!
  "Ask, in a sheet like any other question (never the browser's own confirm()), and
  run `command` if it is so."
  [{:strs [title question ok]} command at]
  (-> (client/ask! {:title title :html (str "<p>" (esc question) "</p>") :ok ok} at)
      (.then (fn [_] (step! command at)))
      (.catch (fn [_] nil))))

;; --------------------------------------------------------------------- drawing

(defn- side-key [side] (str "moldable.designer." side))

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
          :let [shown? (copy/side-open? (now) side)]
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

(defn- publish!
  "Say the working copy as it stands to whatever follows it: its relations, each
  under its live name (`designing/source`), what a follower reads beside its own
  before what it follows (`designing/published`)."
  []
  (let [rel (copy/relations (now))]
    (doseq [relation designing/published]
      (live/publish! (designing/source relation) (get rel relation)))))

(defn- pane-holds
  "What the pane shown holds for a command's argument: the value of the field that
  carries its name (designing/held-as), or nil."
  [argument]
  (some-> ($ (str "#ud-pane [data-live=\"" argument "\"]")) .-value))

(defn- run-source!
  "Show what a query finds, as a table in the Sources pane."
  [query]
  (when-let [out ($ "#ud-src-out")]
    (dom/html! out "<span class=\"mono g-status\">querying…</span>")
    (-> (dom/render-into! out query "table")
        (.catch (fn [e] (dom/html! out (str "<span class=\"g-err mono\">" (esc (.-message e)) "</span>")))))))

(defonce ^:private empty-graph (delay {:db (d/empty-db) :schema {}}))

(defn- frame-html
  "The frame drawn from its document in the designer's `state`, as the framework's
  renderer draws any document — here, in the browser — and without the root a UI is
  drawn in: the frame is what the main region holds."
  [state]
  (let [html (:html (ui/render @empty-graph (:document @place) {:state (copy/frame-state state)}))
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
  (when-let [el (and (:document @place) (client/mode-state) (or (:box @place) (dom/mount)))]
    (when (dom/mount ".ud")
      (dom/draw! el (frame-html (now)) {:keep kept}))))

(defn- draw-canvas!
  "Draw the working copy on the canvas. It is drawn again by its difference
  from the last drawing (`dom/draw!`), never put in whole over one: what did
  not change keeps its elements — the focus, where a box is scrolled to, a graph
  being dragged — and what goes is evicted, so a graph's simulation is stopped
  rather than left running on elements no longer on the page. Only between
  designing and trying is it put in whole (`dom/put!`, which evicts too): the
  one is a picture, the other the UI running."
  [canvas]
  (let [{:strs [source name proposal draft] :as state} (now)
        trying?  (copy/trying? state)
        selected (copy/selected state)
        html  (get (or proposal draft) "html")
        mode  (if trying? :try :design)
        same? (and (= mode (:canvas @place)) (some? (.-firstElementChild canvas)))]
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
                                      (step! ["redraw"]))}))))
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
          (some-> (and selected ($ canvas (str ".ui-node[data-path=\"" (designing/path-key selected) "\"]")))
                  (dom/class! "ud-selected" true))))
    (swap! place assoc :canvas mode)))

(defn- refresh!
  "The frame drawn again with the state as it stands, the relations published
  (so the pane, whichever it follows, is drawn from its rows), and what the pane
  starts."
  []
  (draw-frame!)
  (publish!)
  (step! ["pane-shown"])
  nil)

(defn- draw!
  "All of it drawn again: what the bar's commands can do now, the frame (the head
  line, the proposal, the canvas's classes, the tabs, what the pane follows), the
  canvas, the relations, and what the pane starts."
  []
  (client/mode-holds! (copy/holds (now)))
  (draw-frame!)
  (some-> ($ "#ud-canvas") draw-canvas!)
  (publish!)
  (step! ["pane-shown"])
  nil)

(defn- frame-drawn!
  "The frame drawn again from its state, as a command of the mode's has set it
  (the node selected, a pane, a source shown, trying, a side, prompt first), and all
  that follows from it. A side shown otherwise than it would start is remembered."
  [_]
  (remember-sides!)
  (draw!))

(defn- perform!
  "Do what a command left to be done (the effects of co.fwoar.moldable.working-copy)
  -> a promise of it, where it takes time."
  [[effect a b c] at]
  (case effect
    "post"        (post! a b c)
    "draw"        (draw!)
    "draw-frame"  (draw-frame!)
    "refresh"     (refresh!)
    "run-source"  (do (run-source! a) nil)
    "source-fed"  (some-> ($ "#ud-src-out") (dom/html! "<p class=\"ud-doc\">Fed by inputs: try it on the canvas.</p>"))
    "run-held"    (step! ["design-source-run" (pane-holds "query") (pane-holds "inputs")])
    "confirm"     (do (confirm! a b at) nil)
    "navigate"    (dom/navigate! a)))

;; ------------------------------------------------------------------ the canvas

(defn- on-canvas-click
  "The canvas, in design mode, is a picture: nothing on it acts, and it is no
  part of what the command loop hears. A click there selects the node it is in
  — the command, issued here — and nothing on it navigates."
  [ev]
  (when-not (copy/trying? (now))
    (let [t (.-target ev)]
      (cond
        (dom/closest t "#ud-canvas .ui-node")
        (do (.preventDefault ev)
            (.stopPropagation ev)
            (client/run-command! ["design-select" (dom/data (dom/closest t "#ud-canvas .ui-node") "path")]))

        (dom/closest t "#ud-canvas a")
        (do (.preventDefault ev) (.stopPropagation ev))))))

;; ----------------------------------------------------------------- drag and drop
;;
;; A component dragged from the palette is placed; a node dragged on the canvas
;; or in the outline is moved. Either way the drop is one more way of issuing a
;; command (add-node, move-node): what is dragged, where in the node under the
;; pointer it would go and which command that is are co.fwoar.moldable.working-copy's
;; (`drop-at`); what is measured, and the mark shown while dragging, are here.

(defn- drop-target
  "The node a drag is over and what letting go there does (copy/drop-at), with
  its element (:el), or nil."
  [ev]
  (when-let [el (or (dom/closest (.-target ev) "#ud-canvas .ui-node")
                    (dom/closest (.-target ev) "#ud-outline [data-select]"))]
    (let [rect (.getBoundingClientRect el)]
      (some-> (copy/drop-at (now) {"path"   (or (dom/data el "path") (dom/data el "select"))
                                   "canvas" (dom/matches? el ".ui-node")
                                   "x" (/ (- (.-clientX ev) (.-left rect)) (max 1 (.-width rect)))
                                   "y" (/ (- (.-clientY ev) (.-top rect)) (max 1 (.-height rect)))})
              (assoc :el el)))))

(defn- clear-drop-marks! []
  (doseq [el ($$ js/document ".ud-drop-before, .ud-drop-after, .ud-drop-into")]
    (doseq [c ["ud-drop-before" "ud-drop-after" "ud-drop-into"]] (dom/class! el c false))))

(defn- on-dragstart [ev]
  (let [within (fn [selector] (dom/closest (.-target ev) selector))
        what   (or (some->> (within "[data-add]") (#(dom/data % "add")) (hash-map "add"))
                   (some->> (within "#ud-outline [data-select]") (#(dom/data % "select")) (hash-map "move"))
                   (some->> (within "#ud-canvas .ui-node") (#(dom/data % "path")) (hash-map "move")))]
    (when what
      (step! ["drag" what])
      (when-let [drag (get @held "drag")]
        (.stopPropagation ev) ; the innermost node is the one dragged
        (some-> (.-dataTransfer ev) (.setData "text/plain" (pr-str (update-keys drag keyword))))))))

(defn- on-dragover [ev]
  (when (get @held "drag")
    (clear-drop-marks!)
    (when-let [{:keys [el] :strs [zone]} (drop-target ev)]
      (.preventDefault ev) ; this is a place it can be dropped
      (dom/class! el (str "ud-drop-" zone) true))))

(defn- on-drop [ev]
  (when (get @held "drag")
    (let [{:strs [command]} (drop-target ev)]
      (clear-drop-marks!)
      (step! ["drag-end"])
      (when command
        (.preventDefault ev)
        (client/run-command! ["design-edit" command])))))

(defn- on-dragend [_]
  (clear-drop-marks!)
  (step! ["drag-end"]))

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
               put!     (fn [html] (if box (dom/draw! box html) (dom/set-content! html)))]
           (reset! place {:box box :back back :document (ui/parse (get frame "source"))})
           (reset! held
                   (copy/opened name
                                {"params" params
                                 "saved" (when page (or (get page "source") ""))
                                 "vocab" (get listing "components")
                                 "can-save" (boolean (some #{"design"} (get session "ops")))
                                 ;; where closing goes: the UI it was opened over, as it was left;
                                 ;; else the UI designed (a view: on the object it was designed on)
                                 "close" (or back
                                             (str (dom/ui-href name)
                                                  (when (and (copy/view-tag name) (not (str/blank? object))) (str "?object=" (enc object)))))
                                 ;; the state the frame starts in: its document's, with what the
                                 ;; designer finds — the models one may ask, the sides as they were
                                 ;; left, prompt first (?first=prompt: the designer with only its
                                 ;; prompt and the result, the rest a click away)
                                 "frame" (merge (ui/plain (:ui/state (:document @place)))
                                                {"models" models "can-ask" can-ask?
                                                 "left" (side-shown? "left") "right" (side-shown? "right")
                                                 "prompt-first" (= "prompt" (get params "first"))})}))
           (put! (frame-html @held))
           ;; the designer's commands are in force from here until it is left, and
           ;; the frame's state is the mode's: held by the loop, drawn again from it
           (client/mode! {"commands" copy/commands} {} here?
                         {:state (get @held "frame") :draw frame-drawn!})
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
           (client/mode-holds! (copy/holds (now)))
           (.then (step! ["open"])
                  (fn [_]
                    ;; arrived with a request (?ask=…): it is put in the prompt, beside the
                    ;; model picker, and waits there — nothing goes to a model the person
                    ;; was not shown and could not change; Ask (or Enter) sends it
                    (let [asked (get params "ask")]
                      (if (str/blank? asked)
                        (when (= "prompt" (get params "first")) (some-> ($ "#ud-prompt") .focus))
                        (do (set! (.-value ($ "#ud-prompt")) asked)
                            (step! ["await-ask"])
                            (some-> ($ "#ud-model") .focus)))))))))
      (.catch (fn [e]
                (let [html (str "<h1>" (esc name) "</h1><p class=\"g-empty\">" (esc (.-message e)) "</p>")]
                  (if box (dom/put! box html) (dom/set-content! html)))))))

(reset! client/designer show)

(defonce ^{:doc "Warn before leaving with unsaved changes; installed once."} unload-guard
  (do (dom/on! js/window "beforeunload"
               (fn [ev]
                 (when (and (get (dom/current) "design") (copy/dirty? @held))
                   (.preventDefault ev))))
      true))

;; for the end-to-end test: the working copy, to read
(unchecked-set js/window "udTestState"
               (fn []
                 (let [{:strs [draft given close] :as state} (now)]
                   (clj->js (assoc draft "selected" (copy/selected state) "given" given
                                   "over" (some? (:box @place)) "close" close
                                   "trying" (copy/trying? state))))))
