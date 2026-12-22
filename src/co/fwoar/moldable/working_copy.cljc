(ns co.fwoar.moldable.working-copy
  "The designer as a pure function: the working copy of a UI document and what
  each of the designer's commands does to it (the wiki page moldable-ui, \"The
  designer's logic is portable\").

  `run` takes the designer's state and a command, [name arg ...], and answers as
  the native ports' command loop does (co.fwoar.moldable-native.loop/run):

    {\"state\"   the new state
     \"changed\" whether it changed
     \"effects\" [[name arg ...] ...], what is left for the port, in order}

  or {\"unknown\" name}. Nothing here is asked of a store or of a page: an effect
  says what to ask, and the command the answer is given to. A port has the state,
  draws it, and does the effects; what a click means, what an answer changes and
  what may be done now are decided here.

  **The state** is JSON-shaped, as everything that crosses to a port is:

    \"name\"      what is designed: a UI's name, or view:<tag>
    \"source\"    its text now; \"saved\" as last saved; \"existing\" whether there is
                one saved at all
    \"draft\"     the store's last answer for the text (POST ui-draft: html,
                problems, outline, sources, slots, keys, table, state)
    \"vocab\"     the components there are
    \"undo\" \"redo\"  texts, the last one the next to go back to
    \"proposal\"  a model's answer not yet accepted or discarded: the draft with its
                commands applied, plus \"commands\" and \"model\"
    \"history\"   the requests to a model and what became of each
    \"take-next\" whether the next answer is taken and not proposed (prompt first)
    \"given\"     the state the copy is drawn in that its document does not hold: the
                object an existing view was opened on
    \"dig\"       what was dug to: root, root-title, root-type, steps, data, error
    \"drag\"      what is being dragged: {\"add\" tag} from the palette, {\"move\" path} a
                node (`drop-at` says what letting it go does)
    \"can-save\"  whether the session may save
    \"close\"     the address closing leads to
    \"frame\"     the state of the designer's own document (`designer`): {slot value} —
                the pane, the node selected (its path as text, the root's empty), the
                source shown, whether the copy is tried, the sides, prompt first, how
                the copy stands, a request under way
    \"tried\"     the state of the copy being tried, as the port's command loop holds it

  The last two are the command loop's to hold where a port has one: the commands that
  only choose what the frame shows (`design-select`, `design-pane`, trying, the
  sides) set the frame's state as any UI's do (`commands`), and are not run here. A
  port hands both in with the rest and puts \"frame\" back.

  **The effects**:

    [\"post\" path body command]  post `body` to the store and run `command` with the
                             answer as its last argument: {\"answer\" what it said} or
                             {\"failed\" why}. An answer for a designer no longer shown
                             is dropped.
    [\"draw\"]                 draw all of it again: what applies (`holds`), the frame,
                             the canvas, the relations (`relations`), and then run
                             [\"pane-shown\"]
    [\"draw-frame\"]           draw the frame again
    [\"refresh\"]              the frame and the relations, then [\"pane-shown\"]
    [\"run-source\" query]     show what a query finds, in the Sources pane
    [\"source-fed\"]           say there that a source fed by inputs is tried on the canvas
    [\"run-held\"]             run design-source-run with the query and the inputs the
                             Sources pane holds
    [\"confirm\" {\"title\" \"question\" \"ok\"} command]  ask, and run `command` if it is so
    [\"navigate\" address]     go there"
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.interact :as interact]))

;; ------------------------------------------------------------------ the commands
;;
;; What the designer does is commands of a table of its own, in force while it is
;; shown. Those of the bar name a toolbar group (co.fwoar.moldable.toolbar) — the
;; designer draws no bar of its own, nor a head line: what is designed and how the
;; working copy stands, and the request to a model, are the presentations of two of
;; its commands in the toolbar (facts#f8d3f2e8). Each says when it applies: one that
;; depends on the working copy (something to undo, something to save) or on what the
;; designer shows (being tried, a side folded away) is conditional ("tested"), and
;; the designer answers for it (`holds`). One that does not apply is drawn disabled,
;; saying why (facts#80164612). Where a switch has two states it is two commands, one
;; applying in each — Try It and Design, Hide Outline and Show Outline — presented as
;; toggles: the one that applies is drawn, pressed where it stands for the switch on.
;;
;; The bar is drawn as the designer's own bar was while it was a window of its own
;; (facts#b8c91b0a): what is designed and how it stands; undo and redo joined, by their
;; arrows; try it; the request to a model; show the designer, where only the prompt
;; is shown; the outline and the properties joined, as switches; Save; close.
;; (co.fwoar.moldable.command-views says what each view is.)

(def bar
  "The designer's commands that take a place in a toolbar, as a command table says
  them."
  {"designer-about" {"doc" "What is designed, and how the working copy stands" "args" [] "do" [] "unlisted" true
                     "toolbar" "design-about" "group-order" 10 "label" "Designed" "symbol" "doc.text"
                     "views" {"toolbar" "design-status"}}
   "designer-undo"  {"doc" "Undo" "args" [] "do" [["designer-undo"]] "tested" true "hint" "Make a change first: there is nothing to undo yet."
                     "toolbar" "design-edits" "group-order" 20 "label" "Undo" "short-label" "↶"
                     "symbol" "arrow.uturn.backward" "order" 10 "views" {"toolbar" "segment"}}
   "designer-redo"  {"doc" "Redo" "args" [] "do" [["designer-redo"]] "tested" true "hint" "Undo a change first: there is nothing to redo."
                     "toolbar" "design-edits" "group-order" 20 "label" "Redo" "short-label" "↷"
                     "symbol" "arrow.uturn.forward" "order" 20 "views" {"toolbar" "segment"}}
   "designer-try"   {"doc" "Use the UI as a reader would, on the working copy" "args" [] "do" [["set" "trying" true]] "tested" true "hint" "Go back to designing first: the working copy is being tried."
                     "toolbar" "design-try" "group-order" 30 "label" "Try It" "short-label" "try it" "symbol" "play" "order" 10
                     "views" {"toolbar" "toggle"} "pressed" false}
   "designer-design" {"doc" "Go back to designing the working copy" "args" [] "do" [["set" "trying" false]] "tested" true "hint" "Try the working copy first: it is being designed."
                      "toolbar" "design-try" "group-order" 30 "label" "Design" "short-label" "try it" "symbol" "pencil.and.outline" "order" 20
                      "views" {"toolbar" "toggle"} "pressed" true}
   "designer-full"  {"doc" "Show the whole designer: the outline, the palette, the sources, the state" "args" [] "do" [["set" "prompt-first" false]] "tested" true "hint" "The whole designer is shown already."
                     "toolbar" "design-full" "group-order" 45 "label" "Show the Designer" "short-label" "show the designer"
                     "symbol" "rectangle.split.3x1" "order" 30 "views" {"toolbar" "toggle"} "pressed" false}
   "designer-hide-outline"    {"doc" "Fold away the outline and the components" "args" [] "do" [["set" "left" false]] "tested" true "hint" "Show the whole designer first (Show the Designer), with the outline shown."
                               "toolbar" "design-view" "group-order" 50 "label" "Hide Outline" "short-label" "outline" "symbol" "sidebar.left" "order" 10
                               "views" {"toolbar" "toggle"} "pressed" true}
   "designer-show-outline"    {"doc" "Show the outline and the components" "args" [] "do" [["set" "left" true]] "tested" true "hint" "Show the whole designer first (Show the Designer), with the outline folded away."
                               "toolbar" "design-view" "group-order" 50 "label" "Show Outline" "short-label" "outline" "symbol" "sidebar.left" "order" 10
                               "views" {"toolbar" "toggle"} "pressed" false}
   "designer-hide-properties" {"doc" "Fold away the selected component, the sources, the state" "args" [] "do" [["set" "right" false]] "tested" true "hint" "Show the whole designer first (Show the Designer), with the properties shown."
                               "toolbar" "design-view" "group-order" 50 "label" "Hide Properties" "short-label" "properties" "symbol" "sidebar.right" "order" 20
                               "views" {"toolbar" "toggle"} "pressed" true}
   "designer-show-properties" {"doc" "Show the selected component, the sources, the state" "args" [] "do" [["set" "right" true]] "tested" true "hint" "Show the whole designer first (Show the Designer), with the properties folded away."
                               "toolbar" "design-view" "group-order" 50 "label" "Show Properties" "short-label" "properties" "symbol" "sidebar.right" "order" 20
                               "views" {"toolbar" "toggle"} "pressed" false}
   "designer-save"  {"doc" "Save the working copy" "args" [] "do" [["designer-save"]] "tested" true "hint" "Change the working copy first: it is saved as it stands."
                     "toolbar" "design-work" "group-order" 60 "label" "Save" "symbol" "square.and.arrow.down" "order" 10}
   "designer-close" {"doc" "Close the designer" "args" [] "do" [["designer-close"]]
                     "toolbar" "design-work" "group-order" 60 "label" "Close" "short-label" "close" "symbol" "xmark" "order" 20}})

(def ask-bar
  "How the request to a model takes its place in the bar: design-ask presented there in
  a view of its own — the box, the model picker, Ask (co.fwoar.moldable.designing)."
  {"toolbar" "design-ask" "group-order" 40 "label" "Ask" "symbol" "sparkles"
   "views" {"toolbar" "design-ask"}})

(def ^:private edits
  "The designer's edits: name -> [what it does, its arguments]. What was typed comes
  as an argument, like what was clicked."
  {"design-add"           ["Place a component" ["component"]]
   "design-move"          ["Move the selected component among its siblings" ["by"]]
   "design-move-out"      ["Move the selected component out of its container" []]
   "design-wrap"          ["Put the selected component in a container" ["container"]]
   "design-remove"        ["Remove the selected component" []]
   "design-set-prop"      ["Set a property of the selected component" ["property" "value"]]
   "design-set-text"      ["Set the selected component's text" ["value"]]
   ;; a change to the document as an edit command itself (what a drop makes)
   "design-edit"          ["Change the document by an edit command" ["command"]]
   "design-source-apply"  ["Add the source the Sources pane holds, or change it" ["name" "query" "inputs"]]
   "design-source-run"    ["Run the query the Sources pane holds" ["query" "inputs"]]
   "design-source-remove" ["Remove the source shown" []]
   "design-dig"           ["Dig from the object named" ["object"]]
   "design-dig-into"      ["Dig into what a reference leads to" ["object" "attribute" "direction"]]
   "design-dig-back"      ["Go back along the path dug" ["steps"]]
   "design-dig-source"    ["Make the path to an attribute a source" ["attribute" "direction" "from"]]
   "design-slot-add"      ["Add the slot named in the State pane" ["slot"]]
   "design-slot-remove"   ["Remove a slot" ["slot"]]
   "design-slot-example"  ["Keep the object in hand as what a slot starts with" ["slot"]]
   "design-slot-value"    ["Set what a slot starts with" ["slot" "value"]]
   "design-slot-type"     ["Say what a slot holds" ["slot" "type"]]
   "design-key"           ["Set the document's commands, translators or types" ["key" "value"]]
   "design-edn-apply"     ["Take the EDN pane's text as the document" ["document"]]
   "design-accept"        ["Accept the model's proposal" []]
   "design-discard"       ["Discard the model's proposal" []]
   "design-ask"           ["Ask the model chosen for the change the prompt holds" ["request" "model"]]})

(def commands
  "The designer's command table: the bar's commands, its edits — each a gadget's own
  (unlisted: it acts on what the designer shows, and is not run by name) — and those
  that only choose what the frame shows, which set the frame's state."
  (merge
   bar
   (into {} (for [[name [doc args]] edits]
              [name (cond-> {"doc" doc "args" (mapv (fn [a] [a "any"]) args) "unlisted" true
                             "do" [(into [name] args)]}
                      (= "design-ask" name) (merge ask-bar))]))
   {;; (a node's path as text, the root's the empty text: what a set keeps)
    "design-select" {"doc" "Select a component of the layout" "args" [["path" "any"]] "unlisted" true
                     "do" [["set" "selected" "path"] ["set" "pane" "node"]]}
    "design-pane"   {"doc" "Show a pane of the properties" "args" [["pane" "any"]] "unlisted" true
                     "do" [["set" "pane" "pane"]]}
    ;; (the empty name — ＋ new — is no source: a new one is written)
    "design-source" {"doc" "Show a source in the Sources pane" "args" [["source" "any"]] "unlisted" true
                     "do" [["set" "shown" "source"]]}}))

;; --------------------------------------------------------------------- reading

(defn view-tag
  "The composite a name of the form view:<tag> stands for, or nil. Under that
  name a component is designed as a document (co.fwoar.moldable.ui/view->doc): its
  props are slots holding an example, and saving writes ui/components/<tag>.edn."
  [name]
  (second (re-matches #"view:([A-Za-z0-9_-]+)" (str name))))

(defn- whole "A whole number, given as one or as its text." [x]
  (if (number? x) x (designing/number-of x)))

(defn- read-path "A node's path as an element says it (designing/path-key), read." [s]
  (if (str/blank? s) [] (mapv whole (str/split s #","))))

(defn- slot "What the frame's state holds in a slot." [state k] (get-in state ["frame" k]))

(defn- show "Put values in the frame's state (slot value ...)." [state & kvs]
  (update state "frame" #(apply assoc % kvs)))

(defn trying? "Is the working copy being tried, and not designed?" [state]
  (true? (slot state "trying")))

(defn dirty? "Has the working copy changes that are not saved?" [state]
  (not= (get state "source") (get state "saved")))

(defn side-open?
  "Is a side of the designer shown (\"left\": the outline and the components;
  \"right\": the selected component, the sources, the state)?"
  [state side]
  (not (false? (slot state side))))

(defn selected "The path of the node selected, or nil." [state]
  (some-> (slot state "selected") read-path))

(defn- node-at "The outline node at a path, or nil." [state path]
  (designing/node-at (get-in state ["draft" "outline"]) path))

(defn- selected-node [state] (some->> (selected state) (node-at state)))

(defn relations
  "The working copy as relations (co.fwoar.moldable.designing/relations): what each
  part of the designer is drawn from."
  [state]
  (let [{:strs [draft vocab given source dig]} state]
    (designing/relations draft vocab (selected state) given
                         {:source source
                          :dig (let [{:strs [root root-title root-type steps data error]} dig]
                                 {:root root :root-title root-title :root-type root-type
                                  :steps steps :data data :error error})})))

(defn- slot-refs "The slots that hold an object, as [slot ref]." [state]
  (designing/slot-refs (designing/slot-rows (get state "draft") (get state "given"))))

(defn holds
  "Which of the designer's conditional commands apply as it stands: {name true}.
  Prompt first, there is only the prompt and the result: the rest — the history,
  trying, the sides — is a click away (Show the Designer)."
  [state]
  (let [{:strs [undo redo can-save]} state
        trying        (trying? state)
        prompt-first? (true? (slot state "prompt-first"))
        full? (not prompt-first?)
        side  (fn [s hide show] (when full? (if (side-open? state s) hide show)))]
    (cond-> {}
      (and full? (seq undo)) (assoc "designer-undo" true)
      (and full? (seq redo)) (assoc "designer-redo" true)
      (and full? trying) (assoc "designer-design" true)
      (and full? (not trying)) (assoc "designer-try" true)
      (side "left" true false) (assoc "designer-hide-outline" true)
      (side "left" false true) (assoc "designer-show-outline" true)
      (side "right" true false) (assoc "designer-hide-properties" true)
      (side "right" false true) (assoc "designer-show-properties" true)
      prompt-first? (assoc "designer-full" true)
      (and can-save (dirty? state)) (assoc "designer-save" true))))

(defn frame-state
  "The state the designer's own document is drawn with, as co.fwoar.moldable.ui/render
  takes one ({slot value}): the frame's, and what it shows of the working copy — what
  is designed, a proposal."
  [state]
  (let [{:strs [name proposal frame]} state]
    (assoc (into {} (for [[k v] frame] [(keyword k) v]))
           :name     (if-let [tag (view-tag name)] (str "view · " tag) name)
           :proposal (when proposal (select-keys proposal ["commands" "model" "problems"])))))

;; ------------------------------------------------------------------- answering

(defn- done
  "What a command came to: the state, and the effects left for the port."
  [state & effects]
  {"state" state "effects" (vec effects)})

(defn- say
  "Say how the working copy stands, in the head line."
  [state text bad?]
  (done (show state "status" text "bad" (boolean bad?)) ["draw-frame"]))

(defn- drawn
  "Draw it all again, saying how the copy stands — or `text`, where there is more to
  say (`bad?`: something is amiss)."
  ([state]
   (let [n (count (get-in state ["draft" "problems"]))]
     (drawn state
            (cond (pos? n)       (str n " problem" (when (> n 1) "s"))
                  (dirty? state) "unsaved changes"
                  :else          "saved")
            (pos? n))))
  ([state text bad?]
   (done (show state "status" text "bad" (boolean bad?)) ["draw"])))

;; -------------------------------------------------------------------- history

(def ^:private pending "proposed, not yet accepted or discarded")

(defn- remember
  "Note a request to the model and what became of its answer, for the next Ask."
  [state request out outcome]
  (update state "history" (fnil conj [])
          {"request" request "commands" (or (get out "commands") []) "outcome" outcome}))

(defn- settle
  "Say what became of the proposal still pending (the last request's)."
  [state outcome]
  (let [history (get state "history")
        i       (dec (count history))]
    (if (and (>= i 0) (= pending (get-in history [i "outcome"])))
      (assoc-in state ["history" i "outcome"] outcome)
      state)))

(defn- taken
  "The working copy with a model's answer taken: one change, which undo takes back."
  [state out]
  (-> state
      (update "undo" conj (get state "source"))
      (assoc "redo" [] "source" (get out "source") "draft" out)))

;; -------------------------------------------------------------------- changing

(defn- change
  "Post edit commands with the working text; the answer is the new working copy
  (`drafted`). `then` is what is done where they applied: \"undoable\" (false: not a
  step of the history), \"select\" the path of the node then selected, \"shown\" the
  source then shown, \"say\" what the head line says."
  ([state edits] (change state edits nil))
  ([state edits then]
   (let [{:strs [source given tried]} state]
     (done (-> (cond-> state
                 (get state "proposal") (settle "set aside: the designer changed the document by hand instead"))
               (dissoc "proposal")) ; any edit of one's own sets a proposal aside
           ["post" "ui-draft"
            {"source"   source
             "commands" (vec edits)
             ;; what it is drawn on: the object in hand, and — tried — what has been
             ;; chosen since
             "state"    (merge given (when (trying? state) tried))}
            ["drafted" (assoc then "before" source
                              "undoable" (boolean (and (seq edits) (not (false? (get then "undoable"))))))]]))))

(defn- drafted
  "The store's answer to the working text with commands applied."
  [state [{:strs [before undoable opened select shown say-then]} {:strs [answer failed]}]]
  (cond
    failed               (say state failed true)
    (get answer "error") (say state (get answer "error") true)
    :else
    (let [source (get answer "source")
          state  (cond-> (assoc state "source" source "draft" answer)
                   (and undoable (not= before source))
                   (-> (update "undo" conj before) (assoc "redo" []))
                   ;; the server prints a document its own way: an untouched one is not
                   ;; a change
                   (and opened (get state "existing")) (assoc "saved" source))
          state  (cond-> state
                   (and (selected state) (not (selected-node state))) (show "selected" nil)
                   select (show "selected" (designing/path-key select) "pane" "node")
                   shown  (show "shown" shown))]
      (if say-then (drawn state say-then false) (drawn state)))))

(defn- step-back
  "Go back to the last text of `from`, the one left kept in `to`."
  [state from to]
  (if (seq (get state from))
    (change (-> state
                (update to conj (get state "source"))
                (assoc "source" (peek (get state from)))
                (update from pop))
            [] {"undoable" false})
    (done state)))

(defn- target
  "Where a new component goes: into the selected container, else after the
  selected node, else at the end of the root -> [parent-path index]."
  [state]
  (let [{:strs [path kind] :as n} (selected-node state)]
    (cond
      (nil? n)             [[] nil]
      (= "container" kind) [path nil]
      :else                [(vec (butlast path)) (inc (peek path))])))

(defn- add
  "Place a component where `target` says; what was added is selected."
  [state tag]
  (let [[parent index] (target state)
        before (count (get (node-at state parent) "children"))]
    (change state [["add-node" parent index tag]] {"select" (conj parent (or index before))})))

(defn- move
  "Move the selected node `by` places among its siblings."
  [state by]
  (let [path (get (selected-node state) "path")]
    (if (empty? path)
      (done state)
      (let [parent (vec (butlast path))
            i      (peek path)
            to     (+ i by)]
        (if (< -1 to (count (get (node-at state parent) "children")))
          ;; move-node takes the index among the siblings as they stand
          (change state [["move-node" path parent (if (> to i) (inc to) to)]] {"select" (conj parent to)})
          (done state))))))

(defn- move-out
  "Move the selected node out of its container, to after it."
  [state]
  (let [path (get (selected-node state) "path")]
    (if (< (count path) 2)
      (done state)
      (let [parent (vec (butlast path))
            grand  (vec (butlast parent))
            at     (inc (peek parent))]
        (change state [["move-node" path grand at]] {"select" (conj grand at)})))))

(defn- on-selected
  "`f` of the selected node and its path, or nothing where none is selected."
  [state f]
  (if-let [n (selected-node state)] (f n (get n "path")) (done state)))

;; -------------------------------------------------------------------- digging
;;
;; From an object in hand toward a query. The Dig pane shows what the graph says
;; of one entity — its attributes with a few values, and what points at it —
;; and following a reference shows the same of what it leads to, the attributes
;; followed kept as a path. Any attribute along the way can be made a source:
;; the query is written from the path (co.fwoar.moldable.interact/path-query), starting
;; either from the object a slot holds or from everything of its type. It is
;; one more way of issuing set-source.

(defn- dig
  "Show the entity called `ref` in the Dig pane; `steps` is how it was reached
  from the root (empty: it is the root)."
  [state ref steps]
  (done (update state "dig" merge {"loading" ref})
        ["post" "ui-attributes" {"ref" ref} ["dug" ref (vec steps)]]))

(defn- dug
  "What the store said of the entity dug to."
  [state [ref steps {:strs [answer failed]}]]
  (done (update state "dig"
                (fn [was]
                  (if failed
                    (assoc was "error" failed "loading" nil)
                    (cond-> (assoc was "data" answer "steps" steps "loading" nil "error" nil)
                      (empty? steps) (assoc "root" ref "root-type" (get answer "type") "root-title" (get answer "title"))))))
        ["refresh"]))

(defn- dig-source
  "Make the path to an attribute a source: from the slot that holds the root
  (`from` \"slot\") or over every entity of the root's type."
  [state attr dir from]
  (let [{:strs [root root-type steps]} (get state "dig")
        rooted (first (for [[slot v] (slot-refs state) :when (= v root)] slot))
        {:keys [name query inputs]}
        (interact/path-query {:steps (conj (mapv #(select-keys % ["attr" "dir"]) steps) {"attr" attr "dir" dir})
                              :slot  (when (= from "slot") rooted)
                              :type  root-type})
        used   (set (map #(get % "name") (get-in state ["draft" "sources"])))
        name   (first (remove used (cons name (map #(str name "-" %) (iterate inc 2)))))]
    (change state [["set-source" name query inputs]]
            {"shown" name "say-then" (str "added the source " name ": place a component and give it this source")})))

(defn- pane-shown
  "What the pane shown starts once it is drawn: a source with no inputs is run
  as a table; Dig, the first time, starts from the object this UI holds."
  [state]
  (case (slot state "pane")
    "sources" (let [shown (slot state "shown")
                    cur   (first (filter #(= shown (str (get % "name"))) (get-in state ["draft" "sources"])))]
                (if (and cur (str/blank? (get cur "inputs")))
                  (done state ["run-held"])
                  (done state)))
    "dig"     (if-let [[_ ref] (when (nil? (get state "dig")) (first (slot-refs state)))]
                (dig state ref [])
                (done state))
    (done state)))

;; ------------------------------------------------------------------- prompting

(defn- ask
  "Have a model answer a request with commands."
  [state request model]
  (if (or (str/blank? request) (true? (slot state "asking")))
    (done state)
    (let [state (dissoc state "proposal")
          {:strs [source given history]} state]
      ;; (the frame draws Ask disabled while one is under way)
      (update (say (show state "asking" true) (str "asking " (or (not-empty model) "the model") "…") false)
              "effects" conj
              ["post" "ui-prompt"
               {"source" source "prompt" request "model" model
                "selected" (selected state) "state" (or given {})
                "history" (vec (take-last 8 history))}
               ["prompted" request]]))))

(defn- prompted
  "What the model answered: a proposal, shown and not yet taken — but prompt first,
  where what was asked for from nothing is simply taken (it can be undone, or asked
  for again); later answers are proposals as usual."
  [state [request {:strs [answer failed]}]]
  (let [state (show state "asking" false)
        {:strs [commands error advice]} answer
        made  (str (count commands) " change(s) made")]
    (cond
      failed
      (say (remember state request nil (str "failed: " failed)) failed true)

      error
      (drawn (remember state request answer (str "could not be used: " error))
             (str "the model's answer could not be applied: " error) true)

      (empty? commands)
      (drawn (remember state request answer "no change proposed") "the model proposed no change" true)

      (get state "take-next")
      (drawn (-> (remember state request answer "taken")
                 (show "selected" nil)
                 (taken answer)
                 (assoc "take-next" false))
             ;; what the server found amiss in what it drew (a query that finds nothing) is said
             (if advice (str made ", but " advice) (str made " — ask for more, or save"))
             (some? advice))

      :else
      (drawn (assoc (remember state request answer pending) "proposal" answer)
             (if advice (str "a proposal: accept or discard — but " advice) "a proposal: accept or discard")
             (some? advice)))))

;; ---------------------------------------------------------------------- saving

(defn- saved-message
  "What the status line says of a save: the problems and the warnings counted
  apart, as `ui --check` counts them (a warning stops nothing, and is not shown
  as an error)."
  [problems warnings]
  (let [said (cond-> []
               (pos? problems) (conj (str problems " problem(s)"))
               (pos? warnings) (conj (str warnings " warning(s)")))]
    (if (seq said) (str "saved, with " (str/join ", " said)) "saved")))

(defn- saved
  "The store's answer to a save of `source`, the text that was sent: what was changed
  while the save was under way is not saved, and it says so."
  [state [source {:strs [answer failed]}]]
  (if failed
    (say state failed true)
    (let [n     (or (get answer "problems") 0)
          state (assoc state "saved" source)]
      (drawn state
             (cond-> (saved-message n (or (get answer "warnings") 0))
               (dirty? state) (str "; changed since, and not saved"))
             (pos? n)))))

(defn- close
  "Leave the designer for the address it closes onto. With changes unsaved it
  is asked about first."
  [state]
  (if (dirty? state)
    (done state ["confirm" {"title"    "Close the designer"
                            "question" "The working copy has changes that are not saved. Leave without saving them?"
                            "ok"       "Leave without saving"}
                 ["leave"]])
    (done state ["navigate" (get state "close")])))

;; ---------------------------------------------------------------- the commands

(defn- bare-arg
  "A command's argument as it is: a presentation's object (as a command loop binds
  it, or as JSON), a tagged value's text ({\"value\" text}), or itself."
  [x]
  (cond (not (map? x))         x
        (contains? x :object)  (:object x)
        (contains? x "object") (get x "object")
        (contains? x "value")  (get x "value")
        :else                  x))

(def ^:private doings
  "What each command does: name -> (fn [state args]) -> what it came to (`done`).
  Those of the command table, then those a port runs of itself: an answer given to
  who asked (`post`), a pane that was drawn, the copy to be drawn again."
  {"designer-undo"  (fn [state _] (step-back state "undo" "redo"))
   "designer-redo"  (fn [state _] (step-back state "redo" "undo"))
   "designer-save"  (fn [state _] (done state ["post" "ui-save" (select-keys state ["name" "source"])
                                        ["saved" (get state "source")]]))
   "designer-close" (fn [state _] (close state))

   "design-add"      (fn [state [tag]] (add state (str tag)))
   "design-move"     (fn [state [by]] (move state (whole by)))
   "design-move-out" (fn [state _] (move-out state))
   "design-wrap"     (fn [state [in]]
                       (on-selected state (fn [_ path] (change state [["wrap-node" path (str in)]] {"select" (conj path 0)}))))
   "design-remove"   (fn [state _]
                       (on-selected state (fn [_ path] (change (show state "selected" nil) [["remove-node" path]]))))
   "design-set-prop" (fn [state [prop v]]
                       (on-selected state
                                    (fn [n path]
                                      (change state [["set-prop" path (str prop)
                                                      (designing/prop-value (get state "vocab") (get n "tag") (str prop) (str v))]]))))
   "design-set-text" (fn [state [v]]
                       (on-selected state (fn [_ path] (change state [["set-text" path (vec (remove str/blank? (str/split-lines (str v))))]]))))
   "design-edit"     (fn [state [command]]
                       ;; (a port's command loop gives a value as its text)
                       (if-let [command (let [c (if (string? command)
                                                  (try (edn/read-string command) (catch #?(:clj Exception :cljs :default) _ nil))
                                                  command)]
                                          (when (sequential? c) c))]
                         (change (show state "selected" nil) [(vec command)])
                         (say state "that is no edit command" true)))

   "design-source-apply"  (fn [state [name query inputs]]
                            (let [name (str/trim (str name))]
                              (change state [["set-source" name (str query) (str inputs)]] {"shown" name})))
   "design-source-run"    (fn [state [query inputs]]
                            (let [q (str/trim (str query))]
                              (cond (= "" q)                          (done state)
                                    (seq (str/trim (str inputs)))     (done state ["source-fed"])
                                    :else                             (done state ["run-source" q]))))
   "design-source-remove" (fn [state _]
                            (change (show state "shown" nil) [["remove-source" (not-empty (slot state "shown"))]]))

   "design-dig"        (fn [state [ref]]
                         (let [ref (str/trim (str ref))]
                           (if (= "" ref) (done state) (dig state ref []))))
   "design-dig-into"   (fn [state [ref attr dir]]
                         (let [ref (str ref) attr (str attr) dir (str dir)]
                           (dig state ref (conj (vec (get-in state ["dig" "steps"]))
                                                {"attr" attr "dir" dir "ref" ref
                                                 "title" (designing/title-of (get-in state ["dig" "data"]) attr dir ref)}))))
   "design-dig-back"   (fn [state [n]]
                         (let [n     (whole n)
                               steps (vec (take n (get-in state ["dig" "steps"])))]
                           (dig state (if (zero? n) (get-in state ["dig" "root"]) (get (peek steps) "ref")) steps)))
   "design-dig-source" (fn [state [attr dir from]] (dig-source state (str attr) (str dir) (str from)))

   "design-slot-add"     (fn [state [slot]] (change state [["set-slot" (str/trim (str slot)) ""]]))
   "design-slot-remove"  (fn [state [slot]] (change state [["remove-slot" (str slot)]]))
   ;; the object in hand kept as what the slot starts with (a view's example)
   "design-slot-example" (fn [state [slot]]
                           (if-let [v (get-in state ["given" (str slot)])]
                             (change state [["set-slot" (str slot) (pr-str v)]])
                             (done state)))
   "design-slot-value"   (fn [state [slot v]] (change state [["set-slot" (str slot) (str v)]]))
   "design-slot-type"    (fn [state [slot type]] (change state [["set-slot-type" (str slot) (str type)]]))
   "design-key"          (fn [state [k v]] (change state [["set-key" (str k) (str v)]]))
   "design-edn-apply"    (fn [state [document]] (change state [["replace" (str document)]]))

   ;; a proposal accepted is one undoable change, like any other
   "design-accept"  (fn [state _]
                      (if-let [proposal (get state "proposal")]
                        (drawn (-> (settle state "accepted")
                                   (show "selected" nil)
                                   (taken proposal)
                                   (dissoc "proposal")))
                        (done state)))
   "design-discard" (fn [state _]
                      (drawn (dissoc (cond-> state (get state "proposal") (settle "discarded")) "proposal")))
   "design-ask"     (fn [state [request model]] (ask state (str/trim (str request)) (some-> model str)))

   ;; what a port runs of itself
   "open"       (fn [state _] (change state [] {"undoable" false "opened" true}))
   "redraw"     (fn [state _] (change state [] {"undoable" false}))
   "pane-shown" (fn [state _] (pane-shown state))
   ;; arrived with a request, which waits in the prompt beside the models
   "await-ask"  (fn [state _] (say (assoc state "take-next" true) "choose a model, then Ask" false))
   ;; something taken hold of (the root, or anything of a copy being tried, is not), and
   ;; let go; what the drop does is a command of its own: `drop-at` says which
   "drag"       (fn [state [{:strs [add move]}]]
                  (let [path (some-> move read-path)]
                    (done (cond-> state
                            (and (not (trying? state)) (or add (seq path)))
                            (assoc "drag" (if add {"add" add} {"move" path}))))))
   "drag-end"   (fn [state _] (done (dissoc state "drag")))
   "went-wrong" (fn [state [message]] (say state (str message) true))
   "leave"      (fn [state _] ; left on purpose: nothing more to warn about
                  (done (assoc state "saved" (get state "source")) ["navigate" (get state "close")]))
   "drafted"    drafted
   "dug"        dug
   "prompted"   prompted
   "saved"      saved})

(def own
  "The commands of the table that are this namespace's to run (the rest only set the
  frame's state, as any UI's do)."
  (vec (sort (filter doings (keys commands)))))

(defn run
  "Run a command on the designer's state -> {\"state\" \"changed\" \"effects\"}, or
  {\"unknown\" name} (the namespace's documentation says what each is)."
  [state [name & args]]
  (if-let [f (get doings name)]
    (let [out (f state (map bare-arg args))]
      (assoc out "changed" (not= state (get out "state"))))
    {"unknown" name}))

;; --------------------------------------------------------------- drag and drop

(defn drop-at
  "What letting go of what is dragged on a node does: \"path\" the node's (as an
  element says it), \"x\" and \"y\" how far across and down it the pointer is (0 to
  1), \"canvas\" whether it is on the canvas (the outline runs down, whatever the node
  is in) -> {\"path\" \"zone\" (\"before\", \"after\" or \"into\" the node) \"command\" (an
  edit command: design-edit's)}, or nil: no place to drop it, or it would change
  nothing."
  [state {:strs [path x y canvas]}]
  (let [path (read-path path)
        {:strs [add move]} (get state "drag")]
    (when-let [node (when (or add move) (node-at state path))]
      (let [parent (when (seq path) (node-at state (vec (butlast path))))
            ;; siblings run across in a row (on the canvas), down everywhere else
            along  (if (and canvas (= "row" (get parent "tag"))) x y)
            zone   (interact/drop-zone along (= "container" (get node "kind")) (empty? path))]
        (when-let [command (interact/drop-command {:add add :move move} path zone)]
          {"path" path "zone" (name zone) "command" command})))))

(defn drop-between
  "What letting go of what is dragged does where a list of the layout's nodes says the
  place by the node it is let go in (as a platform's outline does: AppKit's drop on an
  item, or between its children): \"parent\" that node's path (as an element says it),
  \"index\" where among its children it goes (0 before the first, their count after the
  last), or none: onto the node itself -> {\"parent\" \"index\" \"command\" (an edit
  command: design-edit's)}, or nil, as `drop-at` answers. Only a container has places
  in it."
  [state {:strs [parent index]}]
  (let [at   (read-path parent)
        node (node-at state at)
        {:strs [add move]} (get state "drag")]
    (when (and node (or add move) (= "container" (get node "kind")))
      (let [kids  (vec (get node "children"))
            n     (count kids)
            index (some-> index whole)
            child (fn [i] (get (nth kids i) "path"))
            [path zone] (cond
                          (nil? index)              [at :into]
                          (not (<= 0 index n))      nil
                          (< index n)               [(child index) :before]
                          (pos? n)                  [(child (dec n)) :after]
                          :else                     [at :into])]
        (when-let [command (when zone (interact/drop-command {:add add :move move} (vec path) zone))]
          {"parent" (designing/path-key at) "index" index "command" command})))))

(defn drops
  "Every place in the layout's outline what is dragged can be let go, as `drop-between`
  answers for each, in the outline's order: what a port that must say at once whether a
  place takes a drop is given (nil: nothing is dragged)."
  [state]
  (when (get state "drag")
    (letfn [(places [{:strs [path kind children]}]
              (concat (when (= "container" kind)
                        (keep #(drop-between state {"parent" (designing/path-key path) "index" %})
                              (cons nil (range (inc (count children))))))
                      (mapcat places children)))]
      (vec (some-> (get-in state ["draft" "outline"]) places)))))

;; --------------------------------------------------------------------- opening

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

(defn opened
  "The state the designer begins in on the UI called `name`; [\"open\"] is then run on
  it. `with`: \"params\" the address's, \"saved\" the document's text as the store has
  it (nil: there is none, and it starts from a skeleton), \"vocab\" the components,
  \"can-save\", \"close\" the address closing leads to, \"frame\" the state the frame
  starts in."
  [name with]
  (let [{:strs [params saved vocab can-save close frame]} with
        object (get params "object")]
    {"name" name
     "source" (or saved (skeleton name params)) "saved" (or saved "") "existing" (some? saved)
     "draft" nil "vocab" vocab "undo" [] "redo" []
     ;; an existing view opened from an object is drawn on that object, and keeps the
     ;; example it was saved with: the object in hand is what it is drawn in, not a
     ;; change to the document
     "given" (when (and (view-tag name) saved (not (str/blank? object))) {"object" object})
     ;; this session's requests to the model and what became of each: sent with the
     ;; next Ask, so a request can build on the last
     "history" []
     "can-save" (boolean can-save) "close" close
     ;; (what is designed, as the bar says it: co.fwoar.moldable.designing's view of
     ;; designer-about reads it from the frame's state)
     "frame" (assoc frame "name" (if-let [tag (view-tag name)] (str "view · " tag) name))}))
