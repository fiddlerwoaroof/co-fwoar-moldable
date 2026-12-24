(ns co.fwoar.moldable.client
  "Moldable UIs in the viewer — /ui lists them, /ui/<name> shows one (the wiki
  page moldable-ui).

  The server draws a UI (GET /api/ui/<name>: wiki.ui); this places the HTML,
  hydrates the views that are dragged or sorted (co.fwoar.moldable.force), and runs the
  interaction, which is CLIM's. Components wire no events. Everything that
  stands for something is a *presentation* — an element carrying data-pt (its
  presentation type) and data-pobj (the object) — and one listener on the UI's
  root turns a DOM event into \"this object, of this type, in this context\",
  then asks the command table which *translator* applies
  (co.fwoar.moldable.interact/applicable). The winner's command runs. Sensitivity (the
  hover highlight), the pointer documentation and the menu come from that same
  test, so nothing looks clickable that is not.

  The context is \"command\" at the top level. A command run without one of its
  arguments *accepts* it: the context becomes the argument's type, and the
  presentations that can supply it are the sensitive ones until one is chosen
  or Esc aborts.

  The state (the frame's slots) lives here and in the address; an effect that
  changes it asks the server to draw the UI again and swaps in what differs."
  (:require [clojure.string :as str]
            [shadow.cljs.modern :refer [js-await]]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc enc]]
            [co.fwoar.moldable.files :as files]
            [co.fwoar.moldable.layout]
            [co.fwoar.moldable.progress]
            [co.fwoar.moldable.force :as force]
            [co.fwoar.moldable.json :as mjson]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.command-views :as command-views]
            [co.fwoar.moldable.kept :as kept]
            [co.fwoar.moldable.grid]
            [co.fwoar.moldable.live :as live]
            [co.fwoar.moldable.replay :as replay]
            [co.fwoar.moldable.route :as route]
            [co.fwoar.moldable.routes :as routes]
            [co.fwoar.moldable.sheet :as sheet]
            [co.fwoar.moldable.toolbar :as toolbar]))

(defonce ^{:doc "The running UI: its name, command table, state, input context,
  the pending accept ({:type :prompt :resolve :reject}), the server's answers for
  tested translators, :holds (which of its commands that say :when apply in the
  state: {name true}, as its drawing came with them), :href (the address it is shown at, as last put there), and
  — while a designer is trying its working copy — :draw ((fn [state]) draws the
  copy in that state) and :source (its text)."}
  rt
  (atom {:name nil :table nil :state {} :context "command" :accepting nil :tested {} :holds {}
         :draw nil :source nil :history (replay/create-history)}))

(defonce ^{:doc "Escape was just used for something inside a sheet (a menu, a pending
  choice): the sheet it was pressed in stays."} escape-used (atom false))

(defonce ^{:doc "The view last chosen for each type of object, so walking from
  person to person stays on \"Works\"."} tabs (atom {}))

(defonce ^{:doc "The history of presentations: what was last pointed at — a presentation
  a gesture ran a command on, or one that answered an argument — the newest first
  (co.fwoar.moldable.interact/remember). It is the loop's, not a UI's: it is kept
  from one UI or page to the next (a link followed is the page pointed at), for as
  long as the page is open. An argument that wants an object is offered the last of
  them that fits its type."}
  presented (atom []))

(defn- remember!
  "Keep a presentation that was pointed at (`presented`): what the interaction
  model reads of it, and what it was called where it was drawn (its text, if
  short), to say which it is when it is offered."
  [p]
  (when (and (map? p) (seq (str (:object p))))
    (let [title (when-let [el (:el p)]
                  ;; (without the mark of its kind an entity's link begins with)
                  (let [copy (.cloneNode el true)]
                    (doseq [mark ($$ copy ".g-ns")] (.remove mark))
                    (not-empty (str/trim (.-textContent copy)))))]
      (swap! presented interact/remember
             (cond-> (select-keys p [:type :object :value? :eid :also :title])
               (and title (<= (count title) 60)) (assoc :title title)))))
  p)

(defonce ^{:doc "The effects an application added: name -> (fn [[a b c] at])."} effects (atom {}))

;; ------------------------------------------------- a drawing says when it is done
;;
;; What the page is doing on its own account — a command being run, a drawing
;; asked of the store, what a drawing asks for once it is on the page (which of
;; its commands apply, the view a panel shows) — is counted from when it begins
;; to when it ends, and `when-drawn` is a promise of the moment nothing is counted:
;; the drawing in flight has been applied and what followed from it has come.
;; A promise, so that what waits for the page (a test, a plugin) waits for that
;; event and not for a time, nor by asking over and over whether something has
;; shown. A command that has stopped to ask the person for something (an object
;; to point at, a sheet to fill in) is not in flight while it waits: the page is
;; then as done as it will be until the person acts.

(defonce ^{:private true
           :doc "What is in flight: :busy (how much has begun and not ended), :waits
  (how much of that is waiting for the person), :superseded (the drawings asked
  for since the page was last still whose answers were not drawn, a later one
  having been asked for), :pending (the deferred a `when-drawn` promise is of, while
  one is awaited) and :timer (the check that the page is still)."}
  flight (atom {:busy 0 :waits 0 :superseded 0 :pending nil :timer nil}))

(defn- deferred
  "A promise with its resolver beside it (Promise.withResolvers, which not every
  browser this is read in has)."
  []
  (let [d (js-obj)]
    (unchecked-set d "promise" (js/Promise. (fn [resolve _] (unchecked-set d "resolve" resolve))))
    d))

(defn- still? [{:keys [busy waits]}] (<= busy waits))

(defn- settle!
  "Where nothing is in flight: say so to whoever awaits `when-drawn` — once the tasks
  already queued have run (a command issued from a timer of no length begins
  then), if nothing has begun by then."
  []
  (when (and (still? @flight) (nil? (:timer @flight)))
    (swap! flight assoc :timer
           (js/setTimeout
            (fn []
              (swap! flight assoc :timer nil)
              (let [{:keys [pending superseded] :as now} @flight]
                (when (still? now)
                  (swap! flight assoc :pending nil :superseded 0)
                  (when pending
                    ((unchecked-get pending "resolve") (js-obj "superseded" superseded))))))
            0))))

(defn busy!
  "Count `p` — a promise of something the page is doing (a request it draws the
  answer of, a command) — as in flight until it settles -> `p`. What an
  application does on the page's account outside the command loop (a page it
  shows at an address) it counts with this."
  [p]
  (swap! flight update :busy inc)
  (let [end (fn [_] (swap! flight update :busy dec) (settle!))]
    (.then (js/Promise.resolve p) end end))
  p)

;; (what the live data waits for — the frame a scroll asks what is being read in — is
;; counted as any work of the page's)
(live/counted! busy!)

(defn- by-the-person!
  "`p` is a promise of what the person will do (point at something, answer a
  sheet), awaited by a command in flight: while it is pending the command is not
  counted -> `p`."
  [p]
  (swap! flight update :waits inc)
  (settle!)
  (let [end (fn [_] (swap! flight update :waits dec))]
    (.then p end end))
  p)

(defn- superseded!
  "A drawing that was asked for is not going to be drawn: a later one was asked for."
  []
  (swap! flight update :superseded inc))

(defn when-drawn
  "A promise of the drawing in flight having been applied: resolved when nothing
  the page began is still to end — no command running, no drawing asked for and
  not yet on the page, nothing a drawing asked for afterwards outstanding. At once
  where nothing is in flight. Its value is {superseded: n} — how many drawings
  were asked for meanwhile and not drawn because a later one was. (It does not
  reject: a drawing superseded is followed by the one that superseded it, which
  is what was waited for.)"
  []
  (let [{:keys [timer] :as now} @flight]
    (if (and (still? now) (nil? timer))
      (js/Promise.resolve (js-obj "superseded" 0))
      (unchecked-get (:pending (swap! flight update :pending #(or % (deferred)))) "promise"))))

(defn effect!
  "Say what an effect of the application's own does (one it added to the command
  table: co.fwoar.moldable.ui/extend-table!). `f` is (fn [[a b c] at]) — the
  effect's arguments, substituted, and the element the command came from — and
  answers whether the state changed, or a promise of that."
  [name f]
  (swap! effects assoc name f)
  nil)

(defn plain "An effect's argument as plain data: a presentation's object, or a literal." [x]
  (if (map? x) (:object x) x))

(defn value-text "An effect's argument that is a value, as its text (without the mark of one)." [x]
  (if (and (map? x) (:value? x))
    (str (:object x))
    (let [v (str (plain x))] (if (str/starts-with? v "=") (subs v 1) v))))

;; What an application (or a plugin) adds to a drawing, and to a root's listeners.
;; A hook may be given a key: registering under the same key again replaces it —
;; which is what code reloaded into an open page (a watching compiler) does, so
;; a keyed hook is not run twice after a reload. Without a key each call adds one.

(defn- add-hook [hooks k f]
  (if (and (some? k) (some #(= k (first %)) hooks))
    (mapv (fn [[k' f']] (if (= k k') [k f] [k' f'])) hooks)
    (conj hooks [k f])))

(defonce ^{:doc "What else is done to a UI once it is drawn: [[key (fn [root])] ...]."} drawn (atom []))
(defn on-draw!
  "Have `f` (fn [root]) run on each drawn UI or part of one (to enhance what was
  drawn); `key` names the hook, so that registering it again replaces it."
  ([f] (on-draw! nil f))
  ([key f] (swap! drawn add-hook key f) nil))

(defonce ^{:doc "What else listens on a UI's root: [[key (fn [root])] ...]."} attached (atom []))
(defn on-attach!
  "Have `f` (fn [root]) run when the listener is put on a UI's root (to add its
  own); `key` as for `on-draw!`."
  ([f] (on-attach! nil f))
  ([key f] (swap! attached add-hook key f) nil))

(defonce ^{:doc "What this session may do, where the host says (`operations!`): the
  operations of its capability. nil: what the command table says (\"ops\")."}
  session-ops (atom nil))

(defonce ^:private shell-ui (atom nil)) ; the shell's own command table, read once

(defn- shell-table []
  (or @shell-ui
      (reset! shell-ui (or (some-> ($ "#shell-ui") .-textContent not-empty js/JSON.parse js->clj (get "table")) {}))))

(defonce ^{:doc "The mode the page is in, where a tool has put it in one (the
  designer, designing): {:table {\"commands\" {name command}} :holds {name
  true}} — commands of its own, in force over the frame's and the shown UI's
  while the mode lasts, and which of those that say they are conditional
  (\"tested\") apply now: a mode's conditions are about what the tool holds in
  the browser (a working copy with something to undo), so the tool answers them
  (`mode-holds!`), where a document's :when is answered by the server. :lasts,
  where the tool gave one, says whether the tool is still what is shown. Where
  the tool draws a document of its own (the designer's frame), :state is that
  document's state ({slot value}) and :draw (fn [state]) draws it again: the
  mode's own commands set it as a UI's commands set its state (`set`, `clear`,
  `assign`, `unassign`, `drill`), and the mode is drawn again from it, never
  the UI that is shown — which keeps a state of its own (`rt`). nil: no mode.
  See `mode!`."}
  mode (atom nil))

(defn- mode-now
  "The mode the page is in, or nil: one whose tool is no longer shown (its
  :lasts) has ended."
  []
  (when-let [{:keys [lasts] :as m} @mode]
    (if (or (nil? lasts) (lasts))
      m
      (do (reset! mode nil) nil))))

(defn mode-state
  "The state of the mode's own document ({slot value}), or nil: no mode, or a
  mode with no document of its own (`mode!`)."
  []
  (:state (mode-now)))

(defn mode-state!
  "Change the state of the mode's own document — (apply f state args) — without
  drawing it: what the tool says of itself that no command sets (how its work
  stands). The tool draws it when it draws."
  [f & args]
  (when (:draw (mode-now))
    (apply swap! mode update :state f args)))

(defn- own-command?
  "Is the command called `name` one of the mode's own, in a mode with a document
  of its own? Its effects then act on the mode's state, not the shown UI's."
  [name]
  (boolean (when-let [m (mode-now)]
             (and (:draw m) (contains? (get-in m [:table "commands"]) name)))))

(defn- over-mode
  "A command table with the mode's commands over its own."
  [table]
  (if-let [commands (get-in (mode-now) [:table "commands"])]
    (update table "commands" merge commands)
    table))

(defn- env
  "The interaction's environment: the table of the UI that is showing (the frame's
  own where none is) under the mode's, the input context, the server's answers
  (and the mode's own), and what the session may do where the host said."
  []
  (cond-> (-> (select-keys @rt [:table :context :tested :state])
              (update :table #(over-mode (or % (shell-table))))
              ;; (the answers as the interaction model reads them: the commands' with the translators')
              (update :tested assoc "commands" (merge (:holds @rt) (:holds (mode-now)))))
    (some? @session-ops) (assoc :ops @session-ops)))

(defonce ^:private contexts (js/WeakMap.)) ; element -> :frame or :shown

(defn context!
  "Say whose context the element `el` holds (facts#84690bb9, facts#7c369f34): :frame,
  the frame's own (its table: the root's, which every context inherits); :shown, the
  UI shown (its table); nil, neither any more. A context is registered on the element
  that holds what it drew — the frame on the shell, the shown UI on each place it
  fills or on its own root — and a presentation, which registers none, is answered
  by the nearest around it."
  [el which]
  (when el (if which (.set contexts el which) (.delete contexts el))))

(defn- context-of
  "Whose context `el` is in: the nearest registered around it (`context!`), else the
  shown UI's (a UI shown alone, a sheet raised over it)."
  [el]
  (loop [e el]
    (cond (nil? e)         :shown
          (.has contexts e) (.get contexts e)
          :else            (recur (.-parentElement e)))))

(defn- env-of
  "The interaction's environment for a presentation: the table of the context it is
  drawn in (`context-of`) — a translator applies only where what registered it drew
  (facts#b5da7b21): the frame's own presentations (its sidebar, its bar) have the
  frame's table alone, the shown UI's have its table."
  [p]
  (if (= :frame (context-of (:el p)))
    (assoc (env) :table (over-mode (shell-table)))
    (env)))

;; Enablement. A command says when it applies (its operations, its :when:
;; co.fwoar.moldable.interact/enabled?), and what names a command that does not
;; is drawn so: a gadget (`data-command`, `data-value-command`,
;; `data-form-command`, `data-submit-command`, `data-accept-command`) is disabled, and what is drawn for
;; a command's sake alone (`data-when-command`: the command's name) is not there
;; at all (hidden) — wherever on the page it is, the frame's included. Nothing
;; else shows or hides a control by what the session may do.

(def ^:private gadget-attributes ["command" "value-command" "form-command" "submit-command" "accept-command"])

(defn command-enabled?
  "May the command called `name` be run now (co.fwoar.moldable.interact/enabled?)?
  Asked with its arguments as written (`supplied`; `given`: what their names
  stand for), one whose :when is about an object it is given is answered for it."
  ([name] (interact/enabled? (env) name))
  ([name supplied given] (interact/enabled? (env) name supplied given)))

(declare table-in-force)

(defn enablement!
  "Draw every gadget on the page as its command stands: one whose command is
  not enabled is disabled (a control cannot be used; anything else says
  aria-disabled and is .ui-disabled), saying why — what would enable it
  (`interact/hint`, facts#1c19c138): data-command-hint, and a title where it has
  none; one drawn only for a command's sake (data-when-command, a toolbar's item)
  is hidden only where the session may not run its command at all, or where it is
  a toggle that does not apply (its twin stands in its place:
  co.fwoar.moldable.command-views), and otherwise drawn disabled as any gadget is
  (facts#6caa95e8, facts#80164612); one whose command is no command of the table in
  force at all is left as the server drew it, never shown by this (what was drawn for
  the page shown, once no page is: facts#4742a609). Only
  what this put there is taken away again: a control a component drew disabled
  stays so. (The server draws the same marks: co.fwoar.moldable.ui/disabled-html.)"
  []
  (let [e      (env)
        memo   (atom {})
        ;; (asked of the command as the gadget writes it: what it gives the command
        ;; — the object a view presents — is what a :when about it is answered for)
        on?    (fn [command] (if (contains? @memo command)
                               (@memo command)
                               (let [v (interact/enabled? e (first command) (rest command) nil)]
                                 (swap! memo assoc command v)
                                 v)))
        named  (fn [el attr] (try (let [c (js->clj (js/JSON.parse (dom/data el attr)))] (when (sequential? c) (vec c)))
                                  (catch :default _ nil)))]
    (let [toggles (command-views/toggles (table-in-force))
          held    (interact/hidden e (set (remove #(on? [%]) toggles)) toggles)
          known   (get (table-in-force) "commands")]
      (doseq [el ($$ js/document "[data-when-command]")
              :let [c (dom/data el "when-command")]]
        ;; (one whose command is no command of the table in force is left as it was
        ;; drawn: the server drew it for what the session may do, and nothing here can
        ;; say otherwise — facts#4742a609)
        (when (contains? known c)
          (set! (.-hidden el) (contains? held c)))))
    (doseq [attr gadget-attributes
            el   ($$ js/document (str "[data-" attr "]"))
            :let [command (or (named el attr) [nil])
                  off?  (not (on? command))
                  ours? (.hasAttribute el "data-command-disabled")]]
      (cond
        (and off? (not ours?) (not (.-disabled el)))
        (let [why (interact/hint e (first command) (rest command) nil)]
          (.setAttribute el "data-command-disabled" "")
          (.setAttribute el "aria-disabled" "true")
          (dom/class! el "ui-disabled" true)
          (when (dom/matches? el "button, input, select, textarea") (set! (.-disabled el) true))
          (when (seq why)
            (.setAttribute el "data-command-hint" why)
            (when-not (.hasAttribute el "title") (.setAttribute el "title" why))))
        (and (not off?) ours?)
        (do (.removeAttribute el "data-command-disabled")
            (.removeAttribute el "aria-disabled")
            (dom/class! el "ui-disabled" false)
            (when (dom/matches? el "button, input, select, textarea") (set! (.-disabled el) false))
            ;; (the title this put there goes with the hint)
            (when (= (.getAttribute el "title") (.getAttribute el "data-command-hint")) (.removeAttribute el "title"))
            (.removeAttribute el "data-command-hint"))))))

(defn operations!
  "The host says what this session may do: the operations of its capability
  ([\"read\" \"ask\" …]; nil: as the command table says). What is on the page is
  drawn again as its commands now stand."
  [ops]
  (reset! session-ops (when (some? ops) (vec ops)))
  (enablement!))

(declare commands!)

(defn leave!
  "No document is showing (the frame shows something that is not a UI's: a list, an
  application's own screen): the commands are the frame's own, in no state, so one
  that asks about what a document holds (a :when over a slot) does not apply."
  []
  ;; whatever tool had the page in a mode is gone with what it showed
  (when @mode (reset! mode nil) (commands!))
  (swap! rt assoc :name nil :table nil :state {} :tested {} :holds {}))

;; what can be done follows the running UI: its table, its answers
(add-watch rt ::enablement
           (fn [_ _ old new]
             (when (or (not (identical? (:table old) (:table new)))
                       (not= (:holds old) (:holds new)))
               (enablement!))))

(defn- address "The address being shown: its path and query." []
  (str (.-pathname js/location) (.-search js/location)))

(def list-document
  "The document that lists the UIs there are: what the address of no UI in
  particular shows (`show-ui` with no name — /ui). One of the screens the
  framework comes with, and the application's to change like any other."
  "uis")

(defn- listed?
  "Is what is showing the list of UIs (the address of no UI in particular)?"
  []
  (let [cur (dom/current)]
    (and (= "ui" (get cur "kind")) (str/blank? (get cur "name")))))

(defn- address-path "The path of the address being shown." [] (.-pathname js/location))

(defn- ui-address
  "The address a UI is shown at: the route table's for showing it (`show-ui` with
  its name), else the host's (/ui/<name>)."
  [name]
  (or (:path (route/path-for (route/table) "show-ui" {"name" name}))
      (dom/ui-href name)))

(defn ui-path [name given]
  (str (dom/api "ui/" (enc name))
       (when (seq given) (str "?state=" (enc (js/JSON.stringify (clj->js given)))))))

;; ------------------------------------------------------------------ presenting

(defn- views-of
  "The views with a table of their own an element is drawn inside, the innermost
  first: what the elements around it say (`data-scope`, on the first element of
  what such a view drew; a view that is all of another's drawing shares its
  element, the inner named first)."
  [el]
  (loop [at (dom/closest el "[data-scope]") out []]
    (if at
      (recur (some-> (.-parentElement at) (dom/closest "[data-scope]"))
             (into out (remove str/blank?) (str/split (dom/data at "scope") #" ")))
      out)))

(defn presentation-at
  "The innermost presentation at an event target -> {:el :type :object :eid
  :view :views}, or nil. `:views`: the views it is drawn inside whose own
  translators may apply to it (co.fwoar.moldable.interact/applicable)."
  [target root]
  (let [el (dom/closest target "[data-pt]")]
    (when (and el (.contains root el))
      {:el     el
       :views  (not-empty (views-of el))
       :type   (dom/data el "pt")
       :also   (some-> (dom/data el "pisa") (str/split #" ")) ; its computed types
       :object (dom/data el "pobj")
       :value? (some? (dom/data el "pvalue")) ; a plain value, not an entity
       :prose? (some? (dom/data el "pprose")) ; text a reader reads and selects
       :eid    (some-> (dom/data el "eid") js/Number)
       :view   (some-> (dom/closest el ".ui-view") (dom/data "view"))})))

(defn presentations-around
  "Every presentation an event target is in -> [presentation ...], the innermost
  first (`presentation-at`'s, and), among them the **regions** (:region? true):
  what a view drew of an object is, all of it, a presentation of the object
  (`data-presents`). One answers where nothing inside it does: a command that
  wants such an object, the menu, describing it, something dropped on it. A plain
  click on one does nothing and it is not dragged: it is read, and its text
  selected."
  [target root]
  (loop [el (dom/closest target "[data-pt],[data-presents]") out []]
    (if-not (and el (.contains root el))
      out
      (recur (some-> (.-parentElement el) (dom/closest "[data-pt],[data-presents]"))
             (cond-> out
               (dom/data el "pt") (conj (presentation-at el root))
               (dom/data el "presents")
               (into (for [[object type also value?] (js->clj (js/JSON.parse (dom/data el "presents")))]
                       {:el el :views (not-empty (views-of el)) :type type :object object
                        :also (not-empty also) :value? value? :region? true})))))))

(declare fire!)

(declare hear-on!)
(declare pointer-doc!)
(declare held-files files-drawn! reads-of live-near accepted-done!)
(declare node-click!)

;; ------------------------------------------------------------------- layout
;;
;; Two things a drawing cannot know and a script adds: how tall the window is —
;; a stack that fills it (:fill) is told how much room there is under where it
;; starts — and the rows of a long table beyond the first, which are asked for
;; as the table is scrolled to its end. Both read right before either runs: the
;; stack has a height of its own to begin with, the table says how many rows
;; there are.

(defn- fit!
  "Tell each stack that fills the window how tall it may be: from where it starts
  (in the page, scrolled to its top) to the window's foot."
  []
  (doseq [el ($$ js/document ".ui-stack.ui-fill")]
    (let [top  (+ (.-top (.getBoundingClientRect el)) (.-scrollY js/window))
          room (- (.-innerHeight js/window) (min top (* 0.6 (.-innerHeight js/window))) 20)]
      (.setProperty (.-style el) "--ui-fill-height" (str (max 320 (js/Math.floor room)) "px")))))

(defonce ^{:doc "The window resized: the stacks that fill it are told again."} fitting
  (do (.addEventListener js/window "resize" (fn [_] (fit!))) true))

(defn- more-rows!
  "A long table scrolled near its end: the next rows are asked for (in the order
  it is sorted) and added, until it has them all."
  [out]
  (let [fig  (dom/closest out ".ui-view")
        note ($ out ".g-more[data-total]")
        body ($ out "table.g-table > tbody")]
    (when (and fig note body (not (dom/data out "loading"))
               (>= (+ (.-scrollTop out) (.-clientHeight out)) (- (.-scrollHeight out) 240)))
      (let [shown (js/Number (dom/data note "shown"))
            total (js/Number (dom/data note "total"))
            th    ($ out "th.asc, th.desc")]
        (dom/data! out "loading" "1")
        (-> (dom/graph-render (dom/data fig "q")
                              (js/JSON.parse (or (dom/data fig "in") "[]"))
                              "table"
                              (cond-> {:offset shown}
                                th (assoc :sort (js/Number (dom/data th "col")) :desc (.contains (.-classList th) "desc"))
                                (dom/data fig "types") (assoc :types (js->clj (js/JSON.parse (dom/data fig "types"))))
                              (dom/data fig "headings") (assoc :headings (js->clj (js/JSON.parse (dom/data fig "headings"))))))
            (.then (fn [html]
                     (let [before (.-length (.-rows body))]
                       (.insertAdjacentHTML body "beforeend" html)
                       (let [now (+ shown (- (.-length (.-rows body)) before))]
                         (if (or (>= now total) (= now shown))
                           (.remove note)
                           (do (dom/data! note "shown" (str now))
                               (dom/text! note (str "showing " now " of " total " rows"))))))))
            (.catch (fn [e] (pointer-doc! (.-message e))))
            (.finally (fn [] (.removeAttribute out "data-loading"))))))))

(defn- attach-table-scroll!
  "Attach passive lazy-row scroll listeners to table views under `root`."
  [root]
  (doseq [out ($$ (or (dom/closest root ".ui-root") root) ".ui-view[data-view=\"table\"] > .dl-out")
          :when (not (dom/data out "rows"))]
    (dom/data! out "rows" "1")
    (.addEventListener out "scroll" (fn [_] (more-rows! out)) #js {:passive true})))

(defn- interactive!
  "What the server drew of a query in `box` made interactive (`dom/hydrate-view!`),
  `fig` the element it belongs to: a draggable graph takes its nodes' clicks itself,
  and hands a click back through the command loop on that node's presentation; its
  simulation is stopped when `fig` is evicted."
  [fig box what]
  (let [res (dom/hydrate-view! box what (fn [eid & [ev]] (node-click! fig eid ev)))]
    (when (and res (.-then res))
      ;; (a graph's layout — its script loaded, its simulation started — is the
      ;; page's doing: counted, so `when-drawn` says when it is laid out)
      (busy! res)
      (.then res (fn [^js sim]
                   (when sim
                     (if (.-isConnected fig)
                       (dom/on-evict! fig (fn [] (when (.-stop sim) (.stop sim))))
                       (when (.-stop sim) (.stop sim)))))))))

(defn hydrate!
  "Direct manipulation, which is not a command: a force graph can be dragged,
  panned and zoomed (co.fwoar.moldable.force). Everything else is whole as the server drew it,
  and what can be done to it is a gadget's command. A graph is laid out for its
  box, so one in a hidden tab waits until its tab is shown (`shown?`)."
  ([root] (hydrate! root false))
  ([root shown?]
   (doseq [[_ f] @drawn] (f root)) ; what the application adds to a drawing (typeset formulas)
   (files-drawn!) ; what :files gadgets hold is what is drawn of them
   (fit!)
   ;; a table's box scrolls: near its end, the next rows are asked for (scroll does
   ;; not bubble, so each box listens; once)
   (attach-table-scroll! root)
   ;; menus that remember their last choice (outside modal sheets) begin on it
   (sheet/recall! root)
   ;; a :dialog whose slot holds something is shown as a sheet
   (sheet/attach! (or (dom/closest root ".ui-root") root) (fn [] @escape-used))
   (doseq [fig (if (dom/matches? root ".ui-view") [root] ($$ root ".ui-view"))
           :let [view (dom/data fig "view")]
           :when (and (= "graph" view)
                      (not (dom/data fig "waiting"))
                      (or shown? (not (dom/closest fig ".ui-tab-panel[hidden]"))))]
     (interactive! fig ($ fig ".dl-out")
                   {:src    (dom/data fig "q")
                    :inputs (js/JSON.parse (or (dom/data fig "in") "[]"))
                    :view   view
                    :opts   (if-let [h (dom/data fig "height")] {:height (js/Number h)} {})}))
   ;; a query's answer (the :query component): a table sorted again by its headings, a
   ;; graph dragged
   (doseq [out (if (dom/matches? root ".ui-query-out") [root] ($$ root ".ui-query-out"))
           :when (or shown? (not (dom/closest out ".ui-tab-panel[hidden]")))]
     (interactive! out out
                   {:src    (dom/data out "q")
                    :inputs (js/JSON.parse (or (dom/data out "in") "[]"))
                    :view   (dom/data out "view")
                    :opts   {}}))))

(def ^:private opaque-selector
  ".ui-region, .ui-view[data-view=\"graph\"], .ui-view[data-view=\"timeline\"], .ui-query-out, .ui-markdown, .ui-sheet")

;; An inspector comes with only the view it shows worked out. Another's panel
;; comes empty and marked (data-pending), and is drawn when its tab is chosen:
;; the page's host draws it from the view's data, where it has the framework's
;; renderer (`:view-html`), and the store is asked for its drawing where it has
;; not. Neither is a new address or a new drawing of the UI: the tab chosen stays
;; what the browser remembers, as it was when every view came drawn.
;;
;; What a view was drawn here of is kept (co.fwoar.moldable.kept), under what the
;; last drawing of the UI said it was made over (its "basis": the graph, the
;; document, the library, the reader): the UI drawn again over the same, a panel
;; is drawn from what is kept and nothing is asked; another graph, object or state
;; is asked for again.

(declare load-applicable!)

(defonce ^{:private true :doc "What a panel drawn here was drawn of: panel -> the object and the state, as text."}
  panel-drawn (js/WeakMap.))

(defonce ^{:private true :doc "How many times the UI has been drawn: where a drawing said no basis, what a view drawn here read may be another after each."}
  drawings (atom 0))

(defonce ^{:private true :doc "The views drawn here, kept: what each was drawn of (`drawn-of`) -> a promise of its panel's HTML (co.fwoar.moldable.kept)."}
  views-kept (atom kept/none))

(defn- asked-of
  "What one view of the object an inspector shows is asked for with: the UI, its
  state, the object and the view."
  [inspector view]
  {:name   (:name @rt)
   :source (or (:source @rt) "")
   :state  (into {} (remove (comp nil? val) (:state @rt)))
   :object (dom/data inspector "ref")
   :view   view
   :type   (dom/data inspector "type")})

(defn- drawn-of
  "What a view of the object an inspector shows is drawn of, as text: the UI, the
  state it is in, the object, the view, and what the last drawing of the UI was
  made over — or, where that drawing said nothing of it, which drawing it was."
  [inspector view]
  (kept/view-key (assoc (asked-of inspector view)
                        :basis (or (:basis @rt) (str "drawing " @drawings)))))

(defonce ^{:private true :doc "The request each panel's view was last asked with: panel -> its controller (`dom/supersede!`)."}
  panel-asking (js/WeakMap.))

(defn- view-html
  "One view of the object an inspector shows -> a promise of what its panel holds.
  `signal` aborts the request for it."
  [inspector view signal]
  (let [asked (asked-of inspector view)]
    (if-let [f (:view-html @dom/host)]
      (js/Promise.resolve (f (assoc asked :signal signal)))
      (-> (dom/post-json (dom/api "ui-view") (assoc asked :draw true) {:signal signal})
          (.then (fn [out] (get out "html")))))))

(defn- draw-panel!
  "Draw the view a panel is for, of the object its inspector now shows. Kept, it is
  drawn from what is kept, and nothing is asked (co.fwoar.moldable.kept); drawn of
  this already, or on its way, it is left. A panel asked for again before it came is
  drawn once, with what was asked last: the request it was first asked with is
  aborted (and an answer that came all the same is not drawn)."
  [inspector panel]
  (let [view (dom/data panel "tab")
        of   (drawn-of inspector view)]
    ;; (the drawing of the UI put it back as it came, empty: drawn again)
    (when-not (and (= of (.get panel-drawn panel)) (not= "1" (dom/data panel "pending")))
      (.set panel-drawn panel of)
      (let [held (kept/recall @views-kept of)
            html (or held
                     (let [p (busy! (view-html inspector view (dom/supersede! panel-asking panel)))]
                       (swap! views-kept kept/remember of p)
                       ;; (what failed is not kept: asked again)
                       (.catch p (fn [_] (swap! views-kept kept/forget of p)))
                       p))]
        (when (and (dom/data panel "pending") (not held))
          (dom/data! panel "pending" "asked")
          (dom/draw! panel "<p class=\"g-empty ui-waiting\">…</p>"))
        (-> html
            (.then (fn [html]
                     ;; (still there, and still wanted of this object in this state)
                     (when (and (.-isConnected panel) (= of (.get panel-drawn panel)))
                       (.removeAttribute panel "data-pending")
                       (dom/draw! panel (or html "<p class=\"g-empty\">this view does not apply here</p>")
                                  {:opaque   opaque-selector
                                   :replaced (fn [el] (hydrate! el true))})
                       (load-applicable! (or (dom/closest panel ".ui-root") panel)))))
            (.catch (fn [e]
                      (when (and (.-isConnected panel) (= of (.get panel-drawn panel)))
                        ;; (asked again the next time its tab is chosen — or now, where
                        ;; another panel's request it shared was the one aborted)
                        (.delete panel-drawn panel)
                        (if (dom/aborted? e)
                          (draw-panel! inspector panel)
                          ;; (what went wrong said, and a way to ask again: the tab's own
                          ;; command, which asks for what failed — as a native port's
                          ;; pending view offers Try Again)
                          (dom/draw! panel (str "<div class=\"ui-view-failed\" role=\"alert\"><p class=\"g-err\">This view could not be drawn: "
                                                "<span class=\"mono\">" (esc (or (not-empty (.-message e)) (str e))) "</span></p>"
                                                "<button class=\"ui-button\" data-command=\""
                                                (esc (js/JSON.stringify (clj->js ["show-tab" view]))) "\">Try again</button></div>")))))))))))

(defn- scrolled
  "Where the window and everything around `el` that scrolls stand: [[scroller top]]."
  [el]
  (cons [js/window (.-scrollY js/window)]
        (for [e (take-while some? (iterate #(.-parentElement %) (.-parentElement el)))
              :when (pos? (.-scrollTop e))]
          [e (.-scrollTop e)])))

(defn- show-tab!
  "An inspector shows one of its views at a time. A tab chosen by hand stays where
  it was pressed: a view shorter than the one it replaces would shorten what
  scrolls and so move the tabs from under the pointer, so the inspector keeps the
  height that leaves them in place — until the next tab is shown."
  [inspector name remember?]
  (when inspector
    (let [mine (fn [sel] (filter #(= inspector (dom/closest % ".ui-inspector")) ($$ inspector sel)))]
      (when (some #(= name (dom/data % "tab")) (mine ".ui-tabs [data-tab]"))
        (let [bar   (when remember? (first (mine ".ui-tabs")))
              stood (when bar (doall (scrolled inspector)))
              was   (when bar (.-height (.getBoundingClientRect inspector)))]
          ;; (held at the height it had while the views change places, so nothing
          ;; that scrolls is ever too short for where it stands)
          (set! (.. inspector -style -minHeight) (if bar (str was "px") ""))
          (doseq [b (mine ".ui-tabs [data-tab]")]
            (dom/class! b "active" (= name (dom/data b "tab"))))
          (doseq [panel (mine ".ui-tab-panel")]
            (set! (.-hidden panel) (not= name (dom/data panel "tab")))
            (when-not (.-hidden panel)
              (cond
                ;; not worked out yet, or drawn here: drawn, of what is shown now
                (or (dom/data panel "pending") (.has panel-drawn panel))
                (draw-panel! inspector panel)

                (not (dom/data panel "hydrated"))
                (do (dom/data! panel "hydrated" "1")
                    (hydrate! panel true)))))
          ;; (and then let go of as much of that height as every scroller can spare:
          ;; a view that is still to come is a line high, and a short one stays short
          ;; wherever the page is not scrolled past it)
          (when bar
            (let [spare (apply min (for [[scroller at] stood
                                         :let [box (if (= scroller js/window) (.-documentElement js/document) scroller)]]
                                     (- (.-scrollHeight box) (+ at (.-clientHeight box)))))]
              (set! (.. inspector -style -minHeight)
                    (if (>= spare was) "" (str (- was (max 0 spare)) "px"))))))
        (when remember?
          (swap! tabs assoc (dom/data inspector "type") name))))))

(defn restore-tabs! [root]
  (doseq [ins (if (dom/matches? root ".ui-inspector") [root] ($$ root ".ui-inspector"))]
    (when-let [first-tab ($ ins ".ui-tabs [data-tab]")]
      (show-tab! ins (or (@tabs (dom/data ins "type")) (dom/data first-tab "tab")) false))))

(defn- refresh-panels!
  "After the UI is drawn again: a panel drawn here is not in the new drawing, so
  it is drawn again where it is showing (one that is hidden, when its tab is next
  chosen): what it read may be another now."
  [root]
  (doseq [ins ($$ root ".ui-inspector")
          panel ($$ ins ".ui-tab-panel")
          :when (and (= ins (dom/closest panel ".ui-inspector"))
                     (.has panel-drawn panel)
                     (not (.-hidden panel)))]
    (draw-panel! ins panel)))

(defonce ^{:private true :doc "The request that last asked what applies (`dom/supersede!`)."}
  applicable-asking (atom nil))

(defn load-applicable!
  "Ask the server which tested translators (a :when or a :value query) apply to
  the objects now on the page -> a promise. (Which commands that say :when apply
  came with the drawing — :holds — and the answer says it again for the state
  the UI is now in.) Asked again before the answer came — the page has been drawn
  again — the earlier request is aborted: its answer was about a page that is no
  longer the one showing."
  [root]
  (dom/abandon! applicable-asking)
  (swap! rt assoc :tested {})
  (enablement!) ; what was just drawn, as its commands stand
  (let [marked  (into [] (mapcat (fn [el] (filter #(= el (:el %)) (presentations-around el root))))
                      ($$ root "[data-pobj],[data-presents]"))
        shown   (vec (distinct (keep #(when (:object %) (interact/object-key %)) marked)))
        ;; a command whose :when asks about an object it is given is answered for
        ;; each object: for what the gadgets here give such commands (a view's
        ;; button, the object the view presents), and for the objects on the page
        ;; that could be given one (a translator's gesture) — asked only where
        ;; there is either
        table   (:table @rt)
        asked   (interact/asks-about table)
        given   (when (some #(and (map? %) (get % "about")) (vals (get table "commands")))
                  (distinct
                   (for [attr gadget-attributes
                         el   ($$ root (str "[data-" attr "]"))
                         :let [[name & supplied] (try (js->clj (js/JSON.parse (dom/data el attr))) (catch :default _ nil))
                               k (when (string? name)
                                   (interact/about (get-in table ["commands" name]) supplied nil nil))]
                         :when k]
                     k)))
        fits?   (and (seq asked)
                     (some (fn [{:keys [type value? also]}]
                             (some asked (interact/ancestors-of table type value? also)))
                           marked))
        objects (vec (distinct (concat shown given)))]
    (if (or (empty? objects)
            (and (not-any? #(get % "tested") (get table "translators"))
                 (empty? given)
                 (not fits?)))
      (js/Promise.resolve nil)
      (-> (busy! (dom/post-json (dom/api "ui-applicable")
                                ;; a designer asks about its working copy, which is not on the server
                                {:name (:name @rt) :source (or (:source @rt) "") :objects objects
                                 :state (into {} (remove (comp nil? val) (:state @rt)))}
                                {:signal (dom/supersede! applicable-asking)}))
          (.then (fn [out] (swap! rt #(assoc % :tested (dissoc out "commands")
                                                :holds (get out "commands" (:holds %))))))
          (.catch (fn [_] nil)))))) ; tested translators stay inapplicable

;; ------------------------------------------------------------------- redrawing

;; ------------------------------------------------------------------- gestures
;;
;; What a gesture answers with — the line saying what a click would do, the menu,
;; an entity described — is put **where the gesture was made**. A sheet (a modal
;; <dialog>) is over the UI and everything outside it is inert, so while one is
;; open those are the sheet's: its own line (its place kept, so nothing moves
;; when it is written), a menu inside it and over it, the description in it.
;; And Escape undoes one thing, the innermost: a menu, then a pending choice
;; (accepting), then the sheet.

(defn- open-sheet
  "The sheet a gesture is made in while one is open: the last opened."
  []
  (last ($$ js/document "dialog.ui-sheet[open]")))

(defn- pointer-doc!
  "Say, in the line under the UI, what a click on what is pointed at would do.
  While a sheet is open the line under the UI is behind it: the sheet has a line
  of its own (drawn with it; made here where it is not), and the one behind is
  left empty."
  [text]
  (if-let [sheet (open-sheet)]
    (let [line (or ($ sheet ":scope > .ui-pointer-doc")
                   (let [el (.createElement js/document "div")]
                     (set! (.-className el) "ui-pointer-doc mono")
                     (.setAttribute el "aria-live" "off")
                     (.appendChild sheet el)
                     el))]
      (dom/text! ($ "#ui-pointer-doc") "")
      (dom/text! line text))
    (dom/text! ($ "#ui-pointer-doc") text)))

(defn- showing?
  "Is the UI called `name` still what the viewer shows? As /ui/<name>, or as a
  page's view (show-page)."
  [name]
  (let [cur (dom/current)]
    ;; (the address of no UI in particular shows the document that lists them)
    (or (and (= name (get cur "name")) (or (= "ui" (get cur "kind")) (true? (get cur "ui"))))
        (and (listed?) (= name list-document)))))

(defn apply-ui!
  "Apply a server or local UI response (`records` tree or `html` string) into
  `root` using CLIM keyed reconciliation, hydration, and column scroll alignment.
  (A designer trying its working copy draws the copy again with it.)"
  [root ui]
  (swap! rt assoc :state (get ui "state") :basis (get ui "basis"))
  (swap! drawings inc)
  ;; which of its commands that say :when apply in this state
  (when (contains? ui "tested")
    (swap! rt assoc :holds (get-in ui ["tested" "commands"] {})))
  (let [opts {:opaque   opaque-selector
              :replaced (fn [el] (hydrate! el) (restore-tabs! el))}]
    (if-let [recs (get ui "records")]
      (replay/replay-into! (:history @rt) root recs opts)
      (let [fresh (doto (.createElement js/document "div") (dom/html! (get ui "html")))]
        (dom/draw! root (.-innerHTML (.-firstElementChild fresh)) opts))))
  (attach-table-scroll! root)
  (fit!)
  ;; a drill-down grows to the right: keep its newest pane in view
  (doseq [cols ($$ root ".ui-columns")]
    (.scrollTo cols #js {:left (.-scrollWidth cols) :behavior "smooth"}))
  (refresh-panels! root)
  (load-applicable! root))

(defonce ^{:private true
           :doc "How many drawings have been asked for: an answer is drawn only if no
  drawing was asked for after it."}
  asked (atom 0))

(defonce ^{:private true :doc "The request of the drawing last asked for (`dom/supersede!`)."}
  redrawing (atom nil))

(defn redraw!
  "Draw the UI again in the current state, changing on the page what differs
  between the last drawing and this one (`dom/draw!`): what the state did not
  change is left as it is — a view's sort order, a dragged graph, a field being
  typed in. -> a promise. The state is put in the address as a step of the
  history unless `push?` is false (the UI brought back as it was: `return!`).

  Only the drawing last asked for is drawn. The answers to two requests may come
  in either order, and an answer carries the state it was drawn in: one that
  arrived after the state had changed again would put the earlier state back —
  for good, if it was the later to arrive. So a drawing asked for while another
  is on its way aborts that one's request (`dom/supersede!`), which ends there
  and then; and an answer that arrived all the same is still not drawn."
  ([] (redraw! true))
  ([push?]
  (let [{:keys [name draw] hist :history} @rt
        given (into {} (remove (comp nil? val) (:state @rt)))
        turn  (swap! asked inc)]
    (if draw
      (let [out (draw given)] ; a designer's working copy: it draws itself
        (when (and out (.-then out)) (busy! out))
        out)
      (do
        ;; the state travels in the address — unless the UI is a page's view, whose
        ;; address is the page's own — at the address the route table gives the UI
        ;; (a row of its own, as /graph is; else /ui/<name>)
        (when (and push? (not (:route @rt)))
          (let [href (str (if (listed?) (address-path) (ui-address name))
                          (let [q (interact/state-query given)] (when (seq q) (str "?" q))))]
            (.pushState js/history nil "" href)
            (swap! rt assoc :href href)))
        (let [root   (dom/mount ".ui-root")
              known  (if (and root hist) (replay/known-tokens hist root) {})
              signal (dom/supersede! redrawing)]
          (busy!
           (-> (dom/post-json (dom/api "ui-records") {:name name :state given :known known} {:signal signal})
               (.catch (fn [e]
                         (if (= "unknown endpoint" (.-message e))
                           (dom/fetch-json (ui-path name given) {:signal signal})
                           (throw e))))
               (.then
                (fn [ui]
                  (let [root (dom/mount ".ui-root")]
                    (if (and root (showing? name) (= turn @asked))
                      (apply-ui! root ui)
                      (superseded!)))))
               ;; (aborted: a later drawing was asked for, and says what there is to say)
               (.catch (fn [e] (if (dom/aborted? e) (superseded!) (pointer-doc! (.-message e)))))))))))))

;; -------------------------------------------------------------------- commands

(defonce ^{:private true :doc "The request each completing field's offers were last asked with: field -> its controller (`dom/supersede!`)."}
  field-asking (js/WeakMap.))

(declare explain! sort-view! show show-whole set-aside! settle-sheet! run-command! ask-in-sheet! strict-fields-settled!
         settled-choice!
         follow-sheet! sheet-stale?
         name-accepting! palette! palette-draw! palette-selected env-in-force field-options)

(defn- apple?
  "Is this one of Apple's machines? (Where \"cmd\" is ⌘, and elsewhere Ctrl.)"
  []
  (boolean (re-find #"Mac|iPhone|iPad" (str (.-platform js/navigator)))))

(defn- run-effect!
  "Do one effect -> a promise of whether the state changed. `at` is the element
  the command came from (a gadget, or the presentation a translator fired on):
  the effects that act on a view find the view from it. `own?`: the command is
  the mode's own (`own-command?`), and the state its effects set is the mode's."
  [[effect a b c d e f :as form] at own?]
  (let [done    (fn [changed?] (js/Promise.resolve (boolean changed?)))
        object  (fn [p] (when (map? p) (:object p)))
        ;; an argument as plain data: a presentation's object, or a literal
        plain   (fn [x] (if (map? x) (:object x) x))
        ;; what a gadget's assign puts in a slot: an object's ref, a value with its
        ;; mark; empty clears it (a field emptied holds nothing); a literal true,
        ;; false or number written in the command, as it is
        stored  (fn [x] (cond (map? x) (when (seq (str (:object x))) (interact/object-key x))
                              (or (boolean? x) (number? x)) x
                              :else (not-empty x)))
        ;; what a set puts in a slot: what it was given, the empty text included —
        ;; only `clear` (and `unassign`) empties a slot
        given   (fn [x] (if (map? x) (when (some? (:object x)) (interact/object-key x)) x))
        ;; the state the effects set: the shown UI's, or the mode's own
        held    (fn [] (if own? (:state @mode) (:state @rt)))
        put!    (fn [slot v] (if own? (swap! mode assoc-in [:state slot] v) (swap! rt assoc-in [:state slot] v)))]
    (case effect
      ;; those that only move what is on the screen
      "fold"      (do (live/fold! (plain a)) (done false))
      "scroll-to" (do (live/scroll-to! (plain a)) (done false))
      "scroll"    (do (live/scroll-main! (plain a)) (done false))
      ;; what a document's parts offer: text to the clipboard, an address beside the
      ;; application
      "copy"      (-> (.writeText (.-clipboard js/navigator) (str (plain a)))
                      (.then (fn [_] (pointer-doc! "copied") false))
                      (.catch (fn [e] (pointer-doc! (str "not copied: " (.-message e))) false)))
      "copy-link" (let [href (str (.-origin js/location) (.-pathname js/location) (.-search js/location)
                                  "#" (enc (str (plain a))))]
                      (-> (.writeText (.-clipboard js/navigator) href)
                          (.then (fn [_] (pointer-doc! "link copied") false))
                          (.catch (fn [e] (pointer-doc! (str "not copied: " (.-message e))) false))))
      "open-url"  (do (.open js/window (str (plain a)) "_blank" "noopener") (done false))
      ;; what is shown, as it now is: the application's, where it holds what came
      ;; underneath (`effect!` "reload"), else the UI drawn again where it stands
      "reload"    (if-let [f (get @effects "reload")]
                    (-> (js/Promise.resolve (f [] at)) (.then boolean))
                    (.then (js/Promise.resolve (redraw! false)) (fn [_] false)))
      ;; what an address shows: a UI by its name (the rest of the route table's
      ;; commands are the application's)
      "show-ui"   (do (show (str (plain a))) (done false))
      ;; the designer, on a UI by its name: one there is, or a new one. A name is
      ;; what a file can be called (a view's: view:<tag>)
      "design-ui" (let [name (str/trim (value-text a))]
                    (if (re-matches #"(view:)?[A-Za-z0-9_-]+" name)
                      (dom/navigate! (str (dom/ui-href name) "?design=1"))
                      (pointer-doc! "a UI's name is letters, digits, - and _"))
                    (done false))
      "design-shown" (do (if-let [name (not-empty (str (:name @rt)))]
                           (dom/navigate! (str (dom/ui-href name) "?design=1"))
                           (pointer-doc! "there is no view here to design"))
                         (done false))
      ;; … and on a new one a model is to draft from what was asked for: named from
      ;; the request's first words, a name no UI has yet. (The designer shows the
      ;; models and asks nothing until one is chosen.)
      "ask-for-ui" (let [ask (str/trim (value-text a))]
                     (if (str/blank? ask)
                       (done false)
                       (-> (dom/fetch-json (dom/api "ui"))
                           (.then (fn [{:strs [uis]}]
                                    (let [words (take 4 (remove #{"the" "a" "an" "of" "my" "me" "i" "show" "find" "for" "to" "and" "all"}
                                                                (re-seq #"[a-z0-9]+" (str/lower-case ask))))
                                          base  (if (seq words) (str/join "-" words) "asked")
                                          taken (set (map #(get % "name") uis))
                                          name  (first (remove taken (cons base (map #(str base "-" %) (iterate inc 2)))))]
                                      (dom/navigate! (str (dom/ui-href name) "?design=1&first=prompt&ask=" (enc ask)))
                                      false)))
                           (.catch (fn [e] (pointer-doc! (.-message e)) false)))))

      ;; molding in place: the designer on a view, with the object in hand — the
      ;; address the inspector's "✎ design this view" link has, so it opens over the
      ;; UI that is showing (`set-aside!`)
      ;; (with a type, the third: a new view of that kind, begun from a prompt — the
      ;; "+ view" link's address)
      "design"   (do (dom/navigate! (str (dom/ui-href (str "view:" (plain a))) (routes/design-query (plain b) (plain c))))
                     (done false))
      ;; a link that presents the object goes where it links (a section of the page)
      "navigate" (do (when-let [o (object a)]
                       (let [href (or (when (and at (= "A" (.-tagName at)) (= o (dom/data at "pobj")))
                                        (.getAttribute at "href"))
                                      (dom/ns-href o))]
                         (when (:describing? (:sheet @rt)) (settle-sheet! false))
                         (dom/navigate! href)))
                     (done false))
      ;; its page in a new tab: where a link that presents it goes, else its address
      "open-window" (do (when-let [o (object a)]
                          (.open js/window (or (when (and at (= "A" (.-tagName at)) (= o (dom/data at "pobj")))
                                                 (.getAttribute at "href"))
                                               (dom/ns-href o))
                                 "_blank" "noopener"))
                        (done false))
      "moldable/explore" (do (when-let [o (object a)]
                               (when (:describing? (:sheet @rt)) (settle-sheet! false))
                               (dom/navigate! (dom/explore-href o)))
                             (done false))
      "inspect"  (do (when-let [o (object a)]
                       (when (:describing? (:sheet @rt)) (settle-sheet! false))
                       (dom/navigate! (str (dom/ui-href "inspect") "?path=" (enc o))))
                     (done false))
      ;; an entity described: in the sheet a gesture is made in, above what it shows;
      ;; elsewhere in a sheet of its own (modal, closed by ✕, Escape or close), never in
      ;; the flow of what is being read — rendered by the `describe` UI document.
      "describe" (let [obj   (if (map? a)
                               (or (not-empty (:object a))
                                   (when (some? (:eid a)) (str (:eid a))))
                               (not-empty (str a)))
                       label (str (or (when (map? a) (:title a)) obj))
                       box   (when obj
                               (if-let [sheet (open-sheet)]
                                 (if (dom/matches? sheet "dialog.ui-describing")
                                   (do (dom/text! ($ sheet ".ui-sheet-title") label)
                                       ($ sheet ".ui-sheet-body > .g-entity"))
                                   (or ($ sheet ":scope > .g-entity")
                                       (let [el (.createElement js/document "div")]
                                         (set! (.-className el) "g-entity ui-sheet-entity")
                                         (set! (.-hidden el) true)
                                         (dom/mark-ephemeral! el)
                                         (.insertBefore sheet el ($ sheet ":scope > .ui-sheet-body"))
                                         el)))
                                 (do
                                   (-> (ask-in-sheet! {:title label
                                                       :html  "<div class=\"g-entity ui-sheet-entity\" hidden></div>"
                                                       :describing? true}
                                                      at)
                                       (.catch (fn [_] nil))) ; closed: nothing waits on it
                                   (some-> (:sheet @rt) :el (as-> s ($ s ".g-entity"))))))]
                   (if (and box obj)
                     (-> (dom/ui-page "describe" {:object obj})
                         (.then (fn [ui]
                                  (set! (.-hidden box) false)
                                  (dom/draw! box (get ui "html")
                                             {:opaque opaque-selector
                                              :replaced (fn [el] (hydrate! el) (restore-tabs! el))})
                                  (attach-table-scroll! box)
                                  (fit!)
                                  (doseq [[_ f] @drawn] (f box))
                                  (.scrollIntoView box #js {:block "nearest" :behavior "smooth"})
                                  false))
                         (.catch (fn [e]
                                   (set! (.-hidden box) false)
                                   (dom/html! box (str "<span class=\"g-err mono\">" (esc (.-message e)) "</span>"))
                                   false)))
                     (done false)))
      ;; a file's rows imported as they were mapped (the :import component): the
      ;; store does it, and what it says is put in the slot `imported`
      "import-data" (let [say (fn [text] (swap! rt assoc-in [:state "imported"] (str "=" text)) true)]
                      (-> (dom/post-json (dom/api "import")
                                         {:file (value-text a)
                                          :form (js->clj (js/JSON.parse (let [t (value-text b)] (if (seq t) t "{}"))))})
                          (.then (fn [{:strs [count type file]}]
                                   (dom/wrote!)
                                   (say (str count " object" (when (not= 1 count) "s") " of type " type " from " file))))
                          (.catch (fn [e] (say (str "not imported: " (.-message e)))))))
      ;; the graph edited (the :schema and :facts components): the store writes the
      ;; change, and the UI is drawn again over the graph as it now is
      ("schema-set" "schema-remove" "schema-declare" "fact-assert" "fact-retract")
      (let [form (fn [x] (js->clj (js/JSON.parse (let [t (value-text x)] (if (seq t) t "{}")))))]
        (-> (dom/post-json (dom/api (if (#{"schema-set" "schema-remove" "schema-declare"} effect) "schema" "facts"))
                           (case effect
                             "schema-set"    {:set (form a)}
                             "schema-remove" {:remove (value-text a)}
                             "schema-declare" {:declare (form a)}
                             "fact-assert"   {:assert (assoc (form b) "ref" (value-text a))}
                             "fact-retract"  {:retract {"ref" (value-text a) "attr" (value-text b) "json" (value-text c)}}))
            (.then (fn [_] (dom/wrote!) (pointer-doc! "") true))
            (.catch (fn [e] (pointer-doc! (str "not done: " (.-message e))) false))))
      ;; one attribute of an object changed from the value it holds to another: the
      ;; request names no entity — the object is its scope (a header), to which the
      ;; store narrows the request's token (co.fwoar.moldable.change)
      "change" (let [value (fn [x] (cond (and (map? x) (:value? x)) (:object x)
                                         (map? x) (:object x)
                                         (and (string? x) (str/starts-with? x "=")) (subs x 1)
                                         :else x))]
                 (-> (dom/fetch-json (dom/api "change")
                                     {:method "POST"
                                      :headers {"Content-Type" "application/json"
                                                "Moldable-Scope" (str (plain a))}
                                      ;; (a move that asks for a value: the attribute it asks
                                      ;; for, and the value, set with it)
                                      :body (js/JSON.stringify
                                             (clj->js (cond-> {:attr (str (value b)) :old (value c) :new (value d)}
                                                        (seq (str (value e))) (assoc :with {(str (value e)) (value f)}))))})
                     ;; (the reader's own write: what its rebuild brings is drawn, not noted)
                     (.then (fn [_] (dom/wrote!) (pointer-doc! "") true))
                     (.catch (fn [e] (pointer-doc! (str "not changed: " (.-message e))) false))))
      ;; the sheet that is asking for a command's values: its gadgets'
      ;; (a field that accepts only what it offers is settled first: what was
      ;; typed becomes the value it names, or the sheet stays and says which is not one)
      "sheet-follow" (-> (follow-sheet!) (.then (fn [_] false)))
      ;; (a field that decides how another is asked for was changed and the sheet has
      ;; not followed — Enter in it: the sheet is made again first, and stays)
      "sheet-accept" (if (sheet-stale? (:sheet @rt))
                       (-> (follow-sheet!)
                           (.then (fn [_]
                                    (pointer-doc! "asked again by what was typed: accept it once more")
                                    false)))
                     (let [el (:el (:sheet @rt))]
                       (-> (strict-fields-settled! el)
                           (.then (fn [settled?]
                                    ;; (the sheet that was asked about, if it is still asking)
                                    (when (and settled? el (identical? el (:el (:sheet @rt))))
                                      (settle-sheet! true))
                                    false)))))
      ;; a field that completes among more than it holds, typed into: the store is
      ;; asked for what of its source fits the text, and the field's datalist is
      ;; drawn again with the answer — by its difference, the field untouched. What
      ;; was asked for the text typed before is aborted: its answer is to what is no
      ;; longer typed
      "complete" (let [text (value-text a)
                       q    (some-> at (dom/data "complete-q"))
                       box  (some-> at .-list)]
                   (if (and q box)
                     (-> (field-options at {"text" text "limit" interact/completion-limit}
                                        (dom/supersede! field-asking at))
                         (.then (fn [out]
                                  ;; (an answer to what is no longer typed is not drawn)
                                  (when (and (.-isConnected at) (= text (.-value at)))
                                    (when-not (dom/drawn? box) (dom/remember! box))
                                    (dom/draw! box (sheet/options-html (get out "options"))))
                                  false))
                         (.catch (fn [_] false))) ; not answered: it offers what it came with
                     (done false)))
      "sheet-cancel" (do (settle-sheet! false) (done false))
      ;; while an object is pointed at: it is named in a sheet instead, or the
      ;; command is given up (the gadgets of the line that says what is wanted)
      "accept-name"   (do (name-accepting! at) (done false))
      "accept-cancel" (do (when-let [accepting (:accepting @rt)] ((:reject accepting) (js/Error. "aborted")))
                          (done false))
      ;; the object offered — the last pointed at that fits — is taken
      "accept-default" (do (when-let [{:keys [default resolve]} (:accepting @rt)]
                             (when default (resolve default)))
                           (done false))
      ;; every command by name: the sheet that lists them, its list narrowed as its
      ;; field is typed in, and the one chosen run (the sheet's own gadgets issue
      ;; the last two)
      "palette"        (do (palette! at) (done false))
      "palette-filter" (let [text (value-text a)]
                         ;; (what is typed selects the first it finds: what Enter runs)
                         (palette-draw! text (when-not (str/blank? text) 0))
                         (done false))
      ;; the arrow keys': the row selected moves down (1) or up (-1) the list
      "palette-move"   (do (when-let [el (some-> (:sheet @rt) :el)]
                             (when (dom/matches? el "dialog.ui-palette")
                               (let [text (str (sheet/live-value el "palette"))
                                     n    (count (interact/palette (env-in-force) text (apple?)))
                                     by   (if (neg? (js/parseInt (value-text a) 10)) -1 1)]
                                 (palette-draw! text (interact/palette-step n (palette-selected text) by))
                                 (some-> ($ el ".ui-palette-item[aria-selected]")
                                         (.scrollIntoView #js {:block "nearest"})))))
                           (done false))
      "palette-run"    (let [name (value-text a)]
                         (when (some-> (:sheet @rt) :el (dom/matches? "dialog.ui-palette"))
                           (settle-sheet! false)
                           ;; once the sheet has gone: as a gadget or a key would run it
                           (js/setTimeout (fn [] (run-command! [name] {} nil)) 0))
                         (done false))
      "set"      (do (put! a (given b)) (done true))
      "clear"    (do (put! a nil) (done true))
      ;; the gadgets': every position is an argument
      "assign"   (do (put! (plain a) (stored b)) (done true))
      "unassign" (if (dom/closest at ".ui-sheet-entity")
                   (done false)
                   (do (put! (plain a) nil) (done true)))
      "tab"      (do (show-tab! (dom/closest at ".ui-inspector") (plain a) true) (done false))
      "sort"     (-> (sort-view! (dom/closest at ".ui-view") (plain a)) (.then (fn [_] false)))
      "explain"  (do (explain! (dom/closest at ".ui-view")) (done false))
      ;; extend the path a slot holds with an object, after the pane the gesture
      ;; was made in (a drop's: the pane it was let go in): what was open to its
      ;; right is replaced
      "drill"    (let [pane  (or (some-> at (dom/closest ".ui-pane")) (some-> (:el b) (dom/closest ".ui-pane")))
                       depth (some-> pane (dom/data "depth") js/Number)
                       path  (when (object b) (interact/drill (get (held) a) depth (object b)))]
                   (when path (put! a path))
                   (done path))
      ;; an effect the application added (`effect!`)
      ;; (it is given every argument its command binds, however many)
      (if-let [f (get @effects effect)]
        (-> (js/Promise.resolve (f (vec (rest form)) at)) (.then boolean))
        (done false)))))

(defn- field-options
  "Ask the store what a field that completes among more than it holds (`el`: its
  query is its data-complete-q, the query's inputs its data-complete-in) offers
  -> a promise of {\"options\" [...] \"total\" n [\"value\"]} (the graph function
  `options`, with `opts`: text, limit, resolve). `signal` aborts the request."
  ([el opts] (field-options el opts nil))
  ([el opts signal]
   (-> (dom/fetch-json (dom/api "graph?fn=options&args="
                                (enc (js/JSON.stringify
                                      (clj->js [(dom/data el "complete-q")
                                                (js->clj (js/JSON.parse (or (dom/data el "complete-in") "[]")))
                                                opts]))))
                       (when signal {:signal signal}))
       (.then (fn [out] (get out "result"))))))

(defn- choice-of
  "The choice a field that accepts only what it offers (data-strict) holds -> a
  promise of the value what was typed names, nil where it names none (or more
  than one), or the field is empty. What a field offers is its datalist's
  options; one that holds only some of them (data-complete-q) is settled by the
  store, among all of them."
  [el]
  (let [typed (.-value el)
        local (fn []
                (interact/resolve-option
                 (for [o (some-> (.-list el) (.-options) array-seq)]
                   {"value" (.-value o) "text" (or (not-empty (.-label o)) (.-value o))})
                 typed))]
    (cond
      (str/blank? typed) (js/Promise.resolve nil)
      (dom/data el "complete-q")
      (-> (field-options el {"text" typed "limit" 1 "resolve" true})
          (.then (fn [out] (get out "value")))
          ;; (not answered: among what it holds)
          (.catch (fn [_] (local))))
      :else (js/Promise.resolve (local)))))

(defn- settled-choice!
  "A field that accepts only what it offers, changed where its choice runs a
  command (a menu of more than a menu holds; a value edited in place) -> a promise
  of the value it names — which the field then holds — \"\" where it is empty, or
  nil where what was typed is none of its choices: it is then marked
  (aria-invalid) and the line says so."
  [el]
  (if (str/blank? (.-value el))
    (do (.removeAttribute el "aria-invalid") (js/Promise.resolve ""))
    (-> (choice-of el)
        (.then (fn [value]
                 (if (nil? value)
                   (do (.setAttribute el "aria-invalid" "true")
                       (pointer-doc! (str "“" (.-value el) "” is not one of the choices"))
                       nil)
                   (do (.removeAttribute el "aria-invalid")
                       (set! (.-value el) value)
                       value)))))))

(defn- strict-fields-settled!
  "Every field of a sheet that accepts only what it offers (data-strict) holds
  one of its choices — what was typed is replaced by the value it names — or is
  empty -> a promise of true. One that holds something else is marked
  (aria-invalid), given the focus, and the answer is false (`choice-of`)."
  [sheet]
  (let [fields (if sheet (vec ($$ sheet "input[data-strict]")) [])
        found  choice-of]
    (-> (js/Promise.all (clj->js (mapv found fields)))
        (.then (fn [values]
                 (let [bad (vec (for [[el value] (map vector fields (array-seq values))
                                      :let [wrong? (and (not (str/blank? (.-value el))) (nil? value))
                                            _      (when value (set! (.-value el) value))
                                            _      (if wrong?
                                                     (.setAttribute el "aria-invalid" "true")
                                                     (.removeAttribute el "aria-invalid"))]
                                      :when wrong?]
                                  el))]
                   (when-let [el (first bad)]
                     (.focus el)
                     (pointer-doc! (str "“" (.-value el) "” is not one of the choices")))
                   (empty? bad)))))))

(defn- accept-bar
  "The line that says an object is wanted, with what can be done about it other
  than pointing: name it (a sheet), give the command up. Its buttons are gadgets
  naming the commands every UI has for that; a finger has no Escape and cannot
  point at what is not on the screen."
  [prompt type default]
  (let [bar     (.createElement js/document "div")
        command (fn [name] (esc (mjson/write [name])))]
    (set! (.-className bar) "ui-accept-bar")
    (.setAttribute bar "role" "group")
    (dom/html! bar (str "<span class=\"ui-accept-prompt\">" (esc prompt) " — a " (esc type) "</span>"
                        ;; the last pointed at that can be one: offered, and taken only when said
                        (when default
                          (str "<button type=\"button\" class=\"ui-accept-button ui-accept-default\" data-command=\"" (command "accept-default")
                               "\" title=\"the " (esc type) " last pointed at: " (esc (:object default)) " (Enter)\">use "
                               (esc (or (:title default) (:object default))) "</button>"))
                        "<button type=\"button\" class=\"ui-accept-button ui-accept-name\" data-command=\"" (command "accept-name")
                        "\" title=\"name it in a sheet instead of pointing at it ( / )\">name it…</button>"
                        "<button type=\"button\" class=\"ui-accept-button ui-accept-cancel\" data-command=\"" (command "accept-cancel")
                        "\" title=\"give the command up (Esc)\">cancel</button>"))
    (dom/mark-ephemeral! bar)))

(defn- accept-scopes
  "Where a wait for an object dims what cannot answer it: the UI's root, and every
  element the command loop listens on that is not inside it (the frame's, <body>)."
  [root]
  (let [body (.-body js/document)
        listening (filter #(.hasAttribute % "data-ui-listening") (cons body ($$ body "[data-ui-listening]")))]
    (distinct (remove nil? (cons root (remove #(and root (.contains root %)) listening))))))

(defn- heard-in
  "The element whose listener hears `el` (the nearest that listens), else `root`."
  [el root]
  (or (dom/closest el "[data-ui-listening]") root))

(defn- accept!
  "Wait for the reader to point at something that can be a `type` -> a promise
  of the presentation, rejected on Esc. `doc` is what the command does and `arg`
  the argument wanted: while it waits a line says so (`accept-bar`), from which
  the object can be named instead (`name-accepting!`; the key /) or the one
  offered taken — the last pointed at that can be a `type` (the history of
  presentations), `taken` (what the command's other arguments are) apart."
  [type doc arg taken]
  (let [;; (where what is showing is no UI's root — a page, drawn into the frame's
        ;; places — the line is put in the place itself, which the frame's listener hears)
        root    (or (dom/mount ".ui-root") (dom/mount))
        prompt  (str doc ": " arg)
        default (interact/default-object (table-in-force) @presented type taken)
        bar     (accept-bar prompt type default)]
    (-> (js/Promise.
         (fn [resolve reject]
           (swap! rt assoc :context type
                  :accepting {:type type :prompt prompt :doc doc :arg arg :default default
                              :resolve resolve :reject reject})
           ;; (in the sheet a gesture is made in while one is open: what is outside it is inert)
           (when-let [place (or (open-sheet) root)]
             (.insertBefore place bar (.-firstChild place)))
           ;; (marked across everything the loop hears — the UI's root and the frame around
           ;; it, whose sidebar draws presentations too, heard by the listener on <body>:
           ;; facts#d7fd38b2 — each presentation as the listener that hears it finds it)
           (doseq [r (accept-scopes root)] (dom/class! r "ui-accepting" true))
           (doseq [el ($$ (.-body js/document) "[data-pt],[data-presents]")
                   :let [heard (heard-in el root)]]
             (dom/class! el "ui-acceptable"
                         (boolean (some #(and (= el (:el %)) (seq (interact/applicable (env-of %) % "select")))
                                        (presentations-around el heard)))))
           (pointer-doc! (interact/accept-prompt prompt type))))
        ;; what answered it was pointed at (or named, or the one offered): it is the newest
        (.then remember!)
        (.finally
         (fn []
           (swap! rt assoc :context "command" :accepting nil)
           (.remove bar)
           (doseq [r (accept-scopes root)] (dom/class! r "ui-accepting" false))
           (doseq [el ($$ (.-body js/document) ".ui-acceptable")] (dom/class! el "ui-acceptable" false))
           (pointer-doc! ""))))))

(declare listen!)

(defn- ask-in-sheet!
  "Ask in a sheet -> a promise of the sheet's element when it is accepted,
  rejected when it is cancelled.

  The sheet is **part of the UI's tree**: it is put in the root of the UI the
  command came from (`at`), or of the one showing, where the one listener hears
  it — its buttons are gadgets naming commands (sheet-accept, sheet-cancel), what
  it shows is pointed at, hinted and clicked as anywhere. Where no UI is
  listening (a command run from a page), the sheet is given that same listener
  itself. Either way there is one path for its events, the UI's."
  [what at]
  (js/Promise.
   (fn [resolve reject]
     (let [sheet (sheet/asking what)
           root  (or (some-> at (dom/closest "[data-ui-listening]"))
                     (let [r (dom/mount ".ui-root")] (when (and r (dom/data r "ui-listening")) r)))]
       ;; one at a time: a sheet left open by a command given up is cancelled
       (when-let [{old :reject el :el} (:sheet @rt)]
         (old (js/Error. "cancelled"))
         (dom/evict-tree! el)
         (.remove el))
       (swap! rt assoc :sheet {:el sheet :resolve resolve :reject reject :describing? (boolean (:describing? what))})
       (if root
         (.appendChild root (dom/mark-ephemeral! sheet))
         (do (.appendChild (.-body js/document) sheet)
             (listen! sheet)))
       ;; Escape: the innermost thing first (a menu in the sheet), else the sheet's cancel
       (hear-on! sheet "cancel"
                (fn [ev]
                  (.preventDefault ev)
                  (when-not @escape-used (run-command! ["sheet-cancel"] {} sheet))))
       (sheet/recall! sheet)
       (.showModal sheet)
       (sheet/focus-first! sheet)))))

(defn ask!
  "Ask something in a sheet — `what` is {:title :html :ok (the accepting
  button's words)}, `at` the element the question comes from -> a promise,
  resolved when it is accepted and rejected when it is cancelled. What code
  outside the command loop asks with (a designer, before it is left with
  changes unsaved), in place of the browser's confirm()."
  [what at]
  (ask-in-sheet! what at))

(defn- deciding
  "What the fields of a sheet that decide how another of its values is asked for
  (data-decides) hold -> {live-name text}."
  [el]
  (into {} (for [field ($$ el "[data-decides][data-live]")] [(dom/data field "live") (.-value field)])))

(defn- follow-sheet-by!
  "The sheet that has just been put up can be made again: `again` is (fn [sheet])
  -> a promise of the view the server draws for what the sheet's fields now hold,
  `reads` the atom that says where each argument is read. What its deciding fields
  hold now is what it was made with."
  [again reads]
  (when-let [el (:el (:sheet @rt))]
    (dom/remember! ($ el ".ui-sheet-body"))
    (swap! rt update :sheet assoc :again again :reads reads :made-with (deciding el) :asked 0)))

(defn- sheet-stale?
  "Does a field of the sheet that decides how another is asked for hold something
  other than what the sheet was made with?"
  [{:keys [el again made-with]}]
  (boolean (and el again (not= made-with (deciding el)))))

(defonce ^{:private true :doc "The request the sheet that is asking was last made again with (`dom/supersede!`)."}
  sheet-asking (atom nil))

(defn- follow-sheet!
  "Make the sheet that is asking again from what its fields now hold -> a promise
  of whether it was. Drawn by its difference from what it showed: a field that is
  still asked for the same way keeps its element, what was typed in it and the
  focus; one asked for another way (a menu of an attribute's values, the view that
  edits what it holds) is put in new. An answer to what is no longer the last
  asked, or for a sheet that has gone, is not drawn — and the request for what was
  asked before is aborted."
  []
  (let [{:keys [el again reads] :as sheet} (:sheet @rt)]
    (if-not (and el again)
      (js/Promise.resolve false)
      (let [n    (inc (:asked sheet 0))
            with (deciding el)
            body ($ el ".ui-sheet-body")
            ;; the field the reader has gone on to, by the name its value is read under
            at   (some-> (.-activeElement js/document) (dom/closest "[data-live]") (dom/data "live"))]
        (swap! rt update :sheet assoc :asked n)
        (-> (again el (dom/supersede! sheet-asking))
            (.then (fn [view]
                     (let [now (:sheet @rt)]
                       (if-not (and (identical? el (:el now)) (= n (:asked now)))
                         false
                         (do (dom/draw! body (get view "html"))
                             (reset! reads (get view "args"))
                             (swap! rt update :sheet assoc :made-with with)
                             (sheet/recall! el)
                             ;; a field put in new took the focus's element with it
                             (when (and at (not (.contains el (.-activeElement js/document))))
                               (some-> ($ el (str "[data-live=\"" at "\"]")) .focus))
                             true)))))
            (.catch (fn [_] false)))))))

(defn- settle-sheet!
  "The sheet that is asking is answered: accepted (whoever waits is given its
  element, to read what it holds) or cancelled; then it goes."
  [accepted?]
  (when-let [{:keys [el resolve reject]} (:sheet @rt)]
    (swap! rt dissoc :sheet)
    (when accepted? (sheet/keep! el))
    (if accepted? (resolve el) (reject (js/Error. "cancelled")))
    (when (.-open el) (.close el))
    ;; what was accepted is read by whoever waits, then the sheet goes
    (js/setTimeout (fn [] (dom/evict-tree! el) (.remove el)) 0)))

(defn- showing-ui
  "The UI document that is showing, as a request for a sheet names it (`&ui=`):
  the document's own types (`:ui/types`) are the store's to know only from it, so
  an argument of such a type finds the view that accepts its supertype. None
  where no document is showing, or what shows is a designer's working copy (the
  store has the document as it was saved, not as it is being tried)."
  []
  (when (and (:name @rt) (:table @rt) (not (:draw @rt)))
    (str "&ui=" (enc (:name @rt)))))

(defn- accept-values!
  "A command's arguments, asked for in one sheet -> a promise of {argument
  raw-text} for every argument the sheet holds, rejected if cancelled. The sheet
  is the view that accepts the command (rendered by the server), or a field for each."
  [name cmd supplied at]
  (let [specs  (vec (get cmd "args"))
        ;; what it has, and for an object it lacks the last pointed at that fits:
        ;; proposed in its field, where it is seen and can be changed
        given  (merge (interact/default-args (table-in-force) @presented specs supplied)
                      (interact/supplied-args specs supplied))
        title  (or (get cmd "doc") name)
        values (fn [el sources]
                 (into {} (for [[arg _] specs
                                :let [v (sheet/live-value el (get sources arg arg))]
                                :when (some? v)]
                            [arg v])))
        ;; where each argument is read, as the sheet now stands (it is made again
        ;; when a field that decides how another is asked for changes)
        reads  (atom {})
        ask    (fn [given signal]
                 (dom/fetch-json (str (dom/api "ui-accept?command=") (enc name) "&args=" (enc (js/JSON.stringify (clj->js given)))
                                      ;; its signature: a command no view accepts is asked for in the
                                      ;; sheet that makes (a field for each argument, completing among
                                      ;; the objects of its type)
                                      "&specs=" (enc (js/JSON.stringify (clj->js specs))) "&doc=" (enc title)
                                      (showing-ui))
                                 (when signal {:signal signal})))
        ;; the sheet made again from what its fields hold now: what the command had,
        ;; with each argument the sheet shows as it stands there (an empty one lacking)
        again  (fn [el signal]
                 (let [now (values el @reads)]
                   (ask (into {} (concat (for [[k v] given :when (not (contains? now k))] [k v])
                                         (for [[k v] now :when (seq (str v))]
                                           [k (if (= (str v) (str (interact/plain-value (get given k)))) (get given k) {"value" (str v)})])))
                        signal)))]
    (-> (ask given nil)
        (.then (fn [view]
                 (reset! reads (get view "args"))
                 (let [asked (by-the-person! (ask-in-sheet! {:title (get view "title") :html (get view "html") :ok title} at))]
                   (follow-sheet-by! again reads)
                   (.then asked (fn [el] (values el @reads))))))
        ;; no view accepts it: a field for each argument
        (.catch (fn [e]
                  (if (= "cancelled" (.-message e))
                    (throw e)
                    (-> (by-the-person!
                         (ask-in-sheet! {:title title
                                         :html (sheet/fields (for [[arg _] specs] [arg (interact/plain-value (get given arg))]))
                                         :ok title}
                                        at))
                        (.then (fn [el] (values el {}))))))))))

(defn- name-accepting!
  "The object being pointed at is asked for by name instead: a sheet of one field
  — the view that accepts the argument's type, else a field completing among
  that type's objects (drawn by the server from the argument's signature alone)
  — and what it gives answers the argument as an object pointed at does.
  Cancelled, or left empty, the argument is still to be pointed at."
  [at]
  (when-let [{:keys [type doc arg]} (:accepting @rt)]
    ;; (one sheet asks at a time: not over one already asking)
    (when-not (and (:sheet @rt) (not (:describing? (:sheet @rt))))
      (let [{:strs [args] title "doc"} (interact/naming doc arg type)
            specs (vec (for [{:strs [arg type]} args] [arg type]))]
        (-> (dom/fetch-json (str (dom/api "ui-accept?command=&args=") (enc "{}")
                                 "&specs=" (enc (js/JSON.stringify (clj->js specs))) "&doc=" (enc title)
                                 (showing-ui)))
            (.then (fn [view]
                     (-> (ask-in-sheet! {:title (get view "title") :html (get view "html") :ok "use it"} at)
                         (.then (fn [el] (sheet/live-value el (get-in view ["args" arg] arg)))))))
            ;; the server draws none: a bare field for its ref
            (.catch (fn [e]
                      (if (= "cancelled" (.-message e))
                        (throw e)
                        (-> (ask-in-sheet! {:title title :html (sheet/fields [[arg nil]]) :ok "use it"} at)
                            (.then (fn [el] (sheet/live-value el arg)))))))
            (.then (fn [text]
                     (when-let [object (interact/named type text)]
                       (when-let [accepting (:accepting @rt)]
                         ((:resolve accepting) (interact/bound-arg {} type object))))))
            (.catch (fn [_] nil))))))) ; the sheet was cancelled: still pointed at

(defn- command-named
  "A command by its name: the UI's that is showing, else the shell's own (which
  every page has: the commands of the route table are there before any page)."
  [name]
  (or (get-in (mode-now) [:table "commands" name])
      (get-in @rt [:table "commands" name])
      (get-in (shell-table) ["commands" name])))

(defn- table-in-force
  "The command table in force: the mode's, where the page is in one, over the
  UI's that is showing over the shell's own (a command of any is run by its
  name: `command-named`)."
  []
  (let [shell (shell-table)
        ui    (:table @rt)]
    (over-mode (assoc (merge shell ui) "commands" (merge (get shell "commands") (get ui "commands"))))))

(defn- env-in-force
  "The interaction's environment over the table in force: what the palette asks
  of (a command that is not enabled is not offered by name)."
  []
  (assoc (env) :table (table-in-force)))

;; The toolbar follows the table in force. The :commands component provides, live,
;; the commands that take a place in a bar (co.fwoar.moldable.toolbar/rows): its
;; mark names the source, and whatever follows it — a :toolbar — is drawn again
;; from the rows, by the function the server drew it with, whenever the table in
;; force changes (a document shown, or left for the frame alone). So a document's
;; command that names a toolbar group is in the bar while the document is shown.

(live/drawer! "toolbar"
              (fn [rows el]
                (toolbar/follower-html rows {"without" (dom/data el "without")
                                             "only"    (dom/data el "only")
                                             "idle"    (dom/data el "idle")})))

(def toolbar-source
  "The live source the commands in force that take a place in a bar are always
  published under, whatever a frame's :commands component is called: what a
  tool's own bar follows (data-follows, with data-rows=\"toolbar\") where it is
  drawn by no document."
  "commands/toolbar")

(defn commands!
  "Say what the commands in force are to whatever follows them (the :commands
  component's live source, and `toolbar-source`), and draw each gadget as its
  command now stands. A tool whose state a command's custom view in the bar reads
  calls it when that changes: the bar is drawn again where the rows differ."
  []
  ;; (what the mode in force holds is what a command's custom view in the bar reads:
  ;; the designer's ask box its models, how its request stands)
  (let [rows (toolbar/rows (table-in-force) (mode-state))]
    (doseq [source (distinct (cons toolbar-source
                                   (keep #(dom/data % "live") ($$ js/document "[data-behaviour=\"commands\"]"))))]
      (live/publish! source rows)))
  (enablement!))

(defn mode!
  "Put the page in a mode — a tool's own commands in force over the frame's and
  the shown UI's (`table`: {\"commands\" {name command}}, as a command table
  says them; one that names a toolbar group is in the bar) — or, given nil,
  leave it. The mode ends by itself when what is shown is left (`leave!`), or
  when `lasts` — (fn []) -> is the tool still what is shown? — says it is not.
  `holds` says which of its conditional commands (\"tested\") apply now."
  ([table] (mode! table nil nil))
  ([table holds] (mode! table holds nil))
  ([table holds lasts] (mode! table holds lasts nil))
  ([table holds lasts {:keys [state draw]}]
   (reset! mode (when table
                  (cond-> {:table table :holds (or holds {}) :lasts lasts}
                    draw (assoc :state (or state {}) :draw draw))))
   (commands!)))

(defn- mode-drawn!
  "Draw the mode's own document again from its state, as it now stands."
  []
  (when-let [{:keys [draw state]} (mode-now)]
    (draw state)))

(defn mode-holds!
  "Say again which of the mode's conditional commands apply now ({name true}):
  every gadget is drawn as its command now stands."
  [holds]
  (when @mode
    (when (not= holds (:holds @mode))
      (swap! mode assoc :holds holds)
      (enablement!))))

(add-watch rt ::commands
           (fn [_ _ old new]
             (when-not (identical? (:table old) (:table new))
               (commands!))))

(defonce ^{:doc "The row of the palette's list the arrow keys are on — {:text what
  was typed when it was selected, :index its place in what that finds} — or nil:
  none is. What Enter runs. (A selection made for other text than the field now
  holds is no selection: the list it was in is not the one that text finds.)"}
  palette-selection (atom nil))

(defn- palette-selected
  "The index selected in the palette's list for `text` as typed: the one the
  arrow keys left it on; else, where something is typed, the first; else none."
  [text]
  (let [{was :text :keys [index]} @palette-selection]
    (if (and index (= was text))
      index
      (when-not (str/blank? text) 0))))

(defn- palette-draw!
  "Draw the palette's list for what is typed, the row `selected` (an index, or
  nil) marked: by its difference from the last drawing, so the field keeps the
  focus and what was typed."
  [text selected]
  (reset! palette-selection (when selected {:text text :index selected}))
  (when-let [box (some-> (:sheet @rt) :el ($ ".ui-palette-list"))]
    (when-not (dom/drawn? box) (dom/remember! box))
    (dom/draw! box (sheet/palette-items (interact/palette (env-in-force) text (apple?)) selected))))

(defn- palette!
  "Every command by name: a sheet that lists the commands of the table in force
  (interact/palette) under a field — what is typed narrows the list — each a
  gadget that runs it. Up and Down move a selection through the list
  (`palette-move`); accepting the sheet (Enter in the field, its button) runs
  the row selected — the first of what the text finds, until an arrow moves it;
  with nothing typed and no arrow pressed, nothing. The command chosen is run by
  `run-command!` with nothing given, as a key would run it: what it lacks is
  asked for as any command's is. Not while an object is being pointed at, nor
  over a sheet that is asking."
  [at]
  (when-not (or (:accepting @rt) (and (:sheet @rt) (not (:describing? (:sheet @rt)))))
    (let [table (env-in-force)]
      (reset! palette-selection nil)
      (-> (ask-in-sheet! {:title "Commands" :class "ui-palette" :ok "run"
                          :html  (sheet/palette (interact/palette table "" (apple?)))}
                         at)
          (.then (fn [el]
                   (let [text (str (sheet/live-value el "palette"))]
                     (when-let [index (palette-selected text)]
                       (when-let [{:strs [command]} (nth (interact/palette table text false) index nil)]
                         (js/setTimeout (fn [] (run-command! [command] {} nil)) 0))))))
          (.catch (fn [_] nil)))))) ; closed, or one of its commands was chosen

(defn- called
  "What an argument is called where a person is asked about it: a presentation by its
  title; an object named by a gadget of a view of it (`at`) by that view's heading;
  anything else as it is."
  [v at]
  (let [object (str (if (map? v) (:object v) v))
        view   (some-> at (dom/closest "[data-presents]"))
        of     (when view (ffirst (try (js->clj (js/JSON.parse (dom/data view "presents"))) (catch :default _ nil))))]
    (or (when (map? v) (not-empty (:title v)))
        (when (= object (str of)) (some-> ($ view "h2,h3,h4") .-textContent str/trim not-empty))
        object)))

(defn run-command!
  "Run a command `[name arg ...]`. An argument is a name in `given` (a
  translator's \"object\" is the presentation it fired on), a literal, or missing
  — and then it is accepted, one input context per argument. `at` is the element
  it came from. -> a promise."
  ([command] (run-command! command {} nil))
  ([command given] (run-command! command given nil))
  ([[name & supplied] given at]
   (if (interact/runs? (command-named name))
     ;; a menu of commands' choice: the command it stands for is run in its place
     ;; (interact/chosen, as every port does), and an option that names none runs nothing
     (if-let [chosen (interact/chosen (command-named name) supplied)]
       (run-command! chosen given at)
       (js/Promise.resolve nil))
   (if-let [cmd (when (or (command-enabled? name supplied given)
                          ;; one that does not apply now is not run, whatever named it
                          ;; (it says what would enable it: facts#1c19c138)
                          (do (pointer-doc! (or (interact/hint (env) name supplied given)
                                                (str (or (get (command-named name) "doc") name) ": not available here")))
                              false))
                  (command-named name))]
     (let [specs    (vec (get cmd "args"))
           ;; (the mode's own command acts on the mode's state, not the shown UI's)
           own?     (own-command? name)
           ;; an argument it lacks that says a slot is what the slot holds
           supplied (interact/slot-args specs supplied (if own? (mode-state) (:state @rt)))]
       (if (and (not (::accepted given)) (interact/needs-sheet? cmd supplied))
         (-> (busy! (accept-values! name cmd (vec supplied) at))
             (.then (fn [values]
                      (run-command! (interact/accepted-command specs name (vec supplied) values)
                                    (assoc given ::accepted true) at)))
             (.catch (fn [_] nil))) ; the sheet was cancelled
         (let [gather (fn gather [i args]
                        (if (= i (count specs))
                          (js/Promise.resolve args)
                          (let [[arg type] (specs i)
                                v (nth supplied i nil)]
                            (if (nil? v)
                              ;; (what its other arguments are is not proposed for this one)
                              (js-await [p (by-the-person! (accept! type (or (get cmd "doc") name) arg (vals args)))]
                                (gather (inc i) (assoc args arg p)))
                              (gather (inc i) (assoc args arg (interact/bound-arg given type v)))))))
           effects (fn effects [todo args changed?]
                     (if (empty? todo)
                       (js/Promise.resolve changed?)
                       (js-await [c (run-effect! (interact/bind-effect (first todo) args) at own?)]
                         (effects (rest todo) args (or changed? c)))))]
       (->
        (busy!
         (->
           (gather 0 {})
           ;; one whose :when is about an object it is given, asked again now that
           ;; it has every argument (one it lacked was pointed at)
           (.then (fn [args]
                    (if (or (not (get cmd "about"))
                            (command-enabled? name (mapv (fn [[arg _]] (get args arg)) specs) nil))
                      args
                      (do (pointer-doc! (str (or (get cmd "doc") name) ": not available here"))
                          (throw (js/Error. "not available"))))))
           ;; a command that says what to confirm asks it first, in a sheet, of what it was given
           (.then (fn [args]
                    (if-let [question (get cmd "confirm")]
                      (-> (by-the-person!
                           (ask-in-sheet! {:title (or (get cmd "doc") name)
                                           :html (str "<p>" (esc question) "</p>"
                                                      (apply str (for [[arg _] specs]
                                                                   (str "<p class=\"mono\">" (esc (called (get args arg) at)) "</p>"))))
                                           :ok (or (get cmd "doc") name)}
                                          at))
                          (.then (fn [_] args)))
                      args)))
           (.then (fn [args]
                    (-> (effects (get cmd "do") args false)
                        ;; a command of the route table: the address follows it
                        (.then (fn [changed?]
                                 (route/executed! name (into {} (for [[k v] args] [k (if (map? v) (:object v) v)])))
                                 changed?)))))
           ;; -> true: it was done (an effect that could not do it rejects)
           ;; (what is drawn again is whose state it changed: the mode's own document, or the UI)
           (.then (fn [changed?] (.then (js/Promise.resolve (when changed? (if own? (mode-drawn!) (redraw!))))
                                        (fn [_] true))))))
        (.catch (fn [_] nil)))))) ; an accept aborted
     (js/Promise.resolve nil)))))

(defn- accept-in-place!
  "A view drawn in the page accepts a command, as a sheet's does: `gadget` names
  the command with what it already has (`data-accept-command`: [name arg ...]),
  and each argument it lacks is read where the view holds it — the element that
  carries the live source of that name (`data-live`; `data-accept-args` on the
  gadget, {argument live-name}, where the two differ), looked for in the view
  (the element around the gadget that says `data-accepts`; the listening root
  where none does). The command is run with those values as they are, and asks
  in no sheet: the view is how it asked. Done, what the view held is cleared
  (`accepted-done!`). -> a promise."
  [gadget root]
  (let [[name & supplied] (js->clj (js/JSON.parse (dom/data gadget "accept-command")))
        specs  (vec (get (command-named name) "args"))
        bound  (or (dom/closest gadget "[data-accepts]") root)
        reads  (or (reads-of gadget) {})
        values (into {} (for [[i [arg _]] (map-indexed vector specs)
                              :when (nil? (nth supplied i nil))
                              :let [v (some-> (live-near gadget (get reads arg arg) bound) .-value)]
                              :when (some? v)]
                          [arg v]))
        ;; (its acceptors and fields, and the files they hold as it begins: those it is given)
        clears (or (some-> (dom/data gadget "accept-clears") js/JSON.parse js->clj) [])
        given  (into {} (for [live clears :let [fs (get @held-files live)] :when (seq fs)] [live fs]))]
    (-> (run-command! (interact/accepted-command specs name (vec supplied) values) {::accepted true} gadget)
        (.then (fn [done?] (accepted-done! gadget bound (if done? "done" "not done") clears given))))))

(def ^:private hover-rest
  "How long a mouse rests on a presentation before its :hover translator runs, in ms:
  long enough that crossing a page to somewhere else runs nothing."
  380)

(defn fire!
  "What an applicable translator does: answer the pending argument, or run its
  command on the presentation."
  [{:keys [t result]} p]
  (if-let [accepting (:accepting @rt)]
    ((:resolve accepting) (or result p))
    (when-let [command (get t "command")]
      (remember! p)
      (run-command! command {"object" p} (:el p)))))

;; --------------------------------------------------------------------- sorting

(defn- sort-view!
  "Sort a table by a column — the other way, if it is sorted by it already — by
  having the server draw it again (the view keeps its value presentations)."
  [fig column]
  (let [out    ($ fig ".dl-out")
        column (js/Number column)
        th     ($ fig (str "th[data-col=\"" column "\"]"))]
    (if-not (and out th)
      (js/Promise.resolve nil)
      (-> (dom/graph-render (dom/data fig "q")
                            (js/JSON.parse (or (dom/data fig "in") "[]"))
                            "table"
                            (cond-> {:sort column :desc (.contains (.-classList th) "asc")}
                              (dom/data fig "types") (assoc :types (js->clj (js/JSON.parse (dom/data fig "types"))))
                              (dom/data fig "headings") (assoc :headings (js->clj (js/JSON.parse (dom/data fig "headings"))))))
          (.then (fn [html]
                   (when-not (dom/drawn? out) (dom/remember! out))
                   (dom/draw! out html)))
          (.catch (fn [e] (pointer-doc! (.-message e))))))))

;; ------------------------------------------------------------------ explaining

(defn- explain!
  "Ask a model what a view's query finds, and say it under the query. No
  request goes to a model the person was not shown and could not change: the
  first press only puts the models there are beside the button (the default
  chosen); the next sends the question to the one chosen."
  [fig]
  (let [box    ($ fig ".dl-explanation")
        button ($ fig ".dl-explain")
        pick   ($ fig ".dl-model")]
    (cond
      (or (nil? box) (dom/data box "asked")) nil

      (nil? pick)
      (do (set! (.-disabled button) true)
          (-> (dom/fetch-json (dom/api "models"))
              (.catch (fn [_] nil))
              (.then (fn [models]
                       (set! (.-disabled button) false)
                       (let [ms (remove #(false? (get % "available")) (get models "models"))]
                         (if (empty? ms)
                           (do (set! (.-hidden box) false)
                               (dom/text! box "no model is available to ask"))
                           (let [sel (js/document.createElement "select")]
                             (set! (.-className sel) "dl-model")
                             (.setAttribute sel "aria-label" "Model")
                             (doseq [m ms]
                               (let [o (js/document.createElement "option")]
                                 (set! (.-value o) (get m "id"))
                                 (set! (.-textContent o) (or (get m "label") (get m "id")))
                                 (when (= (get m "id") (get models "default")) (set! (.-selected o) true))
                                 (.appendChild sel o)))
                             (dom/mark-ephemeral! sel)
                             (.insertBefore (.-parentNode button) sel button)
                             (set! (.-textContent button) "explain with this model"))))))))

      :else
      (do
      (dom/data! box "asked" "1")
      (set! (.-hidden box) false)
      (set! (.-disabled button) true)
      (set! (.-disabled pick) true)
      (dom/text! box (str "asking " (.-value pick) "…"))
      (-> (dom/post-json (dom/api "ui-explain") {:query (dom/data fig "q") :inputs (or (dom/data fig "in") "")
                                                 :model (.-value pick)})
          (.then (fn [out]
                   (dom/text! box (get out "text"))
                   (.remove pick)
                   (.remove button)))
          (.catch (fn [e]
                    (dom/text! box (str "could not explain: " (.-message e)))
                    (.removeAttribute box "data-asked")
                    (set! (.-disabled pick) false)
                    (set! (.-disabled button) false))))))))

;; ------------------------------------------------------------------------ menu

(defn- close-menu! [] (some-> ($ ".ui-menu") .remove))

(defn- menu!
  "The menu gesture: every command some translator offers for this presentation
  -> whether there was anything to show."
  [p x y]
  (close-menu!)
  (let [items (interact/menu-items (env-of p) p)]
    (when (seq items)
      (let [menu (.createElement js/document "div")]
        (set! (.-className menu) "ui-menu")
        (dom/html! menu
                   (str "<div class=\"ui-menu-head mono\">" (esc (:type p)) "</div>"
                        (str/join
                         (map-indexed
                          (fn [i {:keys [label gesture-label]}]
                            (str "<button data-i=\"" i "\">" (esc label)
                                 (when gesture-label (str "<span class=\"mono\">" gesture-label "</span>"))
                                 "</button>"))
                          items))))
        (hear-on! menu "click"
                 (fn [ev]
                   (when-let [b (dom/closest (.-target ev) "button")]
                     (close-menu!)
                     (fire! (nth items (js/Number (dom/data b "i"))) p))))
        (if-let [sheet (open-sheet)]
          ;; in a sheet: the menu is the sheet's (what is outside a modal sheet is
          ;; inert) and over it (a popover: in the top layer, not cut off by the
          ;; sheet's box), at the point touched in the window
          (do (.appendChild sheet menu)
              (.setAttribute menu "popover" "manual")
              (when (.-showPopover menu) (.showPopover menu))
              (let [x (- x (.-scrollX js/window))
                    y (- y (.-scrollY js/window))
                    right-most (- (.-innerWidth js/window) (.-offsetWidth menu) 8)]
                (set! (.. menu -style -left) (str (max 8 (min x right-most)) "px"))
                (set! (.. menu -style -top) (str y "px"))))
          (do (.appendChild (.-body js/document) menu)
              ;; kept inside the window: on a narrow screen the point touched is often near its edge
              (let [left-most (+ (.-scrollX js/window) 8)
                    right-most (- (+ (.-scrollX js/window) (.-innerWidth js/window)) (.-offsetWidth menu) 8)]
                (set! (.. menu -style -left) (str (max left-most (min x right-most)) "px"))
                (set! (.. menu -style -top) (str y "px")))))
        true))))

;; ------------------------------------------------------------- the long press
;;
;; A touch screen has no right button and no hover, so what those give a mouse —
;; the menu of everything that can be done with an object, which is also where
;; its pointer documentation is read — is reached there by holding a finger on
;; the object. It is the same menu gesture, by another route.

(def ^:private long-press-ms 500)
(def ^:private long-press-slop "How far a held finger may drift, in pixels." 10)

(defonce ^:private press (atom nil)) ; {:timer :x :y} while a finger is down
(defonce ^:private pressed-at (atom 0)) ; when a long press last opened the menu

(defn- cancel-press! []
  (when-let [{:keys [timer]} @press] (js/clearTimeout timer))
  (reset! press nil))

(defonce ^{:private true :doc "Where and with what the last press began ({:x :y :type}): a click that
  ends a drag, or comes from a finger, is told apart by it."} down (atom nil))

(defn- finger?
  "Was this press a finger's (or a pen's)? Without one, a mouse is assumed."
  [pressed]
  (contains? #{"touch" "pen"} (:type pressed)))

(defn- selecting?
  "Was this click part of selecting text rather than a gesture on what it is in?
  A double or triple click (a word, a paragraph), a press that moved before it was
  let go (a drag), or a click that leaves text selected inside the presentation.
  Selecting wins: the click is the browser's."
  [ev el pressed]
  (or (dom/selecting? ev el)
      ;; (a click from the keyboard, or a script, has no press)
      (and (pos? (.-detail ev))
           (when-let [{:keys [x y]} pressed]
             (or (> (js/Math.abs (- (.-clientX ev) x)) long-press-slop)
                 (> (js/Math.abs (- (.-clientY ev) y)) long-press-slop))))))

(defn- answering
  "Of the presentations around a target (`presentations-around`), the innermost a
  gesture does something to -> [hit presentation], or nil. A plain click at the top
  level is only the innermost one's, and never a region's."
  [around g]
  (some (fn [p] (when-let [hit (first (interact/applicable (env-of p) p g))] [hit p]))
        (if (or (:accepting @rt) (not= "select" g)) around (remove :region? (take 1 around)))))

(defn- own-menu?
  "Is the target something with a menu of the browser's own that a region's must not
  take: a field (paste), a link elsewhere (open, copy)?"
  [target]
  (some? (dom/closest target "input, textarea, select, [contenteditable], a[href]")))

(defn- menu-around!
  "The menu gesture on a target: the innermost presentation with anything to show ->
  whether there was one. Over a field or a link the regions around it are not asked."
  [target around x y]
  (boolean (some #(menu! % x y) (if (own-menu? target) (remove :region? around) around))))

;; ------------------------------------------------------------------ hearing
;;
;; Every event is heard once, on <body> (facts#4113e6d2), and ev.target picks what
;; handles it: what was a listener on an element (a UI's root, the shell, a sheet,
;; a menu) is a handler registered for it, and the one listener for the event's
;; type walks from the target out through its ancestors, running each one's
;; handlers in turn — the browser's bubbling, done once, so that the innermost
;; wins and a handler that stops the event's propagation stops the walk. Whose an
;; event is stays decided as it was: a root's handlers act only on what is its own
;; (`owned?`, the nearest listening root — a frame's boundary, as js-clim's demo
;; frames found they had to be), and a translator only where what registered it
;; drew (`env-of`). An event that does not bubble (a pointer leaving an element, a
;; dialog's cancel) is heard as it is captured, and given to its target alone.
;; Nothing here stops what a native control does.

(def ^:private unbubbling #{"mouseleave" "mouseenter" "cancel" "focus" "blur"})

(defonce ^:private handlers (js/WeakMap.)) ; element -> {type [handler ...]}
(defonce ^:private heard-types (atom #{}))  ; the types <body> has a listener for

(defn- hear-event [ev]
  (let [type (.-type ev)]
    (if (unbubbling type)
      (doseq [f (get (.get handlers (.-target ev)) type)] (f ev))
      (loop [el (let [t (.-target ev)] (if (instance? js/Element t) t (some-> t .-parentElement)))]
        (when (and el (not (.-cancelBubble ev)))
          (doseq [f (get (.get handlers el) type)] (f ev))
          (recur (.-parentElement el)))))))

(defn- hear-on!
  "Have `f` handle the events of `type` that reach `el` (from it or from within
  it), heard on <body>."
  [el type f]
  (when el
    (.set handlers el (update (or (.get handlers el) {}) type (fnil conj []) f))
    (when-not (@heard-types type)
      (swap! heard-types conj type)
      (.addEventListener (or (.-body js/document) js/document) type hear-event (boolean (unbubbling type))))))

(defn- target-el
  "Resolve an event target (which may be a Text node) to its Element, or nil."
  [target]
  (cond (instance? js/Element target) target
        target (.-parentElement target)
        :else nil))

(defn- owned?
  "Whether `root` is the active listening UI root for `target`: the nearest
  `[data-ui-listening]` ancestor of `target` is `root`, and no `.ud-designing`
  inert designer canvas sits between `root` and `target`."
  [target root]
  (when-let [el (target-el target)]
    (and (= root (dom/closest el "[data-ui-listening]"))
         (not (let [inert (dom/closest el ".ud-designing")]
                (and inert (.contains root inert)))))))

(defn- gadget-for
  "The gadget matching `[attr]` at `target` inside `root`, skipping inner
  links, buttons, or fields inside a container gadget."
  [target root attr]
  (when-let [g (dom/closest target (str "[" attr "]"))]
    (when (.contains root g)
      (let [inner (dom/closest target "a[href], button, textarea, input, select")]
        (when (or (nil? inner) (= inner g) (not (.contains g inner)))
          g)))))

(defn- held-around
  "The presentations around what a finger is held on. On words, not the regions: a
  finger held there selects them (the region's menu is raised from beside them)."
  [target root]
  (let [words? (some #(and (= 3 (.-nodeType %)) (not= "" (.trim (.-data %)))) (array-seq (.-childNodes target)))]
    (cond->> (presentations-around target root) words? (into [] (remove :region?)))))

(defn- long-press!
  "Watch a UI's root for a finger (or pen) held on a presentation. Not on prose: a
  finger held on text selects it (its menu is a tap away)."
  [root]
  (hear-on! root "pointerdown"
           (fn [ev]
             (when (owned? (.-target ev) root)
               (cancel-press!)
               ;; whether text was selected in what was pressed before the press: a right
               ;; click on macOS selects the word under it before the menu is asked for, and
               ;; that is not a selection the reader made
               (reset! down {:x (.-clientX ev) :y (.-clientY ev) :type (.-pointerType ev)
                             :selected? (boolean (some-> (presentations-around (target-el (.-target ev)) root) first :el dom/selection-in?))})
               (when (not= "mouse" (.-pointerType ev))
                 (when-let [[p :as around] (not-empty (let [ps (held-around (target-el (.-target ev)) root)]
                                                        (when-not (:prose? (first ps)) ps)))]
                   (let [target (target-el (.-target ev)) x (.-pageX ev) y (.-pageY ev)]
                     (reset! press {:x x :y y
                                    :timer (js/setTimeout
                                            (fn []
                                              (reset! press nil)
                                              ;; the finger began a selection instead
                                              (when (and (not (dom/selection-in? (:el p))) (menu-around! target around x y))
                                                (reset! pressed-at (js/Date.now))))
                                            long-press-ms)})))))))
  (hear-on! root "pointermove"
           (fn [ev]
             (when-let [{:keys [x y]} @press]
               (when (or (> (js/Math.abs (- (.-pageX ev) x)) long-press-slop)
                         (> (js/Math.abs (- (.-pageY ev) y)) long-press-slop))
                 (cancel-press!)))))
  (doseq [type ["pointerup" "pointercancel" "pointerleave"]]
    (hear-on! root type (fn [_] (cancel-press!)))))

(def ^:private presentation-mime
  "What a presentation dragged is carried as: its presentation, as JSON (the native
  ports' kind, co.fwoar.moldable.presentation, is the same data)."
  "application/x-moldable-presentation")

(defonce ^{:private true :doc "The presentation being dragged from this page, while it is: what a
  drop is tested with as it is dragged over (a drag's data is not readable before
  it is let go)."} dragging (atom nil))

(defn- carried
  "A presentation as a drag carries it: what the interaction model reads of it."
  [p]
  (select-keys p [:type :object :value? :eid :also :views]))

(defn- drop-lit! [el on?] (some-> el (dom/class! "ui-drop-target" on?)))

(defn- drops?
  "Does the command table say what any drop does? (Where none does, nothing is
  dragged as a presentation: a link drags as the browser drags it.)"
  []
  (boolean (some #(= "drop" (get % "gesture")) (get-in @rt [:table "translators"]))))

(defn- dropped-on
  "Where something dragged and let go lands, of the presentations around it: the
  innermost that takes it, not itself -> [hit presentation], or nil."
  [dragged around]
  (some (fn [p] (when-not (= (:object p) (:object dragged))
                  (when-let [hit (first (interact/drops (env-of p) dragged p))] [hit p])))
        around))

(defn- drag-and-drop!
  "Watch a UI's root for a presentation dragged and let go on another: the :drop
  translator for the two (interact/drops) runs its command, with what was dragged
  as `object` and what it was let go on as `target`. A presentation is offered as
  a place to drop only where some translator could take one."
  [root presentation-at]
  (let [over (atom nil)]
    ;; a presentation that is not a link is made draggable as the pointer comes to it
    (hear-on! root "pointerover"
             (fn [ev]
               (when (and (owned? (.-target ev) root) (drops?))
                 (when-let [{:keys [el prose?]} (presentation-at (target-el (.-target ev)) root)]
                   (when-not (or prose? (.hasAttribute el "draggable")) (.setAttribute el "draggable" "true"))))))
    (hear-on! root "dragstart"
             (fn [ev]
               (when (and (owned? (.-target ev) root) (drops?))
                 (when-let [p (some-> (presentation-at (target-el (.-target ev)) root) (as-> p (when-not (:prose? p) p)))]
                   (reset! dragging (carried p))
                   (doto (.-dataTransfer ev)
                     (.setData presentation-mime (js/JSON.stringify (clj->js (carried p))))
                     (.setData "text/plain" (or (some-> (:el p) .-textContent str/trim) (:object p) "")))))))
    (hear-on! root "dragend" (fn [_] (reset! dragging nil) (drop-lit! @over false) (reset! over nil)))
    (hear-on! root "dragover"
             (fn [ev]
               (when (owned? (.-target ev) root)
                 (let [[hit p] (when (and @dragging (not (:accepting @rt)))
                                 (dropped-on @dragging (presentations-around (target-el (.-target ev)) root)))]
                   (when-not (= (:el p) @over) (drop-lit! @over false) (reset! over nil))
                   (when hit
                     (.preventDefault ev)
                     (set! (.. ev -dataTransfer -dropEffect) "copy")
                     (reset! over (:el p))
                     (drop-lit! (:el p) true)
                     (pointer-doc! (str "drop: " (interact/label (:t hit)))))))))
    (hear-on! root "dragleave"
             (fn [ev] (when (= (.-target ev) @over) (drop-lit! @over false) (reset! over nil))))
    (hear-on! root "drop"
             (fn [ev]
               (when (owned? (.-target ev) root)
                 (let [dragged (or @dragging
                                   (some-> (.. ev -dataTransfer (getData presentation-mime)) not-empty
                                           js/JSON.parse (js->clj :keywordize-keys true)))
                       [hit p] (when (and dragged (not (:accepting @rt)))
                                 (dropped-on dragged (presentations-around (target-el (.-target ev)) root)))]
                   (drop-lit! @over false)
                   (reset! over nil)
                   (when-let [command (get-in hit [:t "command"])]
                     (.preventDefault ev)
                     (pointer-doc! "")
                     (remember! dragged)
                     (run-command! command {"object" dragged "target" p} (:el p)))))))))

;; ------------------------------------------------------------ files held

(defonce ^{:doc "The files each :files gadget holds, by its live name (what its node is
  called: `<as>/value`) -> [File ...], in the order they were given. Only what is
  drawn holds any (`files-drawn!`). Nothing else finds them: an effect asks for those
  of the gadget its command was given by (`files-given`)."}
  held-files (atom {}))

(defonce ^{:private true :doc "The :files gadgets whose files are being sent (by live name)."}
  files-sending (atom #{}))

(defn- files-live
  "A :files gadget's other live names, from the one its names are read under
  (`<as>/value`): what it holds (`<as>/files`) and what was said of them (`<as>/said`)."
  [live relation]
  (str (subs live 0 (- (count live) (count "value"))) relation))

(defn- show-files!
  "Say what a :files gadget holds: its names, one a line, in the box a command
  reads them from (as a field's text), and each file in the list that follows it."
  [live]
  (let [files (get @held-files live [])]
    (doseq [box ($$ js/document "input[type=hidden][data-live]") :when (= live (dom/data box "live"))]
      (set! (.-value box) (str/join "\n" (map #(.-name %) files))))
    (live/publish! (files-live live "files") (mapv (fn [f] [(.-name f) (.-size f)]) files))))

(defn files-said!
  "Say what became of the files a :files gadget holds (`live`, its names' live
  name): the line under them follows it."
  [live text]
  (live/publish! (files-live live "said") [[(str text)]]))

(defn- hold-files!
  "Add files dropped on or chosen in a :files gadget to those it holds (one of the
  same name taken in place of the one held)."
  [live file-list]
  (when (and (seq live) file-list)
    (let [fresh (vec (array-seq file-list))
          names (set (map #(.-name %) fresh))]
      (when (seq fresh)
        (swap! held-files update live (fn [held] (into (vec (remove #(names (.-name %)) held)) fresh)))
        (show-files! live)
        (files-said! live "")))))

(defn- files-drawn!
  "The page drawn: an acceptor's value is cleared whenever it is shown afresh, so a
  :files gadget drawn anew (an element not drawn before: arriving on the page, come
  back to) holds nothing — what was held under its name is let go of — while one a
  redraw kept (the same element: the queue under it brought up to date) shows again
  what it holds. One no longer drawn holds nothing."
  []
  (let [els   ($$ js/document "[data-files]")
        fresh (set (for [el els :when (not (unchecked-get el "moldableShown"))] (dom/data el "files")))
        kept  (set (for [el els :when (unchecked-get el "moldableShown")] (dom/data el "files")))
        ;; (what is let go of is the framework's decision, as when a command is done)
        {:strs [release]} (interact/accepted-clears "shown" fresh
                                                    (into {} (for [[l fs] @held-files] [l (mapv #(.-name %) fs)])))]
    (doseq [el els] (unchecked-set el "moldableShown" true))
    (swap! held-files (fn [held] (apply dissoc (select-keys held (into kept fresh)) (keys release))))
    (doseq [live (sort (into kept fresh))] (show-files! live))))

(defn- reads-of
  "Where the view a gadget is in holds each argument of the command it accepts
  there ({argument live-name}, its `data-accept-args`), or nil."
  [at]
  (some-> at (dom/data "accept-args") js/JSON.parse js->clj))

(defn- live-near
  "The element nearest `el` that carries the live source `live`: looked for in the
  closest element around `el` that holds one, no further out than `bound`. So a
  view reads what it holds, not what another drawn before it holds under the same
  name."
  [el live bound]
  (let [sel (str "[data-live=\"" live "\"]")]
    (loop [box (some-> el .-parentElement)]
      (when box
        (or ($ box sel)
            (when-not (or (= box bound) (= box js/document.body))
              (recur (.-parentElement box))))))))

(defn files-given
  "The :files gadget whose files a command run from `at` is given as its argument
  `arg` -> its live name, or nil: the one the gadget's own view holds that argument
  in (its button's reads: `data-accept-args`); else (run from a sheet, where what
  is chosen is a value) the drawn one that gives exactly `text`."
  [at arg text]
  (or (get (reads-of at) (name arg))
      (when (seq text)
        (some (fn [el]
                (let [live (dom/data el "files")]
                  (when (= text (str/join "\n" (map #(.-name %) (get @held-files live))))
                    live)))
              ($$ js/document "[data-files]")))))

(defn files-held
  "The files a :files gadget (`live`) holds, in the order given -> [File ...]."
  [live]
  (get @held-files live []))

(defn files-sending!
  "Say whether the files a :files gadget holds are being sent (`on?`) -> whether
  they were not before (false: they are already, and are not sent twice)."
  [live on?]
  (if on?
    (let [[before _] (swap-vals! files-sending conj live)]
      (not (contains? before live)))
    (do (swap! files-sending disj live) true)))

(defn release-files!
  "Let go of files a :files gadget holds (they were given to what took them): those
  `sent` — what was dropped on it meanwhile it keeps — or, without, all of them."
  ([live] (swap! held-files dissoc live) (show-files! live))
  ([live sent]
   (swap! held-files (fn [all]
                       (let [left (vec (remove (fn [f] (some #(identical? f %) sent)) (get all live)))]
                         (if (seq left) (assoc all live left) (dissoc all live)))))
   (show-files! live)))

(defn- accepted-done!
  "A command a view accepted where it stands has ended (`outcome`): what of the view
  is cleared is the framework's decision (`interact/accepted-clears`) — the files its
  acceptors held as it began (`given`, live -> [File ...]: what was dropped meanwhile
  stays) let go of, and the values of its fields emptied, the element of each its
  own (`live-near`) and only a field's (a text box): never any other element."
  [gadget bound outcome clears given]
  (let [{:strs [release clear]}
        (interact/accepted-clears outcome clears (into {} (for [[l fs] given] [l (mapv #(.-name %) fs)])))]
    (doseq [[live names] release]
      (release-files! live (filter #(contains? (set names) (.-name %)) (get given live))))
    (doseq [live clear
            :let [el (live-near gadget live bound)]
            :when (and el (or (= "TEXTAREA" (.-tagName el))
                              (and (= "INPUT" (.-tagName el)) (not (#{"hidden" "file" "checkbox" "radio"} (.-type el))))))]
      (set! (.-value el) ""))))

(live/drawer! "files" (fn [rows _] (files/list-html rows)))
(live/drawer! "files-said" (fn [rows _] (files/said-html rows)))

(defn- files-dropped!
  "A :files gadget is a drop target for files and its chooser's box gives what is
  chosen: what either gives is held (`hold-files!`), in the one listener's root."
  [root]
  (let [zone (fn [ev] (when (owned? (.-target ev) root)
                        (some-> (.-target ev) target-el (dom/closest "[data-files]"))))
        files? (fn [ev] (some #{"Files"} (some-> ev .-dataTransfer .-types array-seq)))]
    (hear-on! root "dragover"
             (fn [ev]
               (when-let [z (zone ev)]
                 (when (files? ev)
                   (.preventDefault ev)
                   (dom/class! z "ui-files-over" true)))))
    ;; (a leave into the target's own children is no leaving)
    (hear-on! root "dragleave"
             (fn [ev] (when-let [z (zone ev)]
                        (when-not (some->> (.-relatedTarget ev) (.contains z))
                          (dom/class! z "ui-files-over" false)))))
    (hear-on! root "drop"
             (fn [ev]
               (when-let [z (zone ev)]
                 (when (files? ev)
                   (.preventDefault ev)
                   (dom/class! z "ui-files-over" false)
                   (hold-files! (dom/data z "files") (some-> ev .-dataTransfer .-files))))))))

(defn- after-long-press?
  "Is this the click a finger makes on lifting from a long press? It opened the
  menu; it is not also a click on what was pressed, nor one that closes the menu."
  []
  (< (- (js/Date.now) @pressed-at) 700))

;; ---------------------------------------------------------------- the listener

(defn- gesture
  "The gesture a click makes, or nil to leave it to the browser (new tab, …)."
  [ev]
  (when-not (or (.-metaKey ev) (.-ctrlKey ev) (.-shiftKey ev) (not= 0 (.-button ev)))
    (if (.-altKey ev) "describe" "select")))

(defn node-click!
  "Handle a click gesture on a force-graph node inside `box` through the command loop."
  [box eid & [ev]]
  (let [g    (if ev (gesture ev) "select")
        el   (when g ($ box (str ".g-node[data-eid=\"" eid "\"]")))
        root (when el (or (dom/closest el "[data-ui-listening]") (dom/closest el ".ui-root") box))
        p    (when (and el root) (presentation-at el root))
        hit  (when p (first (interact/applicable (env-of p) p g)))]
    (when hit (fire! hit p))))

(defn- form-gadget?
  "Is `el` a form that names the command it issues (data-submit-command)? It
  issues it when it is submitted, never when something in it is clicked."
  [el]
  (and (= "FORM" (.-tagName el)) (dom/matches? el "[data-submit-command]")))

(defn- submit!
  "Issue the command a submit gadget names, with the text it sends last (a plain
  value): a form's own field (its first textarea or text field), else the
  textarea of the reply or form box the gadget is in. An argument the command
  still lacks that a form holds under its name (`data-live`: a picker beside the
  field) is given what that holds."
  [send]
  (let [form? (form-gadget? send)
        area  (if form?
                ($ send "textarea, input:not([type]), input[type=text], input[type=search]")
                (some-> (dom/closest send ".ui-reply, .ui-form") ($ "textarea")))
        [name & supplied] (conj (js->clj (js/JSON.parse (dom/data send "submit-command")))
                                {"value" (str (when area (.-value area)))})
        more  (when form?
                (for [[arg _] (drop (count supplied) (get (command-named name) "args"))]
                  (when-let [el ($ send (str "[data-live=\"" arg "\"]"))] {"value" (str (.-value el))})))]
    (run-command! (into [name] (concat supplied more)) {} send)))

(defn listen!
  "The one listener, on an element: everything a UI's events do is decided here
  — a gadget's command, a gesture on a presentation, a control's new value — for
  whatever is inside the element, a sheet included. (A UI's root has it; so has
  the shell, or a sheet shown where no UI is listening.)"
  [root]
  ;; (the mark is what a stylesheet and a script find a listening root by; that it
  ;; is listened to is remembered on the element itself, since a root drawn again
  ;; by its difference from the last drawing is the same element with the mark
  ;; gone — and one listened to twice runs every command twice)
  (when root (dom/data! root "ui-listening" "1"))
  (when (and root (not (unchecked-get root "moldableListening")))
    (unchecked-set root "moldableListening" true)
    (let [lit     (atom nil)
          resting (atom nil)
          rested  (atom nil) ; ends the wait for typing to rest, as far as `when-drawn` counts it
          unlight (fn []
                    (some-> @lit (dom/class! "ui-sensitive" false))
                    (reset! lit nil)
                    (pointer-doc! (if-let [{:keys [prompt type]} (:accepting @rt)]
                                    (interact/accept-prompt prompt type)
                                    "")))]
      (hear-on! root "mouseover"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (let [target (target-el (.-target ev))
                         ;; (a region is lit only as an answer to what is asked for)
                         p      (if (:accepting @rt)
                                  (second (answering (presentations-around target root) "select"))
                                  (presentation-at target root))]
                     (when-not (= (:el p) @lit)
                       (unlight)
                       ;; nothing applies here: it is not sensitive
                       (when-let [doc (and p (interact/pointer-doc (env-of p) p (some? (:accepting @rt))))]
                         (reset! lit (:el p))
                         ;; marked where a click acts on it: prose with only a menu is
                         ;; read, not lit up as the pointer crosses it
                         (when (or (:accepting @rt) (seq (interact/applicable (env-of p) p "select")))
                           (dom/class! (:el p) "ui-sensitive" true))
                         (pointer-doc! doc)))))))
      (hear-on! root "mouseleave" unlight)
      ;; The hover gesture (facts#3dd5fc81): a mouse come to rest on a presentation
      ;; that a translator of the :hover gesture applies to — the table in force
      ;; says which, and where — runs it, as a click runs the :select one. Only a
      ;; mouse hovers (a finger's tap raises pointerover too, and is not one); the
      ;; pointer must stay `hover-rest` ms on it, and leaving it first runs nothing.
      ;; What the command shows (a link's card) is the effect's, and so is when it
      ;; goes: it knows what it showed.
      (let [hovered (atom nil)
            leave!  (fn [] (when-let [{:keys [timer]} @hovered] (js/clearTimeout timer)) (reset! hovered nil))]
        (hear-on! root "pointerover"
                 (fn [ev]
                   (when (and (owned? (.-target ev) root) (= "mouse" (.-pointerType ev)) (not (:accepting @rt)))
                     (let [p (presentation-at (target-el (.-target ev)) root)]
                       (when-not (and p (= (:el p) (:el @hovered)))
                         (leave!)
                         (when-let [hit (and p (first (interact/applicable (env-of p) p "hover")))]
                           (let [el (:el p)]
                             (reset! hovered {:el el
                                              :timer (js/setTimeout
                                                      (fn [] (when (and (= el (:el @hovered)) (.-isConnected el))
                                                               (fire! hit p)))
                                                      hover-rest)}))))))))
        (hear-on! root "pointerout"
                 (fn [ev]
                   (when-let [{:keys [el]} @hovered]
                     (when (and (= "mouse" (.-pointerType ev)) (not (.contains el (.-relatedTarget ev))))
                       (when (.contains el (.-target ev)) (leave!)))))))
      (hear-on! root "click"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (let [target (target-el (.-target ev))
                         ;; a gadget: an element naming the command it issues (unmodified click only;
                         ;; an inner link, button, or field inside a container gadget keeps its own click)
                         ;; (while an object is pointed at, only those of the line that says
                         ;; so and of the sheet that asks for it by name)
                         answering? (boolean (and (:accepting @rt)
                                                  (dom/closest target ".ui-accept-bar, dialog.ui-accepting-values")))
                         gadget (when-not (or (.-altKey ev) (.-metaKey ev) (.-ctrlKey ev) (.-shiftKey ev)
                                              (not= 0 (.-button ev)) (and (:accepting @rt) (not answering?)))
                                  (gadget-for target root "data-command"))
                         header (dom/closest target ".ui-view[data-view=table] th[data-col]")]
                     (cond
                       ;; a gadget that sends what was typed beside it: its command,
                       ;; with the text last (a plain value). (A form that names one
                       ;; sends it when it is submitted — below — not when it is clicked.)
                       (when-let [send (dom/closest target "[data-submit-command]")]
                         (and (.contains root send)
                              (not (form-gadget? send))
                              (do (.preventDefault ev)
                                  (when-not (:accepting @rt) (submit! send))
                                  true)))
                       nil

                       ;; a gadget that accepts a command where its values are: the view
                       ;; it is in, drawn in the page, is what asked for them
                       (when-let [send (dom/closest target "[data-accept-command]")]
                         (and (.contains root send)
                              (do (.preventDefault ev)
                                  (when-not (:accepting @rt) (accept-in-place! send root))
                                  true)))
                       nil

                       ;; a gadget that sends a form: its command, with what the fields of
                       ;; the box it is in hold ({field value}, as JSON) last
                       (when-let [send (dom/closest target "[data-form-command]")]
                         (and (.contains root send)
                              (do (.preventDefault ev)
                                  (when-not (:accepting @rt)
                                    (let [fields (into {} (for [el ($$ (dom/closest send ".ui-form") "[data-field]")]
                                                            [(dom/data el "field")
                                                             (if (= "checkbox" (.-type el)) (.-checked el) (.-value el))]))]
                                      (run-command! (conj (js->clj (js/JSON.parse (dom/data send "form-command")))
                                                          {"value" (js/JSON.stringify (clj->js fields))})
                                                    {} send)))
                                  true)))
                       nil

                       gadget
                       (do (.preventDefault ev)
                           (when (or answering? (not (:accepting @rt)))
                             (run-command! (js->clj (js/JSON.parse (dom/data gadget "command"))) {} gadget)))

                       ;; a table's column header is a gadget too (wiki.views draws it
                       ;; for every table; here it issues the sort command)
                       (and header (.contains root header))
                       (when-not (:accepting @rt)
                         (run-command! ["sort-view" (dom/data header "col")] {} header))

                       :else
                       (let [g   (gesture ev)
                             [hit p] (when g
                                       (let [around (presentations-around target root)]
                                         (or (answering around g) [nil (first around)])))
                             hold? (:region? p)
                             ;; a click that selected text is the browser's
                             pressed (first (reset-vals! down nil)) ; this click's press, once
                             ;; (and is not a link's to follow: what follows links leaves it)
                             p   (if (and p (or hit (not hold?)) (selecting? ev (:el p) pressed)) (do (.preventDefault ev) nil) p)
                             hit (when p hit)]
                         (cond
                           hit (do (.preventDefault ev) (.stopPropagation ev) (fire! hit p))
                           ;; a finger's tap on prose that a click does nothing to: its menu
                           ;; (a finger held on it selects, so this is a finger's way to it)
                           (and p (:prose? p) (not (:accepting @rt)) (finger? pressed)
                                (menu! p (.-pageX ev) (.-pageY ev)))
                           (do (.preventDefault ev) (.stopPropagation ev))
                           ;; while accepting, a click that answers nothing does nothing
                           (and p (:accepting @rt)) (.preventDefault ev))))))))
      ;; a form that names a command (data-submit-command): submitted — Enter in
      ;; its field, its submit button — it issues the command, with its text last,
      ;; as a gadget beside a field does when clicked; the browser sends nothing
      (hear-on! root "submit"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (let [form (target-el (.-target ev))]
                     (when (and form (form-gadget? form) (.contains root form))
                       (.preventDefault ev)
                       (when-not (:accepting @rt) (submit! form)))))))
      ;; a gadget whose double-click issues a command (editing a margin note in place)
      (hear-on! root "dblclick"
               (fn [ev]
                 (when (and (owned? (.-target ev) root) (not (:accepting @rt)))
                   (when-let [gadget (some-> (target-el (.-target ev)) (gadget-for root "data-double-command"))]
                     (.preventDefault ev)
                     (run-command! (js->clj (js/JSON.parse (dom/data gadget "double-command"))) {} gadget)))))
      ;; a gadget typed into: once typing rests, its text is issued as its last argument
      (hear-on! root "input"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (when-let [gadget (some-> (target-el (.-target ev)) (dom/closest "[data-typing-command]"))]
                     (when (.contains root gadget)
                       (js/clearTimeout @resting)
                       ;; (the rest it waits for is the page's own time: in flight till it has run)
                       (when-let [over @rested] (over nil))
                       (busy! (js/Promise. (fn [resolve] (reset! rested resolve))))
                       (reset! resting
                               (js/setTimeout
                                #(let [over @rested]
                                   (reset! rested nil)
                                   (over (run-command! (conj (js->clj (js/JSON.parse (dom/data gadget "typing-command")))
                                                             {"value" (.-value gadget)})
                                                       {} gadget)))
                                130)))))))
      ;; a gadget whose value changes: its command, with the new value last
      (hear-on! root "change"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (let [target (target-el (.-target ev))]
                     ;; a gadget that takes a file: the file is given to the store to keep
                     ;; (POST <api>/import-file), and its command is issued with the name it
                     ;; was kept under last
                     (when-let [picker (dom/closest target "input[type=file][data-file-command]")]
                       (when-let [file (aget (.-files picker) 0)]
                         (-> (dom/fetch-json (str (dom/api "import-file?name=") (enc (.-name file)))
                                             {:method "POST" :body file})
                             (.then (fn [{:strs [file]}]
                                      (run-command! (conj (js->clj (js/JSON.parse (dom/data picker "file-command")))
                                                          {"value" (str file)})
                                                    {} picker)))
                             (.catch (fn [e] (pointer-doc! (str "not kept: " (.-message e))))))))
                     ;; a :files gadget's chooser: what is chosen is held, not sent
                     (when-let [picker (dom/closest target "input[type=file][data-files-choose]")]
                       (when-let [z (dom/closest picker "[data-files]")]
                         (hold-files! (dom/data z "files") (.-files picker))
                         (set! (.-value picker) "")))
                     (when-let [mem (dom/closest target "select[data-remember]")]
                       (when-not (dom/closest mem "dialog.ui-accepting-values")
                         (try (.setItem js/localStorage (dom/data mem "remember") (.-value mem))
                              (catch :default _ nil))))
                     ;; a value edited in place (:edit): when the element that holds it
                     ;; under the live name the wrapper says changes, the wrapper's command
                     ;; is issued with what it now holds last, a plain value
                     ;; (a field that accepts only what it offers — an object chosen — is
                     ;; settled first: the value what was typed names, or nothing is run)
                     (when-let [edit (dom/closest target "[data-edit-command]")]
                       (when-let [held (dom/closest target "[data-live]")]
                         (when (and (.contains edit held) (= (dom/data edit "edit-live") (dom/data held "live")))
                           (let [run (fn [text]
                                       (run-command! (conj (js->clj (js/JSON.parse (dom/data edit "edit-command")))
                                                           {"value" text})
                                                     {} edit))]
                             (if (dom/matches? held "input[data-strict]")
                               (-> (settled-choice! held) (.then (fn [value] (when (some? value) (run value)))))
                               (run (.-value held)))))))
                     ;; a menu of more than a menu holds (a field that accepts only what
                     ;; it offers, naming a command): its command is run with the choice
                     ;; what was typed names — as a menu's, an option's own value
                     (when-let [choice (dom/closest target "input[data-choice-command]")]
                       (-> (settled-choice! choice)
                           (.then (fn [value]
                                    (when (seq value)
                                      (run-command! (conj (js->clj (js/JSON.parse (dom/data choice "choice-command"))) value)
                                                    {} choice))))))
                     (when-let [control (dom/closest target "[data-value-command]")]
                       (-> (run-command! (conj (js->clj (js/JSON.parse (dom/data control "value-command")))
                                               ;; text typed into a field is a plain value, tagged as one
                                               ;; (a menu's options carry their own marks)
                                               (let [v (.-value control)]
                                                 (if (or (dom/data control "value-plain")
                                                         (#{"INPUT" "TEXTAREA"} (.-tagName control)))
                                                   {"value" v}
                                                   v)))
                                         {} control)
                           ;; a menu that shows what is held (data-holds) is on what it is
                           ;; drawn with once its command has run — the choice made again,
                           ;; or given up (its sheet cancelled), the held value still
                           (.then (fn [_]
                                    (when (and (.-isConnected control) (dom/data control "holds"))
                                      (doseq [o (array-seq (.-options control))]
                                        (set! (.-selected o) (.-defaultSelected o))))))))))))
      (hear-on! root "contextmenu"
               (fn [ev]
                 (when (owned? (.-target ev) root)
                   (when-let [[p :as around] (not-empty ((if (finger? @down) held-around presentations-around) (target-el (.-target ev)) root))]
                     ;; text the reader selected in it: the browser's own menu (copy what is
                     ;; selected) — as it stood before the press, the word a right click
                     ;; selects not counted; a finger held on prose selects (Android raises
                     ;; this too)
                     (when-not (or (if-let [pressed @down] (:selected? pressed) (dom/selection-in? (:el p)))
                                   (and (:prose? p) (finger? @down)))
                       ;; a long press may raise this too (Android): the menu is up already
                       (when (or (after-long-press?) (menu-around! (target-el (.-target ev)) around (.-pageX ev) (.-pageY ev)))
                         (.preventDefault ev)
                         ;; the word the right click selected is not the reader's: let it go
                         (when (and @down (not (:selected? @down)) (not (finger? @down)))
                           (some-> (.getSelection js/window) .empty))))))))
      ;; Up and Down in the palette move its selection. Enter in a field of a sheet
      ;; that is asking accepts it; in an enter-command
      ;; gadget (the search box), cancels any typing debounce and issues its command
      (hear-on! root "keydown"
               (fn [ev]
                 (when (and (owned? (.-target ev) root) (#{"ArrowDown" "ArrowUp"} (.-key ev))
                            (not (or (.-metaKey ev) (.-ctrlKey ev) (.-altKey ev) (.-shiftKey ev))))
                   ;; in the palette, Up and Down move the selection through its list
                   (when-let [target (some-> (target-el (.-target ev)) (dom/closest "dialog.ui-palette"))]
                     (.preventDefault ev)
                     (run-command! ["palette-move" {"value" (if (= "ArrowUp" (.-key ev)) "-1" "1")}] {} target)))
                 (when (and (owned? (.-target ev) root) (= "Enter" (.-key ev)))
                   (let [target (target-el (.-target ev))]
                     (cond
                       (dom/matches? target "dialog.ui-accepting-values input[type=text]")
                       (do (.preventDefault ev)
                           (run-command! ["sheet-accept"] {} target))

                       :else
                       (when-let [gadget (some-> target (dom/closest "[data-enter-command]"))]
                         (when (and (.contains root gadget) (seq (str/trim (.-value gadget))))
                           (.preventDefault ev)
                           (js/clearTimeout @resting)
                           (when-let [over @rested] (reset! rested nil) (over nil))
                           (.blur gadget)
                           ;; (data-enter-with names a field of the same frame —
                           ;; data-field — whose value follows what was typed: a
                           ;; choice shown beside the field; lacking one, the
                           ;; command asks for the argument as for any other)
                           (let [with  (dom/data gadget "enter-with")
                                 other (when (seq with)
                                         (some (fn [el] (when (= with (dom/data el "field")) el))
                                               ($$ root "[data-field]")))
                                 more  (some-> other .-value str str/trim not-empty)]
                             (run-command! (cond-> (conj (js->clj (js/JSON.parse (dom/data gadget "enter-command")))
                                                         {"value" (.-value gadget)})
                                             more (conj {"value" more}))
                                           {} gadget)))))))))
      (long-press! root)
      (drag-and-drop! root presentation-at)
      (files-dropped! root)
      (doseq [[_ f] @attached] (f root)))))

(defn hear!
  "Put the one listener on an element that stays while what is in it changes (a
  shell, or a UI's root): once, with beside it the line saying what a click
  would do. (An entity described is in a sheet.)"
  [root]
  (when (and root (or (:table @rt) (seq (shell-table))))
    (let [anchor (let [m (dom/mount)]
                   (if (and m (not= m root) (.contains root m)) m root))]
      (when-not (or ($ "#ui-pointer-doc")
                    (some-> (.-nextElementSibling anchor) (dom/matches? "#ui-pointer-doc")))
        (.insertAdjacentHTML anchor "afterend" "<div id=\"ui-pointer-doc\" class=\"ui-pointer-doc mono\" aria-live=\"off\"></div>")))
    (sheet/recall! root)
    (listen! root)))

(defn interact!
  "Put the one listener on a drawn UI's root (`hear!`): a root drawn again is
  listened to again."
  [root]
  (when (and root (:table @rt))
    (.removeAttribute root "data-ui-listening")
    (hear! root)))

(defn- keyed
  "The command of `table` (or of the interaction's env: one that is not enabled
  then has no key) a key press runs, by name, or nil: its :key (while nothing is
  typed into) or its :keys chord, found as every port finds them."
  [table ev]
  (let [apple?  (apple?)
        ;; "cmd" is the platform's command modifier: ⌘, or Ctrl elsewhere
        mods    (cond-> []
                  (if apple? (.-metaKey ev) (.-ctrlKey ev)) (conj "cmd")
                  (and apple? (.-ctrlKey ev))               (conj "ctrl")
                  (.-altKey ev)                             (conj "opt")
                  (.-shiftKey ev)                           (conj "shift"))
        typing? (boolean (dom/closest (.-target ev) "input, textarea, select, [contenteditable]"))
        lower   (str/lower-case (str (.-key ev)))]
    (if (some #{"cmd" "opt" "ctrl"} mods)
      (interact/keyed-command table lower mods typing?)
      ;; a bare character as it is typed ("R" is its own key); else, with Shift,
      ;; the chord shift+r
      (or (interact/keyed-command table (.-key ev) [] typing?)
          (when (seq mods) (interact/keyed-command table lower mods typing?))))))

(defn- palette-chord?
  "Is this key press the palette's own chord, in the table in force? (Asked only
  of a press that holds a modifier: every other key is the showing UI's.)"
  [ev]
  (and (or (.-metaKey ev) (.-ctrlKey ev) (.-altKey ev))
       (= "command-palette" (keyed (table-in-force) ev))))

(defonce ^{:doc "The document-wide listeners (closing the menu, Esc, keystroke
  accelerators), installed once."} global-listeners
  (do
    ;; which keyboard the page is read at, said once on the document's root now
    ;; that keys are heard: a stylesheet draws a command's key, where an item
    ;; says it both ways (a toolbar's: data-chord-apple, data-chord), as this
    ;; keyboard writes it
    (.setAttribute (.-documentElement js/document) "data-keys" (if (apple?) "apple" "other"))
    ;; in the capture phase: the click of a finger lifting from a long press is
    ;; stopped before anything acts on it
    (.addEventListener js/document "click"
                       (fn [ev]
                         (when (and (after-long-press?) (not (dom/closest (.-target ev) ".ui-menu")))
                           (.preventDefault ev)
                           (.stopPropagation ev)))
                       true)
    (dom/on! js/document "click"
             (fn [ev] (when-not (dom/closest (.-target ev) ".ui-menu") (close-menu!))))
    (dom/on! js/document "keydown"
             (fn [ev]
               (if (palette-chord? ev)
                 ;; the palette's own chord is the frame's: it is the way to every
                 ;; command, so it is heard wherever the frame is — on a page too,
                 ;; where no UI's keys are running
                 (do (.preventDefault ev)
                     (run-command! ["command-palette"]))
               ;; (while an object is pointed at its keys are heard wherever it is asked
               ;; for: Escape, / and Enter — on a page too)
               (if-not (and (:table @rt) (or (showing? (:name @rt)) (:accepting @rt)))
                 ;; on a page, where no UI's keys are running, the keys the framework
                 ;; names (Home, End, Page Up, Page Down: the main column's) are the
                 ;; frame's table's, as the palette's chord is — while nothing is typed into
                 (when-let [name (and (contains? interact/named-keys (.-key ev))
                                      (not (or (.-metaKey ev) (.-ctrlKey ev) (.-altKey ev) (.-shiftKey ev)))
                                      (keyed (table-in-force) ev))]
                   (.preventDefault ev)
                   (run-command! [name]))
                 (cond
                   ;; Escape undoes one thing, the innermost: a menu, else a pending
                   ;; choice. (A sheet then stays: its own Escape comes after this.)
                   (= "Escape" (.-key ev))
                   (let [menu?     (some? ($ ".ui-menu"))
                         ;; (while its sheet asks for the object by name, Escape is the sheet's)
                         accepting (when-not (and (:sheet @rt) (not (:describing? (:sheet @rt))))
                                     (:accepting @rt))]
                     (when (or menu? accepting)
                       (reset! escape-used true)
                       (js/setTimeout (fn [] (reset! escape-used false)) 0))
                     (cond menu?     (close-menu!)
                           accepting ((:reject accepting) (js/Error. "aborted"))))

                   ;; while an object is pointed at, / names it instead (a sheet)
                   ;; and Enter takes the one offered (the last pointed at that fits)
                   (:accepting @rt)
                   (when (and (not (:sheet @rt))
                              (not (or (.-metaKey ev) (.-ctrlKey ev) (.-altKey ev)))
                              (not (dom/closest (.-target ev) "input, textarea, select, [contenteditable]")))
                     (cond
                       (= "/" (.-key ev))
                       (do (.preventDefault ev)
                           (run-command! ["accept-name"] {} ($ ".ui-accept-bar .ui-accept-name")))

                       (and (= "Enter" (.-key ev)) (not (.-repeat ev)) (:default (:accepting @rt)))
                       (do (.preventDefault ev)
                           (run-command! ["accept-default"] {} ($ ".ui-accept-bar .ui-accept-default")))))

                   ;; keystroke accelerators: a command's :key (while nothing is typed
                   ;; into) or its :keys chord, found as every port finds them
                   :else
                   ;; (a command that is not enabled has no key)
                   (when-let [name (keyed (env) ev)]
                     (.preventDefault ev)
                     (run-command! [name])))))))
    true))

;; --------------------------------------------------------------------- showing

(defn start!
  "Run a drawn UI: its table and state, hydration, the listener, the tested
  translators. `more` is merged into the runtime (a designer's :draw, :source)."
  [root {:strs [state table tested basis]} name more]
  (reset! rt (merge {:name name :table table :state state :basis basis :context "command" :accepting nil
                     :tested {} :holds (get tested "commands" {})
                     :draw nil :source nil :history (replay/create-history)
                     :href (address)}
                    more))
  ;; as it came drawn, before anything is added to it: what the next drawing is compared with
  (dom/remember! root)
  (hydrate! root)
  (restore-tabs! root)
  (interact! root)
  (load-applicable! root))

(defonce ^{:doc "Set by co.fwoar.moldable.designer: (fn [name over]) shows the designer
  — `over` nil in the place of what was there, else in the box beside the UI set
  aside (`set-aside!`)."}
  designer (atom nil))

;; ------------------------------------------------------------ molding in place
;;
;; The designer reached from a UI that is showing — a view's ✎ in an inspector,
;; a document's own ✎ design — takes that UI's place in the main region, and the
;; UI is set aside as it is: its drawing stays in the region, not shown, after the
;; box the designer is drawn in (.ui-in-place), and its runtime (state, table,
;; what was drilled into, what a query was) is kept. Closing the
;; designer, or going back, is the address of the UI set aside being shown
;; again, and instead of being fetched and drawn from nothing it is brought
;; back and drawn again by what differs — the view just molded among it. Any
;; other address drops what was set aside and is shown as usual.

(defonce ^{:doc "The UI set aside while the designer is shown in its place: {:rt its
  runtime, :current and :title what the application was showing, :href its
  address, :over the designer's, :box the element the designer is in, :whole?
  that the document designed is the one set aside (it is shown from nothing
  again)}; or nil."}
  under (atom nil))

(defn- set-aside!
  "Set the UI that is showing aside, for the designer of `name` to be shown in
  its place -> {:box (the element to put the designer in) :back (the address of the UI
  set aside)}, or nil where no UI is showing to set aside (the address was
  arrived at from elsewhere: the designer takes the place)."
  [name]
  (if-let [{:keys [box href]} @under]
    ;; the designer's address shown again: in the same box
    {:box box :back href}
    (let [{:keys [table draw href] shown :name} @rt
          root (dom/mount ".ui-root")]
      (when (and root table href (not draw) (showing? shown)
                 (not (get (dom/current) "design"))
                 (not= href (address)))
        (let [box (.createElement js/document "div")]
          (set! (.-className box) "ui-in-place")
          ;; not part of the place's drawing: a drawing of the place leaves it be
          (dom/mark-ephemeral! box)
          (.insertBefore (dom/mount) box (.-firstChild (dom/mount)))
          (reset! under {:rt @rt :current (dom/current) :title (.-title js/document)
                         :href href :over (address) :box box :whole? (= name shown)})
          {:box box :back href})))))

(defn- drop-under!
  "Take away what was shown in the place of the UI set aside (evicted: a graph tried there
  stops), and forget the UI -> what was kept of it."
  []
  (when-let [{:keys [box] :as u} @under]
    (reset! under nil)
    (when @mode (mode! nil)) ; the designer's commands go with it
    (dom/evict-tree! box)
    (.remove box)
    u))

(defn- return!
  "The address has changed while a UI is set aside -> true where the address is
  that UI's and it has been brought back as it was (nothing more is to be
  shown). The designer's own address leaves things as they are; any other drops
  what was set aside."
  []
  (when-let [{:keys [href over whole?]} @under]
    (cond
      (= over (address)) false
      (and (= href (address)) (not whole?))
      (let [{saved :rt :keys [current title]} (drop-under!)]
        (reset! rt saved)
        (dom/current! current)
        (set! (.-title js/document) title)
        ;; drawn again by what differs: the view that was molded, among what stays
        (redraw! false)
        true)
      :else (do (drop-under!) false))))

(defn show
  "The viewer's route for /ui and /ui/<name> (app.js calls it as showUi)."
  [name]
  (let [design? (and (not (str/blank? name)) (= "1" (get (dom/search-params) "design")))]
    (if-let [over (when design? (set-aside! name))]
      ;; the designer reached from a UI that is showing: in its place
      (@designer name over)
      (show-whole name design?))))

(defn- show-whole
  "Show a UI — the list of them, where none is named — or the designer, in the
  place of whatever was there."
  [name design?]
  (dom/current! {:kind "ui" :name name})
  (dom/showing! {:kind "ui" :name name :label "moldable ui"})
  (route/current! "ui" nil)
  (swap! rt assoc :draw nil :source nil)
  (swap! asked inc) ; a drawing asked for before this is not drawn over what this shows
  (dom/abandon! redrawing) ; … and its request ends here
  (leave!) ; whatever was showing is not, from now
  (if (and design? (not (str/blank? name)))
    (@designer name nil)
    ;; (the list is a document as any other is, shown at the address of none)
    (let [list? (str/blank? name)
          doc   (if list? list-document name)]
      (dom/title! (if list? "UIs" name))
      ;; the state travels in the address (?slot=value), so a view of a UI can be
      ;; linked to and the back button undoes a choice
      (-> (busy! (dom/fetch-json (ui-path doc (dom/search-params))))
          (.then
           (fn [{:strs [title html source] :as ui}]
             (when (showing? doc) ; still here
                 (dom/title! title)
                 (dom/set-content!
                  (str "<h1>" (esc title)
                       ;; (designing is offered only to a session that may design:
                       ;; the command loop shows it where design-ui is enabled)
                       " <a class=\"ui-design-link mono\" href=\"" (esc (dom/ui-href doc)) "?design=1\" data-when-command=\"design-ui\" hidden>✎ design</a></h1>"
                       html
                       "<details class=\"ui-source mono\"><summary>ui/" (esc doc) ".edn</summary>"
                       "<pre><code>" (esc source) "</code></pre></details>"))
                 (start! (dom/mount ".ui-root") ui doc nil))))
          (.catch
           (fn [e]
             ;; why it is not shown is a notice, not the page's prose (no drop cap:
             ;; facts#1bdba00a); and a new UI is offered only to a session that may
             ;; design one (design-ui's operation: the command loop shows it)
             (dom/set-content!
              (str "<h1>" (esc (if list? "UIs" name)) "</h1><div class=\"g-empty ui-notice\" role=\"status\">" (esc (.-message e)) "</div>"
                   (when-not list?
                     (str "<div class=\"ui-offer\" data-when-command=\"design-ui\" hidden><a class=\"wl\" href=\"" (esc (dom/ui-href name)) "?design=1\">Design a UI called "
                          (esc name) " →</a></div>"))))
             (enablement!)))))))

;; ---------------------------------------------------------------- reloading
;;
;; Where a watching compiler reloads changed code into the open page (shadow-cljs,
;; while the script is being worked on), what is shown was drawn by the old code:
;; the address is shown again — except in the designer, whose working copy would
;; be lost. (Nothing calls this in a built script.)

(defn ^:dev/after-load reloaded []
  (when-not (get (dom/current) "design")
    (dom/route!)))

;; an address that is the UI set aside under the designer brings it back
(reset! route/returning return!)
;; the router issues its command, for what the address names, through the one command loop
(reset! route/run-command (fn [command] (run-command! command {} nil)))
(reset! route/command-args (fn [name] (mapv first (get (command-named name) "args"))))
;; … and asks when what it ran has been drawn
(reset! route/drawn when-drawn)

;; what the hand-written viewer and the end-to-end test reach by name
;; a command run by name: what a script outside the command loop asks of it (and the test)
(unchecked-set js/window "uiRunCommand" (fn [command] (run-command! (js->clj command) {} nil)))
(unchecked-set js/window "showUi" show)
;; how many graphs' simulations have been started and stopped (the test counts them)
(unchecked-set js/window "uiGraphSims" (fn [] (clj->js (force/counts))))
