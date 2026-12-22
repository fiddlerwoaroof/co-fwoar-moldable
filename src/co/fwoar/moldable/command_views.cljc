(ns co.fwoar.moldable.command-views
  "A command is a presentation type (facts#5b8629b5): what stands for it is drawn in
  a presentation view (CLIM's views; co.fwoar.moldable.views/presentation-html) chosen
  by the place it is shown in — a toolbar's item, a menu's item, a row of the palette —
  and a command may name, in its table entry, the view it is presented in at a place,
  or a custom one: a gadget of its own (facts#35c82424). Data every port reads:

    \"views\"   {place view}: \"toolbar\", \"menu\", \"palette\" -> the view's name (a
              place's own default where it names none: `defaults`)
    \"icon\"    what the browser draws for it where an icon is drawn: a glyph, or the
              address of an image (a native port draws its \"symbol\", SF Symbols' name)
    \"pressed\" of a toggle: the state of the switch it stands for, as the bar says it

  The toolbar's views:

    \"button\"   its label (its short label, where it has one): a button that runs it,
               drawn disabled where it does not apply, saying why (facts#80164612)
    \"icon\"     its icon alone, its label said as the button's title
    \"segment\"  a button joined to the segments and toggles beside it in its group
    \"toggle\"   one state of a switch that is two commands, one applying in each (Try It
               and Design, Hide Outline and Show Outline): drawn only where it applies,
               so its twin stands in its place, joined as a segment, and pressed where
               its \"pressed\" says so

  and one a native port draws by itself, which the browser draws as a button:

    \"choices\"  a command of one argument, a value (`[name :any kind]`), drawn as a menu
               of the values that argument may take — the options of the :menu of the
               view that :edits its kind, the one the state's slot of the argument's
               name holds checked (co.fwoar.moldable-native.loop/choosing, choice-of) —
               choosing one running the command with it; as a button that asks for the
               value in its sheet where that view offers no menu (a journal's Month)

  Any other name is a custom view, registered by the code that has it (`view!`): a
  function of the command's row and of what the tool drawing the bar holds (the state of
  the mode in force), and what of that it reads (`:data`) — so the bar is drawn again
  when that changes. A port that cannot draw a custom view draws a button.

  Portable, plain string code: the server and the browser draw the same bytes."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.views :as views]))

(def places
  "The places a command is presented in, each with the view it is drawn in there where
  the command names none."
  {"toolbar" "button" "menu" "item" "palette" "row"})

(def built-in
  "The views every port draws, by place."
  {"toolbar" #{"button" "icon" "segment" "toggle"}
   "menu"    #{"item" "plain"}
   "palette" #{"row"}})

(def joined
  "The toolbar's views drawn joined to their neighbours in a group."
  #{"segment" "toggle"})

(defn view-of
  "The view `cmd` (a command as a table says it) is presented in at `place`."
  [cmd place]
  (let [v (when (map? cmd) (get-in cmd ["views" place]))]
    (if (and (string? v) (seq v)) v (get places place))))

(defn toggles
  "The names of the commands of `table` that are presented in the toolbar as a
  toggle: drawn only where they apply, a twin standing in the place of each."
  [table]
  (set (for [[n cmd] (get table "commands") :when (= "toggle" (view-of cmd "toolbar"))] (str n))))

;; ------------------------------------------------------------- custom views

(defonce ^{:doc "Custom views of commands: view name -> {:place :data :html}."} registry (atom {}))

(defn view!
  "Register a custom view of a command at a place: `:html` (fn [row data] html) draws
  it — the row is the command's in the bar (co.fwoar.moldable.toolbar/rows, as a map:
  `row-map`), `data` what `:data` (fn [held] map) takes of what the tool drawing the
  bar holds (the state of the mode in force, {slot value} with the slots' names as
  text; nil where none is) — and `:doc` says what it is."
  [view {:keys [place data html doc]}]
  (swap! registry assoc (str view) {:place (or place "toolbar") :data (or data (constantly nil)) :html html :doc doc})
  nil)

(defn custom?
  "Is `view` a custom view (one that `view!` registered, or one no port draws by
  itself)?"
  [place view]
  (not (contains? (get built-in place) view)))

(defn data-of
  "What a custom view reads of `held`, or nil."
  [view held]
  (when-let [{:keys [data]} (get @registry (str view))]
    (not-empty (data held))))

;; ------------------------------------------------------------ the toolbar's

(defn- esc [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(defn- icon-html
  "A command's icon as the browser draws it: an image where it is an address, else
  the glyph itself."
  [icon]
  (when (seq icon)
    (if (re-find #"^(/|https?:|data:)" icon)
      (str "<img class=\"ui-toolbar-icon\" src=\"" (esc icon) "\" alt=\"\" />")
      (str "<span class=\"ui-toolbar-icon\" aria-hidden=\"true\">" (esc icon) "</span>"))))

(defn- button-html
  "A toolbar's item for its command: a button that runs it, as `views/presentation-html`
  draws one in the views above."
  [{:strs [command group label title symbol gated key other-key view icon pressed]} {:keys [stays?]}]
  (let [toggle? (= "toggle" view)]
    (str "<button type=\"button\" class=\"ui-toolbar-item\" data-key=\"" (esc command) "\""
         " data-group=\"" (esc group) "\""
         (when (not= "button" view) (str " data-view=\"" (esc view) "\""))
         (when (seq symbol) (str " data-symbol=\"" (esc symbol) "\""))
         (when toggle? (str " aria-pressed=\"" (if pressed "true" "false") "\""))
         (when-not stays?
           (str (when gated " hidden")
                " data-when-command=\"" (esc command) "\""))
         (when (seq key) (str " data-chord-apple=\"" (esc key) "\""))
         (when (seq other-key) (str " data-chord=\"" (esc other-key) "\""))
         (when (= "icon" view) (str " aria-label=\"" (esc label) "\""))
         " title=\"" (esc title) "\""
         " data-command=\"[&quot;" (esc command) "&quot;]\">"
         (if (= "icon" view)
           (or (icon-html icon) (esc label))
           (str (icon-html icon) (esc label)))
         "</button>")))

(defmethod views/presentation-html :toolbar-item
  ;; a command drawn as a toolbar's item, in the view it names for the toolbar. `p` is
  ;; the command's row in the bar (`row-map`); opts: :stays? (the bar keeps an item in
  ;; its place, disabled, where its command does not apply) and :data (what a custom
  ;; view reads of what the tool drawing the bar holds)
  [_ {:strs [view] :as row} opts]
  (if-let [{:keys [html]} (and (custom? "toolbar" view) (get @registry view))]
    (html row (:data opts))
    (button-html (cond-> row (custom? "toolbar" view) (assoc "view" "button")) opts)))

(defmethod views/presentation-html :palette-row
  ;; a command drawn as a row of the palette: what it does, its name, its key — a
  ;; gadget that runs it (palette-run). p: {"command" "doc" "key"}; opts: :selected?
  [_ {:strs [command doc key view] :as entry} {:keys [selected?] :as opts}]
  (if-let [{:keys [html]} (and view (custom? "palette" view) (get @registry view))]
    (html entry opts)
    (str "<button type=\"button\" class=\"ui-palette-item\" data-palette-command=\"" (esc command) "\""
         (when selected? " aria-selected=\"true\"")
         " data-command=\"" (esc (json/write ["palette-run" {"value" command}])) "\">"
         "<span class=\"ui-palette-doc\">" (esc doc) "</span>"
         "<span class=\"ui-palette-name mono\">" (esc command) "</span>"
         (when key (str "<kbd class=\"ui-palette-key mono\">" (esc key) "</kbd>"))
         "</button>")))

(defn menu-item
  "A command as a menu's item, in the view it names for menus: {\"command\" \"title\"
  \"symbol\" \"view\"} — \"item\" its title and its symbol, \"plain\" its title alone.
  What a native port's menu bar draws (the core says it; a port draws and asks)."
  [name cmd]
  (let [view (view-of cmd "menu")
        view (if (custom? "menu" view) "item" view)]
    (cond-> {"command" (str name)
             "title"   (str (or (get cmd "label") (get cmd "doc") name))
             "view"    view}
      (and (= "item" view) (seq (str (get cmd "symbol")))) (assoc "symbol" (str (get cmd "symbol"))))))
