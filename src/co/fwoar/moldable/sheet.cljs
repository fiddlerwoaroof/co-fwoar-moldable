;; see the docstring
(ns co.fwoar.moldable.sheet
  "Sheets: a surface over the UI, shown with the browser's own <dialog> — which
  takes the focus, closes on Esc, and dims what is under it.

  Two things use them. A document's :dialog component is a sheet that is open
  while a slot holds something (`attach!`). And a command that lacks arguments
  that are values is given them in one (`accept!`): the view that accepts the
  command, or a field for each argument, with the command's name on the button
  that accepts them. What the fields hold is read through the data-source
  protocol: each is a live source of a component (data-live), read here when
  the sheet is accepted."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.dom :as dom :refer [$ $$ esc]]))

(defn live-value
  "What a live source holds, in `root`: the value of the element that carries it."
  [root live]
  (when-let [el ($ root (str "[data-live=\"" live "\"]"))]
    (.-value el)))

(defn asking
  "The sheet that asks for a command's values, as an element not yet shown
  (or, `describing?`, one that only shows — an entity described — closed, with no
  accepting button):
  `html` under the heading `title`, and gadgets that issue the commands every
  UI has for it — sheet-accept (the button `ok`), sheet-cancel (cancel, ✕). It
  has no handlers of its own: whoever shows it (co.fwoar.moldable.client) puts
  it in the UI's tree, where the one listener hears it as it hears anything."
  [{:keys [title html ok describing? class]}]
  (let [sheet  (.createElement js/document "dialog")
        cancel (esc (js/JSON.stringify #js ["sheet-cancel"]))
        accept (esc (js/JSON.stringify #js ["sheet-accept"]))]
    ;; a sheet that shows (an entity described) and asks nothing: closed, not accepted
    (set! (.-className sheet) (str (if describing? "ui-sheet ui-describing" "ui-sheet ui-accepting-values")
                                   (when class (str " " class))))
    (dom/html! sheet (str "<header class=\"ui-sheet-head\"><span class=\"ui-sheet-title\">" (esc title) "</span>"
                          "<button class=\"ui-sheet-close\" aria-label=\"close\" data-command=\"" cancel "\">✕</button></header>"
                          "<div class=\"ui-sheet-body\">" html "</div>"
                          "<footer class=\"ui-sheet-actions\">"
                          "<button class=\"ui-button ui-sheet-cancel\" data-command=\"" cancel "\">" (if describing? "close" "cancel") "</button>"
                          (when-not describing?
                            (str "<button class=\"ui-button ui-sheet-ok\" data-command=\"" accept "\">" (esc ok) "</button>"))
                          "</footer>"
                          ;; where what a click would do is said (its place kept)
                          "<div class=\"ui-pointer-doc mono\" aria-live=\"off\"></div>"))
    sheet))

(defn- remembering [sheet] ($$ sheet "select[data-remember]"))

(defn recall!
  "Begin each menu that remembers on what was last accepted in it, where that is
  still one of its non-disabled options."
  [sheet]
  (doseq [el (remembering sheet)]
    (when-let [v (try (.getItem js/localStorage (dom/data el "remember")) (catch :default _ nil))]
      (when (some #(and (not (.-disabled %)) (= v (.-value %))) (array-seq (.-options el)))
        (set! (.-value el) v)))))

(defn keep!
  "The sheet is accepted: what each menu that remembers holds is kept for next time."
  [sheet]
  (doseq [el (remembering sheet)]
    (try (.setItem js/localStorage (dom/data el "remember") (.-value el)) (catch :default _ nil))))

(defn focus-first!
  "Give the focus to the first thing still to be filled in."
  [sheet]
  (some-> (or (some #(when (str/blank? (.-value %)) %) ($$ sheet "input[type=text]"))
              ($ sheet "select, input, textarea"))
          .focus))

(defn fields
  "A field for each argument, where no view accepts the command: its name, and
  a box — holding what the command already has for it — whose text is the live
  source of that name. `args` is [[name value-or-nil] ...]."
  [args]
  (str/join (for [[arg value] args]
              (str "<label class=\"ui-input ui-field\"><span class=\"ui-label\">" (esc arg) "</span>"
                   "<input type=\"text\" data-live=\"" (esc arg) "\"" (when (seq (str value)) (str " value=\"" (esc value) "\""))
                   " spellcheck=\"false\" autocomplete=\"off\" /></label>"))))

;; The palette: every command by name. What it lists is the interaction model's
;; (co.fwoar.moldable.interact/palette); here it is drawn — a field whose typing
;; issues the command that narrows the list, and a gadget for each command, which
;; issues the command that runs it. Nothing here listens.

(defn palette-items
  "The palette's list, for `entries` ([{\"command\" \"doc\" [\"key\"]} ...]): a
  gadget for each — what it does, its name, its key — or a line saying there is
  none. `selected`: the index of the row the arrow keys are on (what Enter
  runs), which says so (aria-selected); nil, none is."
  ([entries] (palette-items entries nil))
  ([entries selected]
   (if (empty? entries)
     "<p class=\"ui-palette-none\">no command is called that</p>"
     (str/join
      (for [[i {:strs [command doc key]}] (map-indexed vector entries)]
        (str "<button type=\"button\" class=\"ui-palette-item\" data-palette-command=\"" (esc command) "\""
             (when (= i selected) " aria-selected=\"true\"")
             " data-command=\"" (esc (js/JSON.stringify (clj->js ["palette-run" {"value" command}]))) "\">"
             "<span class=\"ui-palette-doc\">" (esc doc) "</span>"
             "<span class=\"ui-palette-name mono\">" (esc command) "</span>"
             (when key (str "<kbd class=\"ui-palette-key mono\">" (esc key) "</kbd>"))
             "</button>"))))))

(defn palette
  "What the palette's sheet holds: the field (the live source `palette`) and the
  list of `entries` under it."
  [entries]
  (str "<label class=\"ui-input ui-field ui-palette-field\"><span class=\"ui-label\">command</span>"
       "<input type=\"text\" data-live=\"palette\" placeholder=\"its name, or what it does\""
       " data-typing-command=\"" (esc (js/JSON.stringify #js ["palette-filter"])) "\""
       " spellcheck=\"false\" autocomplete=\"off\" /></label>"
       "<div class=\"ui-palette-list\">" (palette-items entries) "</div>"))

(defn options-html
  "A datalist's options, for what a field completes to ([{\"value\" \"text\"}
  ...]): as the field came drawn with them (co.fwoar.moldable.ui/options-html)."
  [options]
  (str/join (for [{:strs [value text]} options]
              (str "<option value=\"" (esc (str value)) "\""
                   (when (and (some? text) (not= (str text) (str value)))
                     (str " label=\"" (esc (str text)) "\""))
                   "></option>"))))

(defn attach!
  "A document's :dialog sheets: one whose slot holds something is shown; closing
  it (Esc) runs its ✕, which empties the slot — unless that Escape was used for
  something inside the sheet (`used?`: a menu, a pending choice), which is all
  it then undoes."
  ([root] (attach! root (constantly false)))
  ([root used?]
   (doseq [sheet ($$ root "dialog.ui-sheet[data-sheet]")]
     (when (and (dom/data sheet "open") (not (.-open sheet)))
       (.showModal sheet)
       (dom/on! sheet "cancel"
                (fn [ev]
                  (.preventDefault ev)
                  (when-not (used?)
                    (some-> ($ sheet ".ui-sheet-close") .click))))))))
