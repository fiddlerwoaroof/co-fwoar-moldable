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

(defn accept!
  "Show `html` in a sheet headed `title`, with a button that accepts (`ok`) and
  one that cancels -> a promise of the sheet's element when it is accepted,
  rejected when it is cancelled or closed. Enter in a field accepts."
  [{:keys [title html ok]}]
  (js/Promise.
   (fn [resolve reject]
     (let [sheet (.createElement js/document "dialog")
           done  (atom false)]
       (set! (.-className sheet) "ui-sheet ui-accepting-values")
       (dom/html! sheet (str "<header class=\"ui-sheet-head\"><span class=\"ui-sheet-title\">" (esc title) "</span>"
                             "<button class=\"ui-sheet-close\" aria-label=\"close\">✕</button></header>"
                             "<div class=\"ui-sheet-body\">" html "</div>"
                             "<footer class=\"ui-sheet-actions\"><button class=\"ui-button ui-sheet-cancel\">cancel</button>"
                             "<button class=\"ui-button ui-sheet-ok\">" (esc ok) "</button></footer>"))
       (.appendChild (.-body js/document) sheet)
       (let [accept (fn [] (reset! done true) (resolve sheet) (.close sheet))]
         (dom/on! ($ sheet ".ui-sheet-ok") "click" accept)
         (dom/on! ($ sheet ".ui-sheet-cancel") "click" (fn [_] (.close sheet)))
         (dom/on! ($ sheet ".ui-sheet-close") "click" (fn [_] (.close sheet)))
         (dom/on! sheet "keydown"
                  (fn [ev]
                    (when (and (= "Enter" (.-key ev)) (dom/matches? (.-target ev) "input[type=text]"))
                      (.preventDefault ev)
                      (accept))))
         ;; closed any way but accepted (Esc, ✕, cancel): the command is given up
         (dom/on! sheet "close"
                  (fn [_]
                    ;; what was accepted is read by whoever waits, then the sheet goes
                    (js/setTimeout (fn [] (.remove sheet)) 0)
                    (when-not @done (reject (js/Error. "cancelled"))))))
       (.showModal sheet)
       ;; the first thing still to be filled in has the focus
       (some-> (or (some #(when (str/blank? (.-value %)) %) ($$ sheet "input[type=text]"))
                   ($ sheet "select, input, textarea"))
               .focus)))))

(defn fields
  "A field for each argument, where no view accepts the command: its name, and
  a box — holding what the command already has for it — whose text is the live
  source of that name. `args` is [[name value-or-nil] ...]."
  [args]
  (str/join (for [[arg value] args]
              (str "<label class=\"ui-input ui-field\"><span class=\"ui-label\">" (esc arg) "</span>"
                   "<input type=\"text\" data-live=\"" (esc arg) "\"" (when (seq (str value)) (str " value=\"" (esc value) "\""))
                   " spellcheck=\"false\" autocomplete=\"off\" /></label>"))))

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
