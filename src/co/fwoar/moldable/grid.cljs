(ns co.fwoar.moldable.grid
  "The :grid component in the browser: rows edited in place. Its rows are its
  own data (the live source :value): as a cell changes, a row is added or one
  is taken out, the rows as written are put in the hidden box that carries them,
  which then says it changed — so whatever shows the grid (a property being
  edited, a sheet) reads them the way it reads any field."
  (:require [clojure.string :as str]
            [cljs.reader :as reader]
            [co.fwoar.moldable.dom :as dom :refer [$ $$]]))

(defn- cell-value
  "What a cell holds: its text, or — a cell of data — what the text reads as (the
  text itself where it does not read)."
  [input]
  (let [text (.-value input)]
    (if (and (.hasAttribute input "data-edn") (seq (str/trim text)))
      (try (reader/read-string text) (catch :default _ text))
      text)))

(defn rows
  "A grid's rows as they stand: each its cells, the empty ones at its end left
  out; a row with nothing in it is no row."
  [grid]
  (vec (for [tr ($$ grid "tbody tr")
             :let [cells (mapv cell-value ($$ tr "td input"))
                   kept  (loop [cells cells]
                           (if (and (seq cells) (let [c (peek cells)] (or (nil? c) (= "" c)))) (recur (pop cells)) cells))]
             :when (seq kept)]
         kept)))

(defn- changed!
  "Put the rows as written in the box that carries them, and say it changed."
  [grid]
  (when-let [box ($ grid ".ui-grid-value")]
    (set! (.-value box) (pr-str (rows grid)))
    (.dispatchEvent box (js/Event. "change" #js {:bubbles true}))))

(defonce ^{:doc "The grids on the page are listened to, once."} listening
  (do
    (.addEventListener
     js/document "change"
     (fn [ev]
       (let [t (.-target ev)]
         (when-let [grid (and (not (.contains (.-classList t) "ui-grid-value")) (dom/closest t ".ui-grid"))]
           (.stopPropagation ev) ; a cell's change is the grid's, said once by its box
           (changed! grid))))
     true)
    (.addEventListener
     js/document "click"
     (fn [ev]
       (let [t (.-target ev)]
         (cond
           (dom/closest t "[data-grid-add]")
           (when-let [grid (dom/closest t ".ui-grid")]
             (.preventDefault ev)
             (.appendChild ($ grid "tbody") (.cloneNode (.-firstElementChild (.-content ($ grid "template"))) true))
             (some-> ($ grid "tbody tr:last-child input") .focus))

           (dom/closest t "[data-grid-remove]")
           (when-let [grid (dom/closest t ".ui-grid")]
             (.preventDefault ev)
             (.remove (dom/closest t "tr"))
             (changed! grid))))))
    true))
