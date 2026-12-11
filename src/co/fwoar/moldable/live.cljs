;; (the live data, the scroll and the folds of what was wiki.ui.page)
(ns co.fwoar.moldable.live
  "What changes in the browser without a redraw. A *live* source's rows are
  made here (`publish!`) and whatever follows it is marked: of the rows a
  component drew under data-follows=<name>, those whose data-key is in the first
  column are `active`. The :scroll-observer's source is one (the element being
  read); a folded list is remembered from page to page."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.dom :as dom :refer [$$]]))

(defn- page-y "Where an element's top is in the page." [el]
  (+ (.-top (.getBoundingClientRect el)) (.-scrollY js/window)))

;; ------------------------------------------------------------------ live data

(defonce ^{:doc "The live sources: name -> rows, as last published."} live (atom {}))

(defn publish!
  "A live source's rows, made here. Whatever follows it is marked: of the rows
  a component drew under data-follows=<name>, those whose data-key is in the
  first column are `active`."
  [source rows]
  (swap! live assoc source rows)
  (let [keys (set (map (comp str first) rows))]
    (doseq [el  ($$ js/document (str "[data-follows=\"" source "\"]"))
            ;; its rows: what it holds, or itself where it is one row
            row (if (.hasAttribute el "data-key") [el] ($$ el "[data-key]"))]
      (dom/class! row "active" (contains? keys (dom/data row "key"))))))

;; ----------------------------------------------------------- watching the scroll

(defn observe-scroll!
  "scroll-observer: of the elements its mark names, the one being read — the
  last whose top has passed 120px under the window's — published as its live
  source."
  []
  (doseq [mark ($$ js/document "[data-behaviour=\"scroll-observer\"]")]
    (let [ids (remove str/blank? (str/split (or (dom/data mark "ids") "") #" "))]
      (when (seq ids)
        (let [cutoff  (+ (.-scrollY js/window) 120)
              reading (reduce (fn [at id]
                                (let [el (.getElementById js/document id)]
                                  (if (and el (<= (page-y el) cutoff)) id at)))
                              (first ids) ids)]
          (publish! (dom/data mark "live") [[reading]]))))))

(defn scroll-to!
  "Bring the element with an id to the top, and say so in the address without
  adding to the history. Instant, not smooth: a smooth scroll is dropped once
  the click's default is prevented."
  [id]
  (when-let [el (.getElementById js/document id)]
    (.scrollIntoView el #js {:block "start"})
    (.replaceState js/history nil "" (str (.-pathname js/location) (.-search js/location) "#" id))
    (observe-scroll!)))

;; -------------------------------------------------------------------- folding

(defonce ^{:doc "The lists folded away, by name: kept from page to page until unfolded."}
  folded (atom #{}))

(defn apply-folds!
  "Show each fold gadget, and the box it heads, as folded or not."
  []
  (doseq [btn ($$ js/document ".rail-collapse[data-command]")
          :let [[command what] (js->clj (js/JSON.parse (dom/data btn "command")))]
          :when (= "fold" command)]
    (let [on? (contains? @folded what)]
      (dom/class! (.-parentElement (dom/closest btn ".rail-label")) "collapsed" on?)
      (dom/text! btn (if on? "▸" "▾"))
      (.setAttribute btn "aria-expanded" (str (not on?)))
      (.setAttribute btn "title" (if on? "expand" "collapse")))))

(defn fold! [what]
  (swap! folded (if (contains? @folded what) disj conj) what)
  (apply-folds!))

(defonce ^{:doc "The scroll is watched, once: at most once a frame."} watching
  (let [waiting (atom false)]
    (.addEventListener js/window "scroll"
                       (fn [_]
                         (when-not @waiting
                           (reset! waiting true)
                           (js/requestAnimationFrame (fn [] (reset! waiting false)
                                                       (observe-scroll!)))))
                       #js {:passive true})
    true))
