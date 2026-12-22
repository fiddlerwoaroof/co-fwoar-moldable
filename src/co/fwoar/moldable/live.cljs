;; (the live data, the scroll and the folds of what was wiki.ui.page)
(ns co.fwoar.moldable.live
  "What changes in the browser without a redraw. A *live* source's rows are
  made here (`publish!`) and whatever follows it is marked: of the rows a
  component drew under data-follows=<name>, those whose data-key is the first of
  the source's keys that any of them has are `active`. The :scroll-observer's source is one (the element being
  read); a folded list is remembered from page to page."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.dom :as dom :refer [$$]]))

(defn- page-y "Where an element's top is in the page." [el]
  (+ (.-top (.getBoundingClientRect el)) (.-scrollY js/window)))

;; ------------------------------------------------------------------ live data

(defonce ^{:doc "The live sources: name -> rows, as last published."} live (atom {}))

(defonce ^{:doc "How a follower that is drawn from a live source's rows is drawn:
  kind -> (fn [rows el]) -> the HTML it holds (see `drawer!`)."}
  drawers (atom {}))

(defn drawer!
  "Say how a follower of the kind `kind` is drawn from the rows it follows: `f`
  is (fn [rows el]) -> the HTML `el` holds. A component that draws such a hook
  says the kind beside the source (data-follows=<name> data-rows=<kind>), and
  draws on the server what `f` draws here."
  [kind f]
  (swap! drawers assoc kind f)
  nil)

(defn- scroller
  "The nearest element around `el` that scrolls on its own (overflow-y auto or
  scroll, and more to show than it has room for), short of the document's own: nil
  where there is none."
  [el]
  (loop [at (.-parentElement el)]
    (when (and at (not= at (.-body js/document)) (not= at (.-documentElement js/document)))
      (let [oy (.-overflowY (js/getComputedStyle at))]
        (if (and (#{"auto" "scroll"} oy) (> (.-scrollHeight at) (.-clientHeight at)))
          at
          (recur (.-parentElement at)))))))

(defn keep-in-view!
  "Scroll the box `el` scrolls in, never the page, by as little as brings the whole
  of `el` into it (nothing where it is in sight): the heading index's row of the
  heading being read, kept in sight as the page is read."
  [el]
  (when-let [box (scroller el)]
    (let [b   (.getBoundingClientRect box)
          r   (.getBoundingClientRect el)
          top (.-scrollTop box)]
      (cond
        (< (.-top r) (.-top b))       (set! (.-scrollTop box) (- top (- (.-top b) (.-top r))))
        (> (.-bottom r) (.-bottom b)) (set! (.-scrollTop box)
                                            (min (+ top (- (.-bottom r) (.-bottom b)))
                                                 ;; (taller than the box: its top in sight)
                                                 (+ top (- (.-top r) (.-top b)))))))))

(defn scroll-main!
  "Move the scroll of the window's main part — the document's, where the page is
  read — \"top\", \"bottom\", \"page-up\" or \"page-down\" (a page as the browser
  pages one: seven eighths of what is in view): the :scroll effect."
  [where]
  (let [el   (or (.-scrollingElement js/document) (.-documentElement js/document))
        page (* 0.875 (.-clientHeight el))
        y    (case (str where)
               "top"       0
               "bottom"    (.-scrollHeight el)
               "page-up"   (- (.-scrollTop el) page)
               "page-down" (+ (.-scrollTop el) page)
               nil)]
    (when y (.scrollTo js/window 0 y))))

(defn publish!
  "A live source's rows, made here. Whatever follows it is brought up to date. A
  follower that is drawn from the rows (data-rows: the kind a `drawer!` was
  given for) is drawn again by its difference from the last drawing; of any
  other, the rows a component drew under data-follows=<name> are marked `active`
  by their data-key: those called by the first of the source's keys — the first
  column, in the rows' order, the most particular first — that any of the
  follower's rows is called by. So a follower with several rows the source
  names (a row of links, where the address shown is a route of its own and a UI
  too) marks one of them."
  [source rows]
  (swap! live assoc source rows)
  (let [keys (map (comp str first) rows)]
    (doseq [el ($$ js/document (str "[data-follows=\"" source "\"]"))]
      (if-let [draw (some->> (dom/data el "rows") (get @drawers))]
        (do (when-not (dom/drawn? el) (dom/remember! el)) ; it came drawn: the server's
            (dom/draw! el (draw rows el)))
        ;; its rows: what it holds, or itself where it is one row
        (let [its   (if (.hasAttribute el "data-key") [el] ($$ el "[data-key]"))
              named (set (map #(dom/data % "key") its))
              key   (some named keys)]
          (doseq [row its
                  :let [now? (and (some? key) (= key (dom/data row "key")))
                        was? (.contains (.-classList row) "active")]]
            (dom/class! row "active" now?)
            ;; a follower that asks for it (data-keep-in-view) keeps the row newly
            ;; marked in sight
            (when (and now? (not was?) (.hasAttribute el "data-keep-in-view"))
              (keep-in-view! row))))))))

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

(defonce ^{:private true
           :doc "What counts a promise of the page's work as in flight (the client's
  `busy!`, given by `counted!`: this namespace is beneath it)."}
  counting (atom identity))

(defn counted!
  "Have `f` (a promise -> it) count what is done here while the page waits for it: the
  frame a scroll waits for before it says what is being read."
  [f]
  (reset! counting f))

(defonce ^{:doc "The scroll is watched, once: at most once a frame. Until the frame has
  said what is being read, the page is not done drawing (`counted!`)."} watching
  (let [waiting (atom false)]
    (.addEventListener js/window "scroll"
                       (fn [_]
                         (when-not @waiting
                           (reset! waiting true)
                           (@counting
                            (js/Promise.
                             (fn [resolve]
                               (js/requestAnimationFrame
                                (fn [] (reset! waiting false)
                                  (try (observe-scroll!) (finally (resolve nil))))))))))
                       #js {:passive true})
    true))
