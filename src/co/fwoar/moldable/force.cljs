(ns co.fwoar.moldable.force
  "Direct manipulation of a view the server drew (co.fwoar.moldable.views), which
  is not a command: a force graph dragged, panned and zoomed, and a query's
  table sorted again by a click on its heading. Everything else of either is
  whole as it came.

  A graph arrives laid out: the server settled it with the same forces
  (`views/layout`, d3-force's, the many-body force exact). Here the layout is
  taken from the drawing — each node's translate(x,y), each link's ends — and
  the same forces are run again, from rest, only while a node is dragged and
  until they settle after it is let go. A click on a node that did not move is
  handed to whoever made the graph draggable (the command loop, on that node's
  presentation); without one it follows the node's link. Its links are for a
  reader without the script: here a click on a node is a pointer gesture.

  The simulation is a JavaScript object with a `stop` method, stopped where the
  graph is evicted (`dom/on-evict!`, by whoever hydrated it). How many have been
  started and stopped is counted (`counts`), for the end-to-end test."
  (:require [co.fwoar.moldable.dom :as dom :refer [$$]]))

(defonce ^{:private true :doc "Simulations started and stopped, for a test to read."} tally
  (atom {:started 0 :stopped 0}))

(defn counts "How many simulations have been started and stopped -> {:started :stopped}." [] @tally)

;; ------------------------------------------------------------------ the forces
;;
;; d3-force's, as `views/layout` runs them: link (its distance, strength 0.4,
;; biased by degree), many-body (exact; -160, or -60 above 150 nodes), center, a
;; pull to the middle (x 0.04, y 0.06), collide (each node's radius + 2), the
;; velocity decaying by 0.4 a tick. A node held (fx/fy) stays where it is held.

(def ^:private alpha-min 0.001)
(def ^:private alpha-decay 0.02276277904418933) ; 1 - 0.001^(1/300)
(def ^:private jiggle 1e-6)

(defn- tick!
  "One step of the forces over `s` (nodes {:x :y :vx :vy :r :fx :fy} in a JS
  array, edges [{:s :t}] by index), alpha already moved."
  [{:keys [nodes edges cnt w h distance charge]} alpha]
  (let [n  (alength nodes)
        cx (/ w 2) cy (/ h 2)]
    (doseq [{:keys [s t]} edges]
      (let [^js a (aget nodes s) ^js b (aget nodes t)
            dx (- (+ (.-x b) (.-vx b)) (+ (.-x a) (.-vx a)))
            dy (- (+ (.-y b) (.-vy b)) (+ (.-y a) (.-vy a)))
            dx (if (zero? dx) jiggle dx) dy (if (zero? dy) jiggle dy)
            l  (js/Math.sqrt (+ (* dx dx) (* dy dy)))
            k  (* (/ (- l distance) l) alpha 0.4)
            fx (* dx k) fy (* dy k)
            bias (/ (aget cnt s) (+ (aget cnt s) (aget cnt t)))]
        (set! (.-vx b) (- (.-vx b) (* fx bias))) (set! (.-vy b) (- (.-vy b) (* fy bias)))
        (set! (.-vx a) (+ (.-vx a) (* fx (- 1 bias)))) (set! (.-vy a) (+ (.-vy a) (* fy (- 1 bias))))))
    (dotimes [i n]
      (let [^js p (aget nodes i)]
        (dotimes [j n]
          (when (not= i j)
            (let [^js q (aget nodes j)
                  dx (- (.-x q) (.-x p)) dy (- (.-y q) (.-y p))
                  dx (if (zero? dx) jiggle dx)
                  l  (+ (* dx dx) (* dy dy))
                  l  (if (< l 1) (js/Math.sqrt l) l)
                  k  (/ (* charge alpha) l)]
              (set! (.-vx p) (+ (.-vx p) (* dx k))) (set! (.-vy p) (+ (.-vy p) (* dy k))))))))
    (when (pos? n)
      (let [mx (- (/ (areduce nodes i acc 0 (+ acc (.-x ^js (aget nodes i)))) n) cx)
            my (- (/ (areduce nodes i acc 0 (+ acc (.-y ^js (aget nodes i)))) n) cy)]
        (dotimes [i n]
          (let [^js p (aget nodes i)] (set! (.-x p) (- (.-x p) mx)) (set! (.-y p) (- (.-y p) my))))))
    (dotimes [i n]
      (let [^js p (aget nodes i)]
        (set! (.-vx p) (+ (.-vx p) (* (- cx (.-x p)) 0.04 alpha)))
        (set! (.-vy p) (+ (.-vy p) (* (- cy (.-y p)) 0.06 alpha)))))
    (dotimes [i n]
      (let [^js p (aget nodes i) ri (+ (.-r p) 2) xi (+ (.-x p) (.-vx p)) yi (+ (.-y p) (.-vy p))]
        (loop [j (inc i)]
          (when (< j n)
            (let [^js q (aget nodes j) rj (+ (.-r q) 2) r (+ ri rj)
                  dx (- xi (+ (.-x q) (.-vx q))) dy (- yi (+ (.-y q) (.-vy q)))
                  dx (if (zero? dx) jiggle dx)
                  l  (+ (* dx dx) (* dy dy))]
              (when (< l (* r r))
                (let [l (js/Math.sqrt l) k (/ (- r l) l)
                      fx (* dx k) fy (* dy k)
                      wt (/ (* rj rj) (+ (* ri ri) (* rj rj)))]
                  (set! (.-vx p) (+ (.-vx p) (* fx wt))) (set! (.-vy p) (+ (.-vy p) (* fy wt)))
                  (set! (.-vx q) (- (.-vx q) (* fx (- 1 wt)))) (set! (.-vy q) (- (.-vy q) (* fy (- 1 wt))))))
              (recur (inc j)))))))
    (dotimes [i n]
      (let [^js p (aget nodes i)]
        (if (some? (.-fx p))
          (do (set! (.-x p) (.-fx p)) (set! (.-vx p) 0))
          (do (set! (.-vx p) (* (.-vx p) 0.6)) (set! (.-x p) (+ (.-x p) (.-vx p)))))
        (if (some? (.-fy p))
          (do (set! (.-y p) (.-fy p)) (set! (.-vy p) 0))
          (do (set! (.-vy p) (* (.-vy p) 0.6)) (set! (.-y p) (+ (.-y p) (.-vy p)))))))))

(defn- simulation
  "A simulation at rest over `s`, calling `on-tick` after each step -> a JS
  object: restart(target) runs it toward that alpha, release() lets it settle,
  stop() ends it for good."
  [s on-tick]
  (let [alpha  (atom 0) target (atom 0) frame (atom nil) stopped (atom false)
        run    (fn run []
                 (reset! frame nil)
                 (when-not @stopped
                   (swap! alpha #(+ % (* (- @target %) alpha-decay)))
                   (tick! s @alpha)
                   (on-tick)
                   (when (or (pos? @target) (>= @alpha alpha-min))
                     (reset! frame (js/requestAnimationFrame run)))))
        go!    (fn [] (when (and (nil? @frame) (not @stopped)) (reset! frame (js/requestAnimationFrame run))))]
    (swap! tally update :started inc)
    #js {:restart (fn [t] (reset! target t) (go!))
         :release (fn [] (reset! target 0) (go!))
         :stop    (fn []
                    (when-not @stopped
                      (reset! stopped true)
                      (swap! tally update :stopped inc)
                      (some-> @frame js/cancelAnimationFrame)
                      (reset! frame nil)))}))

;; ------------------------------------------------------------------- a graph

(defn- not-empty-num [x] (when-not (zero? x) x))

(defn- modified? [^js ev]
  (or (.-metaKey ev) (.-ctrlKey ev) (.-shiftKey ev) (.-altKey ev) (pos? (.-button ev))))

(defn- translate [el]
  (let [[_ x y] (re-find #"translate\(([^,]+),([^)]+)\)" (or (.getAttribute el "transform") ""))]
    [(js/Number x) (js/Number y)]))

(defn- graph!
  "Make the force graph drawn in `box` draggable -> its simulation."
  [box on-node-click]
  (let [svg   (first ($$ box ":scope > svg.g-svg"))
        W     (or (some-> (dom/data svg "w") js/Number) 720)
        H     (or (some-> (dom/data svg "h") js/Number) 420)
        view  (first ($$ svg ":scope > g"))
        tip   (first ($$ box ":scope > .g-tip"))
        els   ($$ view ":scope > .g-node")
        lines ($$ view ":scope > .g-link")
        nodes (into-array (for [el els :let [[x y] (translate el)]]
                            #js {:x x :y y :vx 0 :vy 0 :fx nil :fy nil
                                 :r (or (some-> (dom/data el "r") js/Number) 4)
                                 :id (js/Number (dom/data el "eid"))
                                 :title (or (some-> (.querySelector el "title") .-textContent) "")
                                 :href (some-> (.querySelector el "a") (.getAttribute "href"))}))
        edges (vec (for [l lines] {:s (js/Number (dom/data l "s")) :t (js/Number (dom/data l "t"))}))
        cnt   (let [c (js/Array. (alength nodes))]
                (.fill c 0)
                (doseq [{:keys [s t]} edges] (aset c s (inc (aget c s))) (aset c t (inc (aget c t))))
                c)
        draw  (fn []
                (doseq [[i {:keys [s t]}] (map-indexed vector edges)
                        :let [^js a (aget nodes s) ^js b (aget nodes t)
                              dx (- (.-x b) (.-x a)) dy (- (.-y b) (.-y a))
                              len (or (not-empty-num (js/Math.hypot dx dy)) 1)
                              r (+ (.-r b) 1)
                              l (nth lines i)]]
                  (.setAttribute l "x1" (.-x a)) (.setAttribute l "y1" (.-y a))
                  (.setAttribute l "x2" (- (.-x b) (* (/ dx len) r)))
                  (.setAttribute l "y2" (- (.-y b) (* (/ dy len) r))))
                (dotimes [i (alength nodes)]
                  (let [^js p (aget nodes i)]
                    (.setAttribute (nth els i) "transform" (str "translate(" (.-x p) "," (.-y p) ")")))))
        ^js sim (simulation {:nodes nodes :edges edges :cnt cnt :w W :h H
                           :distance (or (some-> (dom/data svg "distance") js/Number) 70)
                           :charge (if (> (alength nodes) 150) -60 -160)}
                          draw)
        tf    (atom {:x 0 :y 0 :k 1})
        apply-tf! (fn [] (let [{:keys [x y k]} @tf] (.setAttribute view "transform" (str "translate(" x "," y ") scale(" k ")"))))
        to-svg (fn [^js ev]
                 (let [r (.getBoundingClientRect svg)]
                   {:x (/ (* (- (.-clientX ev) (.-left r)) W) (.-width r))
                    :y (/ (* (- (.-clientY ev) (.-top r)) H) (.-height r))}))
        node-of (fn [target] (when-let [g (dom/closest target ".g-node")]
                               (let [i (.indexOf (into-array els) g)] (when (>= i 0) (aget nodes i)))))
        drag  (atom nil)]
    (.addEventListener svg "click" (fn [ev] (when (dom/closest (.-target ev) ".g-node")
                                              (.preventDefault ev) (.stopPropagation ev))))
    (.addEventListener svg "wheel"
                       (fn [ev]
                         (.preventDefault ev)
                         (let [{px :x py :y} (to-svg ev) {:keys [x y k]} @tf
                               k' (max 0.2 (min 5 (* k (js/Math.exp (* (- (.-deltaY ev)) 0.0015)))))]
                           (reset! tf {:k k' :x (- px (/ (* (- px x) k') k)) :y (- py (/ (* (- py y) k') k))})
                           (apply-tf!)))
                       #js {:passive false})
    (.addEventListener svg "pointerdown"
                       (fn [ev]
                         (let [p (to-svg ev)]
                           (if-let [^js n (node-of (.-target ev))]
                             (do (reset! drag {:node n :moved false})
                                 (set! (.-fx n) (.-x n)) (set! (.-fy n) (.-y n)))
                             (reset! drag {:pan true :x0 (- (:x p) (:x @tf)) :y0 (- (:y p) (:y @tf))}))
                           (.setPointerCapture svg (.-pointerId ev)))))
    (.addEventListener svg "pointermove"
                       (fn [ev]
                         (let [p (to-svg ev) {:keys [^js node pan moved x0 y0]} @drag]
                           (cond
                             node (do (when-not moved
                                        (swap! drag assoc :moved true)
                                        (.restart sim 0.3))
                                      (let [{:keys [x y k]} @tf]
                                        (set! (.-fx node) (/ (- (:x p) x) k))
                                        (set! (.-fy node) (/ (- (:y p) y) k))))
                             pan  (do (swap! tf assoc :x (- (:x p) x0) :y (- (:y p) y0)) (apply-tf!))
                             tip  (if-let [^js n (node-of (.-target ev))]
                                    (let [r (.getBoundingClientRect box)]
                                      (set! (.-hidden tip) false)
                                      (set! (.-textContent tip) (.-title n))
                                      (set! (.. tip -style -left) (str (+ (- (.-clientX ev) (.-left r)) 12) "px"))
                                      (set! (.. tip -style -top) (str (+ (- (.-clientY ev) (.-top r)) 12) "px")))
                                    (set! (.-hidden tip) true))))))
    (.addEventListener svg "pointerup"
                       (fn [ev]
                         (when-let [{:keys [^js node moved]} @drag]
                           (when node
                             (.release sim)
                             (let [only-alt? (and (.-altKey ev) (not (.-metaKey ev)) (not (.-ctrlKey ev))
                                                  (not (.-shiftKey ev)) (not (pos? (.-button ev))))]
                               (cond
                                 (and (not moved) on-node-click (or (not (modified? ev)) only-alt?))
                                 (on-node-click (.-id node) ev)
                                 (and (not moved) (.-href node))
                                 (dom/navigate! (.-href node))
                                 :else
                                 (do (set! (.-fx node) nil) (set! (.-fy node) nil))))))
                         (reset! drag nil)))
    sim))

;; ------------------------------------------------------------------- a table

(declare hydrate!)

(defn- table!
  "A query's table drawn in `box`: a click on a heading draws it again, sorted by
  that column — the one sorted toggles, another begins ascending."
  [box table {:keys [src inputs opts] :as what} on-node-click]
  (doseq [th ($$ table "th")]
    (.addEventListener th "click"
                       (fn [_]
                         (let [col  (js/Number (dom/data th "col"))
                               desc (.contains (.-classList th) "asc")]
                           (-> (dom/graph-render src (or inputs []) "table" (assoc (or opts {}) :sort col :desc desc))
                               (.then (fn [html]
                                        (dom/put! box html)
                                        (hydrate! box (assoc what :view "table" :opts (assoc (or opts {}) :sort col :desc desc))
                                                  on-node-click)))
                               (.catch (fn [e]
                                         (.insertAdjacentHTML box "beforeend"
                                                              (str "<p class=\"g-err mono\">" (dom/esc (.-message e)) "</p>"))))))))))

(defn hydrate!
  "Make what the server drew of a query in `box` (`what`: {:src :inputs :view
  :opts}) interactive: a table sorts by its headings, a force graph is dragged,
  panned and zoomed. -> a promise of the graph's simulation, or of nil."
  [box what on-node-click]
  (js/Promise.resolve
   (when box
     (when-let [t (first ($$ box ":scope > table.g-table"))] (table! box t what on-node-click))
     (when (first ($$ box ":scope > svg.g-svg"))
       (graph! box on-node-click)))))

(defn render-into!
  "Draw a query's result in `box` (the server's drawing, GET <api>/graph?fn=render)
  and make it interactive -> a promise of the graph's simulation, or of nil."
  [box {:keys [src inputs view opts] :as what}]
  (-> (dom/graph-render src (or inputs []) view (or opts {}))
      (.then (fn [html] (dom/put! box html) (hydrate! box what nil)))))

;; what the framework does where the application says nothing else (dom/host!)
(reset! dom/direct {:hydrate-view! hydrate! :render-into! render-into!})
