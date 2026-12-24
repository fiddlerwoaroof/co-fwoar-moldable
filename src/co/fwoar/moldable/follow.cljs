(ns co.fwoar.moldable.follow
  "The browser's side of a followed source (co.fwoar.moldable.progress): a view drawn
  from a source that says :follow carries data-follow — its query, and its inputs as
  refs — and is kept current while it is shown. The sources a drawing follows are
  asked for together, on one stream (POST <api>/follow {sources […]}: each one's rows
  as they are, then again each time they change, with its key) — a browser has few
  connections to a host, and a stream a source would hold them all (ticket:33e6c7ef);
  the stream is asked for again when the sources followed change — and each view that draws it has
  its body drawn again from what came, by the drawer of its kind (`drawer!`): by its
  difference from the last drawing (co.fwoar.moldable.dom/draw!), so nothing else of
  the UI is drawn again. A source no drawing follows any longer is let go, and what a
  drawing followed ends as another address is about to be shown (`leave!`).

  A host that has no such stream (it answers 404), or one that fails, leaves the view
  as it was drawn and says so beside its body — not followed, and why — rather than
  showing it as if it were kept current (`unfollowed!`).

  This is what a UI showing work going on in the background does: it is watched,
  not read, so it changes as the work goes on — and only it (facts#7ac442e1,
  facts#e90bbcd2; co.fwoar.moldable.interact/underneath keeps what is read)."
  (:require [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.dom :as dom :refer [$$]]
            [co.fwoar.moldable.progress :as progress]
            [co.fwoar.moldable.sse :as sse]))

(defonce ^{:doc "How a view's body is drawn from what its followed source holds now:
  view kind (its data-view) -> (fn [payload figure]) -> the body's HTML."}
  drawers (atom {}))

(defn drawer!
  "Say how a view of the kind `kind` (a component's tag, as its figure's data-view
  says it) draws its body from a followed source's payload (`progress/payload`):
  `f` is (fn [payload figure]) -> HTML, as the server draws the body."
  [kind f]
  (swap! drawers assoc (name kind) f)
  nil)

(drawer! "stat" (fn [{:strs [cells]} fig]
                  (progress/stat-html cells (some-> (.querySelector fig ".ui-stat-label") .-textContent))))
(drawer! "list" (fn [{:strs [cells]} fig]
                  ;; (a list whose items are views is drawn where its views are: not here)
                  (when-not (.querySelector fig ".ui-list-views") (progress/list-html cells))))
(drawer! "table" (fn [{:strs [html]} _] html))
(drawer! "workflow" (fn [{:strs [rows]} fig] (progress/workflow-html (dom/data fig "of") rows)))

(defonce ^{:private true :doc "The sources followed: data-follow text -> {:spec (what is asked for it) :last :off}."}
  followed (atom {}))

(defonce ^{:private true :doc "The one stream the sources followed come on: {:keys (the set it was asked for) :stream}."}
  stream (atom nil))

(defn- draw-from!
  "Each view drawing the followed source `key` drawn again from `payload`."
  [key payload]
  (doseq [fig ($$ js/document "[data-follow]")
          :when (= key (dom/data fig "follow"))
          :let [draw (get @drawers (dom/data fig "view"))
                out  (.querySelector fig ".dl-out")
                html (when (and draw out) (draw payload fig))]
          :when (string? html)]
    (when-not (dom/drawn? out) (dom/remember! out))
    (dom/draw! out html)))

(defn- off-note
  "What a view says when its source is not followed: why, in words."
  [message]
  (if (re-find #"\b40[45]\b" (str message))
    "not followed: this server does not keep it current — what is shown is as it was drawn"
    (str "not followed: " message " — what is shown is as it was drawn")))

(defn- unfollowed!
  "Each view drawing the source `key` says it is not followed (`message`, why): a note
  after its body, once."
  [key message]
  (doseq [fig ($$ js/document "[data-follow]")
          :when (= key (dom/data fig "follow"))
          :let [out (.querySelector fig ".dl-out")]
          :when out]
    (.setAttribute fig "data-follow-off" "1")
    (if-let [note (.querySelector fig ".ui-follow-off")]
      (set! (.-textContent note) (off-note message))
      (.insertAdjacentHTML out "afterend"
                           (str "<p class=\"ui-note ui-follow-off\">" (dom/esc (off-note message)) "</p>")))))

(defn- json-attr [fig k]
  (try (js->clj (js/JSON.parse (or (dom/data fig k) "null"))) (catch :default _ nil)))

(defn- spec
  "What is asked for the source `key` (a figure's data-follow), as `fig` draws it."
  [key fig]
  (let [{:strs [q in]} (json-attr fig "follow")]
    {:key key :query q :inputs in :view (dom/data fig "view")
     :types (json-attr fig "types") :headings (json-attr fig "headings")}))

(defn- open!
  "Ask for the one stream of every source followed now, in place of the last; none
  where nothing is followed."
  []
  (some-> @stream :stream :abort (apply []))
  (let [keys* (set (keys @followed))]
    (if (empty? keys*)
      (reset! stream nil)
      (let [mine? #(identical? % (:token @stream))
            token (js-obj)]
        (reset! stream
                {:keys keys* :token token
                 :stream (sse/follow! (dom/api "follow")
                                      {:sources (vec (for [k (sort keys*)] (get-in @followed [k :spec])))}
                                      (fn [ev]
                                        (let [key (get ev "key")]
                                          (when (and (mine? token) (contains? @followed key) (contains? ev "rows"))
                                            (swap! followed assoc-in [key :last] ev)
                                            (draw-from! key ev))))
                                      ;; (a stream the server ends is asked for again while it is the one;
                                      ;; one it refuses, or that fails, is not, and the views say so)
                                      {:on-end #(when (mine? token) (open!))
                                       :on-error (fn [message]
                                                   (when (mine? token)
                                                     (doseq [key keys* :when (contains? @followed key)]
                                                       (swap! followed assoc-in [key :off] message)
                                                       (unfollowed! key message))))})})))))

(defn sync!
  "Follow each source a view drawn now follows, and let go of the rest: the one
  stream asked for again where that changes what is followed."
  []
  (let [figs ($$ js/document "[data-follow]")
        now  (set (keep #(dom/data % "follow") figs))]
    (doseq [key (keys @followed) :when (not (contains? now key))]
      (swap! followed dissoc key))
    (doseq [fig figs
            :let [key (dom/data fig "follow")]
            :when (and key (not (contains? @followed key)))]
      (swap! followed assoc key {:spec (spec key fig)}))
    (when (not= (set (keys @followed)) (or (:keys @stream) #{}))
      (open!))
    ;; a view drawn again after its source came is drawn from what came; one whose
    ;; stream was refused says so again
    (doseq [[key {:keys [last off]}] @followed]
      (when last (draw-from! key last))
      (when off (unfollowed! key off)))))

(defn leave!
  "Another address is about to be shown: what the drawing being left followed is let
  go of. A stream belongs to the drawing that opened it and ends with it — a page
  shown next follows nothing, and is not always drawn as a UI is (so `sync!` would
  not be asked) — and the next drawing follows what it shows (ticket:3534d2fb)."
  []
  (some-> @stream :stream :abort (apply []))
  (reset! stream nil)
  (reset! followed {}))

(dom/on-leaving! ::follow leave!)
(client/on-draw! ::follow (fn [_] (sync!)))
