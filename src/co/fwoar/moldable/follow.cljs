(ns co.fwoar.moldable.follow
  "The browser's side of a followed source (co.fwoar.moldable.progress): a view drawn
  from a source that says :follow carries data-follow — its query, and its inputs as
  refs — and is kept current while it is shown. For each source followed once in a
  drawing, the application's stream of it is asked for (POST <api>/follow: the rows
  as they are, then again each time they change), and each view that draws it has
  its body drawn again from what came, by the drawer of its kind (`drawer!`): by its
  difference from the last drawing (co.fwoar.moldable.dom/draw!), so nothing else of
  the UI is drawn again. A source no drawing follows any longer is let go.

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

(defonce ^{:private true :doc "The sources followed: data-follow text -> {:stream :last :off}."}
  followed (atom {}))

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

(defn- follow!
  "Ask for the stream of the source `key` (a figure's data-follow), as `fig` draws it."
  [key fig]
  (let [{:strs [q in]} (json-attr fig "follow")
        mine #(contains? @followed key)
        open (fn open []
               (sse/follow! (dom/api "follow")
                            {:query q :inputs in :view (dom/data fig "view")
                             :types (json-attr fig "types") :headings (json-attr fig "headings")}
                            (fn [ev]
                              (when (and (mine) (contains? ev "rows"))
                                (swap! followed assoc-in [key :last] ev)
                                (draw-from! key ev)))
                            ;; (a stream the server ends is asked for again while it is followed;
                            ;; one it refuses, or that fails, is not, and the view says so)
                            {:on-end #(when (mine) (swap! followed assoc-in [key :stream] (open)))
                             :on-error (fn [message]
                                         (when (mine)
                                           (swap! followed assoc-in [key :off] message)
                                           (unfollowed! key message)))}))]
    (swap! followed assoc key {:stream (open)})))

(defn sync!
  "Follow each source a view drawn now follows, and let go of the rest."
  []
  (let [figs ($$ js/document "[data-follow]")
        now  (set (keep #(dom/data % "follow") figs))]
    (doseq [[key {:keys [stream]}] @followed :when (not (contains? now key))]
      (swap! followed dissoc key)
      (some-> stream :abort (apply [])))
    (doseq [fig figs
            :let [key (dom/data fig "follow")]
            :when (and key (not (contains? @followed key)))]
      (follow! key fig))
    ;; a view drawn again after its source came is drawn from what came; one whose
    ;; stream was refused says so again
    (doseq [[key {:keys [last off]}] @followed]
      (when last (draw-from! key last))
      (when off (unfollowed! key off)))))

(client/on-draw! ::follow (fn [_] (sync!)))
