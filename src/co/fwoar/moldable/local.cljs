(ns co.fwoar.moldable.local
  "A view drawn in the page from its data, by the framework's own renderer.

  An inspector comes with only the view it shows worked out. Another is drawn
  when its tab is chosen, and this is how a page that has the renderer draws it
  (`co.fwoar.moldable.dom/host!`'s `:view-html`): the store is asked for **the
  view's data** — POST <api>/ui-view: what its own drawing of the view read of the
  graph and was answered by its capabilities, under the asker's authority
  (co.fwoar.moldable.cut) — and the view is drawn from that with
  co.fwoar.moldable.ui/view-drawing: the same code over the same answers, so it is
  the drawing the server would have made. Nothing else is fetched for it: not the
  graph, not the UI.

  The library and the schema a view is drawn with (the answer's \"frame\") come
  once, and again when they change: the answer names the one it was made with
  (\"stamp\"), and the asker says which it holds. Where the store answers with a
  drawing instead (something read was not data), that is what is shown.

  A page that does not load this has no renderer, and its client asks the store
  for the drawing: neither side is made to draw."
  (:require [co.fwoar.moldable.cut :as cut]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.dom :as dom]
            [co.fwoar.moldable.files]
            [co.fwoar.moldable.layout]
            [co.fwoar.moldable.progress]
            [co.fwoar.moldable.snapshot :as sent]
            [co.fwoar.moldable.ui :as ui]
            [shadow.cljs.modern :refer [js-await]]))

(defonce ^{:private true :doc "What a view's data is drawn with: {:stamp :library :schema}."} frame (atom nil))

(defn view-html
  "One view of an object apart from its UI — what an :inspector's panel holds for
  a view it did not work out — drawn here -> a promise of the HTML (nil where the
  object has no such view). `asked`: {:name (the UI) :source (a designer's working
  copy, or \"\") :state :object :view :type}. `opts`: `:around`, (fn [draw]) ->
  (draw) with whatever an application's components need bound while they draw."
  ([asked] (view-html asked nil))
  ([{:keys [name source state object view type signal]} {:keys [around]}]
   (let [around (or around (fn [draw] (draw)))
         as     (when (ui/value? object) (some-> (not-empty type) keyword))]
     (js-await [^js res (js/fetch (dom/api "ui-view")
                                  #js {:method  "POST"
                                       ;; (asked again before this came, it is aborted)
                                       :signal  (or signal js/undefined)
                                       :headers #js {"Content-Type" "application/json"}
                                       :body    (js/JSON.stringify
                                                 (clj->js {:name name :source (or source "") :state state
                                                           :object object :view view :type type
                                                           :have (:stamp @frame)}))})]
       (js-await [^js out (-> (.json res) (.catch (fn [_] #js {})))]
         (cond
           (not (.-ok res))
           (throw (js/Error. (or (.-error out) (str "the view's data: " (.-status res)))))

           (some? (.-html out))
           (.-html out)

           :else
           (do (when-let [^js f (.-frame out)]
                 (reset! frame {:stamp   (.-stamp out)
                                :library (sent/load-library (.-library f))
                                :schema  (js->clj (.-schema f))}))
               (let [{:keys [library schema]} @frame
                     ^js snap (.-snapshot out)
                     {:keys [db given]} (cut/replay {:db      (d/from-serializable (.-db snap))
                                                     :answers (.-answers out)
                                                     :calls   (.-calls out)
                                                     :given   (js->clj (.-given out))})]
                 (:html (around
                         #(ui/view-drawing {:db db :schema schema :built (.-built snap)}
                                           (ui/parse (.-source out))
                                           (merge given
                                                  {:library library
                                                   :state   (into {} (for [[k v] state] [(keyword k) v]))})
                                           object view as)))))))))))
