(ns co.fwoar.moldable.follow
  "The browser's side of a followed source (co.fwoar.moldable.progress): a view drawn
  from a source that says :follow carries data-follow — its query, and its inputs as
  refs — and is kept current while it is shown. Every source the page follows comes on
  one stream for the page's whole life (POST <api>/follow: co.fwoar.moldable.follow;
  facts#e0a96377, ticket:acf33e88), opened when something is first followed and kept as
  other addresses are shown: what a drawing follows is subscribed to it, and what the
  drawing being left followed let go of (<api>/follow/subscribe, /unsubscribe — what to
  ask is progress/stream-requests'), so a browser's few connections to a host are never
  held by streams (ticket:33e6c7ef). Each event says its source's key, and is handed to
  the views that follow it: each has its body drawn again from what came, by the drawer
  of its kind (`drawer!`), by its difference from the last drawing
  (co.fwoar.moldable.dom/draw!), so nothing else of the UI is drawn again. A stream that
  the server ends once open is opened again at once with all that is followed; one the
  server has forgotten (410) too. One lost — the connection gone, whether or not it had
  opened, or the server unable to answer (5xx) — is opened again after a wait of full
  jitter that doubles, from a second to thirty, and is a second again once one opens
  (progress/stream-lost, facts#8fc2b25f); meanwhile its views stay as they were drawn.

  A host that has no such stream (it answers 404), or one that refuses it (401, 403),
  leaves the view as it was drawn and says so beside its body — not followed, and why —
  rather than showing it as if it were kept current (`unfollowed!`).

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

(defonce ^{:private true :doc "The page's one stream: {:stream (its id, once it said it) :held (the keys the
  server carries) :opening :token (whose events are heard) :handle (to end it) :attempt (the tries at
  opening it since one last opened: progress/stream-lost's) :timer (the wait before it is opened again)}."}
  link (atom {:held [] :opening false :attempt 0}))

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

(defn- off!
  "The sources `keys` are not followed (`message`, why): kept so, and said."
  [keys message]
  (doseq [key keys :when (contains? @followed key)]
    (swap! followed assoc-in [key :off] message)
    (unfollowed! key message)))

(defn- json-attr [fig k]
  (try (js->clj (js/JSON.parse (or (dom/data fig k) "null"))) (catch :default _ nil)))

(defn- spec
  "What is asked for the source a figure follows (its data-follow), as `fig` draws it."
  [fig]
  (let [{:strs [q in]} (json-attr fig "follow")]
    (cond-> {"query" q "inputs" (or in []) "view" (dom/data fig "view")}
      (json-attr fig "types")    (assoc "types" (json-attr fig "types"))
      (json-attr fig "headings") (assoc "headings" (json-attr fig "headings")))))

(declare reconcile!)

(defn- dropped!
  "The stream is no longer: what it carried is carried by none."
  []
  (some-> @link :handle :abort (apply []))
  (swap! link assoc :stream nil :held [] :opening false :token nil :handle nil))

(defn- lost!
  "The page's stream failed or ended (`lost`, as progress/stream-lost reads it, less the
  tries): dropped, and opened again after the wait that says — or, refused, its sources
  `keys*` are not followed (`message`, why)."
  [keys* message lost]
  (let [{what "do" wait "wait" attempt "attempt"} (progress/stream-lost (assoc lost "attempt" (:attempt @link)) js/Math.random)]
    (dropped!)
    (some-> (:timer @link) js/clearTimeout)
    (if (= "unfollow" what)
      (do (swap! link assoc :timer nil)
          (off! keys* message))
      (swap! link assoc :attempt attempt
             :timer (js/setTimeout #(do (swap! link assoc :timer nil) (reconcile!)) wait)))))

(defn- open!
  "Open the page's stream, asking for the sources of `body` ({sources})."
  [body]
  (let [token (js-obj)
        mine? #(identical? token (:token @link))
        keys* (keep #(get % "key") (get body "sources"))]
    (swap! link assoc :token token)
    (swap! link assoc :handle
           (sse/follow! (dom/api "follow") body
                        (fn [ev]
                          (when (mine?)
                            (let [{what "do" stream "stream" k "key"} (progress/stream-event ev)]
                              (case what
                                "opened" (do (swap! link assoc :stream stream :opening false :attempt 0)
                                             (reconcile!))
                                "route"  (when (and (contains? @followed k) (contains? ev "rows"))
                                           (swap! followed assoc-in [k :last] ev)
                                           (draw-from! k ev))
                                nil))))
                        ;; (what follows a stream that ended or failed is progress/stream-lost's: one
                        ;; refused is not opened again, and the views say so; any other is)
                        {:on-end #(when (mine?)
                                    (lost! keys* nil {"opened" (some? (:stream @link)) "ended" true}))
                         :on-error (fn [message status]
                                     (when (mine?)
                                       (lost! keys* message {"opened" (some? (:stream @link)) "status" status})))}))))

(defn- ask!
  "Send a request against the stream (`route`, `body`) and act on its answer."
  [route body]
  (let [keys* (or (seq (keep #(get % "key") (get body "sources"))) (get body "keys"))
        p (-> (js/fetch (dom/api route) #js {:method "POST" :headers #js {"Content-Type" "application/json"}
                                             :body (js/JSON.stringify (clj->js body))})
              (.then (fn [^js res] (.-status res)) (fn [_] 0))
              (.then (fn [status]
                       (when (and (not= 200 status) (= (get body "stream") (:stream @link)))
                         (case (progress/stream-refused route status)
                           "reopen"   (do (dropped!) (reconcile!))
                           "unfollow" (when (= route "follow/subscribe") (off! keys* (str "server returned " status)))
                           ;; (asked again in a while: what the server carries is not known)
                           (do (swap! link update :held #(vec (remove (set keys*) %)))
                               (js/setTimeout reconcile! 1000)))))))]
    (client/busy! p)
    p))

(defn- reconcile!
  "Make the stream carry what is followed now (and not refused): open it, subscribe,
  let go — what to ask is progress/stream-requests'."
  []
  (let [{:keys [stream held opening]} @link
        said (progress/stream-requests
              {"followed" (into {} (for [[k {:keys [spec off]}] @followed :when (not off)] [k spec]))
               "held" held "stream" stream "opening" opening})]
    (swap! link assoc :held (get said "held") :opening (get said "opening"))
    (doseq [{:strs [route body]} (get said "requests")]
      (if (= route "follow") (open! body) (ask! route body)))))

(defn sync!
  "Follow each source a view drawn now follows, and let go of the rest: the stream is
  told what changed."
  []
  (let [figs ($$ js/document "[data-follow]")
        now  (set (keep #(dom/data % "follow") figs))]
    (doseq [key (keys @followed) :when (not (contains? now key))]
      (swap! followed dissoc key))
    (doseq [fig figs
            :let [key (dom/data fig "follow")]
            :when (and key (not (contains? @followed key)))]
      (swap! followed assoc key {:spec (spec fig)}))
    (reconcile!)
    ;; a view drawn again after its source came is drawn from what came; one whose
    ;; source was refused says so again
    (doseq [[key {:keys [last off]}] @followed]
      (when last (draw-from! key last))
      (when off (unfollowed! key off)))))

(defn leave!
  "Another address is about to be shown: what the drawing being left followed is let
  go of — the stream is kept, and told — and the next drawing follows what it shows (a
  page shown next follows nothing, and is not always drawn as a UI is, so `sync!` would
  not be asked: ticket:3534d2fb)."
  []
  (reset! followed {})
  (reconcile!))

(dom/on-leaving! ::follow leave!)
(client/on-draw! ::follow (fn [_] (sync!)))
