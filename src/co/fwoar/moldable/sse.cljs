(ns co.fwoar.moldable.sse
  "The browser's side of streamed updates (ticket:691155aa, facts#6a1b33aa): a stream of
  Server-Sent Events opened by POST and read as it comes, each frame taken off by the
  portable co.fwoar.moldable.stream/frames. The address is the caller's (built through
  the host: co.fwoar.moldable.dom/api, or the application's base), so nothing of an
  application's routes is here."
  (:require [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.stream :refer [frames]]))

(defn follow!
  "Open the stream at `url` (POST of `body`, a map sent as JSON) and give `on-event`
  each frame's value, as data, until it ends; then `on-end`. A malformed frame is
  passed over. -> {:abort (fn [])}, which ends it without `on-error`. opts: :on-end,
  :on-error (fn [message status]) — `status` the HTTP status where the server answered
  one that is not ok (a refusal), nil where the stream failed on the way (a connection
  lost, a host not reached), :busy? (true: the page is not done drawing until the
  stream ends — what a test waits for; a long job's stream is not)."
  [url body on-event {:keys [on-end on-error busy?]}]
  (let [ctrl    (js/AbortController.)
        decoder (js/TextDecoder.)
        read    (fn [^js res]
                  (when (or (not (.-ok res)) (nil? (.-body res)))
                    (throw (ex-info (str "server returned " (.-status res)) {:status (.-status res)})))
                  (let [reader (.getReader (.-body res))]
                    ((fn pump [buf]
                       (-> (.read reader)
                           (.then (fn [^js chunk]
                                    (if (.-done chunk)
                                      (when on-end (on-end))
                                      (let [[payloads more] (frames (str buf (.decode decoder (.-value chunk) #js {:stream true})))]
                                        (doseq [p payloads]
                                          (when-let [v (try (js->clj (js/JSON.parse p)) (catch :default _ nil))]
                                            (on-event v)))
                                        (pump more)))))))
                     "")))
        p       (-> (js/fetch url #js {:method "POST" :headers #js {"Content-Type" "application/json"}
                                       :body (js/JSON.stringify (clj->js (or body {}))) :signal (.-signal ctrl)})
                    (.then read)
                    (.catch (fn [e] (when-not (= "AbortError" (.-name e))
                                      (when on-error (on-error (ex-message e) (:status (ex-data e))))))))]
    (when busy? (client/busy! p))
    {:abort #(.abort ctrl)}))
