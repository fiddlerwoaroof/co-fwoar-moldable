(ns co.fwoar.moldable.sse
  "The server's side of streamed updates (the browser's is sse.cljs): a response that
  streams Server-Sent Events, a `data:` frame of one JSON value each. It is a response
  map like any other, its body written as a stream — `:co.fwoar.moldable/stream`, a
  function of an OutputStream, as the Iroh transport writes one — so a handler that
  makes one stays a function of a request to a response, whatever server runs it.
  `http-kit` is how one is served over http-kit's channel (co.fwoar.moldable.run)."
  (:require [clojure.data.json :as json]
            [org.httpkit.server :as http])
  (:import (java.io IOException OutputStream)
           (java.util Arrays)))

(def headers
  "What a stream of events is sent with."
  {"Content-Type" "text/event-stream; charset=utf-8" "Cache-Control" "no-store" "X-Accel-Buffering" "no"})

(defn response
  "A response that streams Server-Sent Events: `produce` (fn [frame!]) is given the
  function that sends one event (a map) as a `data:` frame, and the stream ends when
  it returns. A reader gone is a throw out of frame! (the stream ends); anything else
  `produce` throws is sent as {\"type\" \"error\" \"message\" …}. `produce` runs with
  the bindings in force where the response was made."
  [produce]
  (let [produce (bound-fn* produce)]
    {:status 200 :headers headers
     :co.fwoar.moldable/stream
     (fn [^OutputStream out]
       (let [frame! (fn [ev]
                      (try (.write out (.getBytes (str "data: " (json/write-str ev) "\n\n") "UTF-8"))
                           (.flush out)
                           (catch IOException _ (throw (ex-info "client went away" {::gone true})))))]
         (try (produce frame!)
              (catch Exception exc
                (when-not (::gone (ex-data exc))
                  (try (frame! {"type" "error" "message" (or (ex-message exc) (str exc))}) (catch Exception _ nil)))))))}))

(defn- channel-out
  "An OutputStream onto http-kit's channel `ch`: what is written is sent at once, and
  a channel closed is an IOException."
  ^OutputStream [ch]
  (let [send (fn [^bytes bs] (when-not (http/send! ch bs false) (throw (IOException. "client went away"))))]
    (proxy [OutputStream] []
      (write
        ([b] (if (bytes? b) (send b) (send (byte-array [(unchecked-byte b)]))))
        ([b off len] (send (Arrays/copyOfRange ^bytes b (int off) (int (+ off len))))))
      (flush []))))

(defn http-kit
  "`handler` served over http-kit: a response that streams (`:co.fwoar.moldable/stream`)
  is written to the request's channel as it is made, and the channel closed when it
  ends; any other is as it was."
  [handler]
  (fn [request]
    (let [resp (handler request)]
      (if-let [stream (and (map? resp) (:async-channel request) (:co.fwoar.moldable/stream resp))]
        (http/as-channel
         request
         {:on-open (fn [ch]
                     (http/send! ch (select-keys resp [:status :headers]) false)
                     (future
                       (try (stream (channel-out ch))
                            (finally (http/close ch)))))})
        resp))))
