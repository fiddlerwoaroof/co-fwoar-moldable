(ns co.fwoar.moldable.stream
  "Streamed updates as Server-Sent Events: what a page that follows a job (its steps, a
  run's events, a rebuild's end) reads instead of asking again and again (facts#6a1b33aa,
  ticket:691155aa). A server writes `data:` frames, each one JSON value, a blank line
  after each; over HTTPS and over Iroh alike, for the port reads the body as it comes.

  `frames` takes the whole frames off the front of what has come and leaves the rest for
  more: portable, for every port reads its streams with it. Opening a stream is each
  platform's: the browser's is co.fwoar.moldable.sse/follow! (facts#0c3716df: portable
  code does not branch on the platform).

  No regular expressions: a frame is found by plain string search, which reads the same
  on the JVM and in JavaScript."
  (:require [clojure.string :as str]))

(defn- lines
  "`s` cut at each newline."
  [s]
  (loop [s s out []]
    (if-let [i (str/index-of s "\n")]
      (recur (subs s (inc i)) (conj out (subs s 0 i)))
      (conj out s))))

(defn- data-of
  "The `data:` payload of one frame's text (its lines joined, as the specification says
  for a frame of several data lines), or nil where it has none."
  [frame]
  (let [data (for [line (lines frame)
                    :when (str/starts-with? line "data:")]
                (let [v (subs line 5)] (if (str/starts-with? v " ") (subs v 1) v)))]
    (when (seq data) (str/join "\n" data))))

(defn frames
  "The whole frames at the front of `buf` -> [payloads rest]: each payload the text of a
  frame's data (nil frames — a comment, a keep-alive — are left out), `rest` what is
  left, waiting for more. A frame ends at a blank line; a `\\r\\n` is read as `\\n`."
  [buf]
  (loop [buf (str/replace (str buf) "\r\n" "\n") out []]
    (let [i (str/index-of buf "\n\n")]
      (if (nil? i)
        [out buf]
        (recur (subs buf (+ i 2)) (if-let [d (data-of (subs buf 0 i))] (conj out d) out))))))
