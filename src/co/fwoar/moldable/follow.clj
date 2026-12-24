(ns co.fwoar.moldable.follow
  "The server's side of a followed source (co.fwoar.moldable.progress; the browser's is
  follow.cljs): what POST <api>/follow answers, in any application that serves one —
  the framework's own (co.fwoar.moldable.app) and any other (the wiki's server). The
  source asked for is read again every second over the graph as the request may read
  it, and what it holds is sent when that changes (`progress/payload`'s: the rows, the
  cells, a table's body), with a keep-alive now and then so that a reader gone is
  noticed. What changes the graph is the application's: `follow!` only reads it again,
  and an application that has signals of its own for what changed outside it (another
  process's writes) says so by `:notice`, asked before each reading."
  (:require [co.fwoar.moldable.progress :as progress]
            [co.fwoar.moldable.sse :as sse]))

(def timing
  "How often a followed source is asked again (:every), how long a stream of one is
  kept before it ends — the browser asks for it again — (:for), and how long a stream
  may be quiet before a keep-alive is sent (:alive), in milliseconds."
  {:every 1000 :for (* 60 60 1000) :alive 15000})

(defn asked
  "What a request to follow asks (its JSON body: {query, inputs, view, types?,
  headings?}) -> [query inputs view opts], as `progress/payload` takes them."
  [{:strs [query inputs view types headings]}]
  [(str query)
   (if (sequential? inputs) (vec inputs) [])
   (str view)
   {:types (when (sequential? types) (vec types)) :headings (when (sequential? headings) (vec headings))}])

(defn now
  "What the source `body` asks for holds over `snapshot` -> a payload, or
  {\"error\" message} where its query fails."
  [snapshot body]
  (let [[q ins view opts] (asked body)]
    (try (progress/payload snapshot q ins view opts)
         (catch Exception exc {"error" (or (ex-message exc) (str exc))}))))

(defn- one!
  "Follow the one source `body` asks for: see `follow!`."
  [snapshot-of body frame! {:keys [every alive notice] for* :for}]
  (loop [last ::none waited 0 quiet 0]
    (when notice (notice))
    (let [p (try (now (snapshot-of) body)
                 (catch Exception exc {"error" (or (ex-message exc) (str exc))}))
          changed? (not= p last)]
      (cond changed?         (frame! p)
            (>= quiet alive) (frame! {"type" "alive"}))
      (when (< waited for*)
        (Thread/sleep (long every))
        (recur p (+ waited every) (if (or changed? (>= quiet alive)) 0 (+ quiet every)))))))

(defn- several!
  "Follow every source of `sources` (each a body as `asked` reads one, and its
  \"key\") on one stream: the graph read once a turn, and each source whose payload
  changed sent with its key — so a page follows all it shows on one connection, and
  a browser's few to a host are not all held by its streams (ticket:33e6c7ef)."
  [snapshot-of sources frame! {:keys [every alive notice] for* :for}]
  (let [sources (vec (filter #(and (map? %) (contains? % "key")) sources))]
    (loop [last {} waited 0 quiet 0]
      (when notice (notice))
      (let [snap (try (snapshot-of) (catch Exception exc exc))
            now* (into {} (for [src sources]
                            [(get src "key")
                             (if (instance? Exception snap)
                               {"error" (or (ex-message snap) (str snap))}
                               (now snap src))]))
            changed (filter (fn [[k p]] (not= p (get last k ::none))) now*)]
        (doseq [[k p] (sort-by (comp str key) changed)] (frame! (assoc p "key" k)))
        (when (and (empty? changed) (>= quiet alive)) (frame! {"type" "alive"}))
        (when (< waited for*)
          (Thread/sleep (long every))
          (recur now* (+ waited every) (if (or (seq changed) (>= quiet alive)) 0 (+ quiet every))))))))

(defn follow!
  "Follow the source `body` asks for, sending each change by `frame!` until `:for`
  has gone by: `snapshot-of` (fn []) is the graph as the request may read it now,
  asked again every `:every` (`timing`'s, unless opts say otherwise); `:notice`
  (fn []) is asked before each reading. A body of {\"sources\" [body-with-\"key\" …]}
  follows them all on the one stream, each payload sent with its \"key\"."
  [snapshot-of body frame! opts]
  (let [opts (merge timing opts)]
    (if (sequential? (get body "sources"))
      (several! snapshot-of (get body "sources") frame! opts)
      (one! snapshot-of body frame! opts))))

(defn response
  "POST <api>/follow answered: the stream of the source `body` asks for, as
  Server-Sent Events (co.fwoar.moldable.sse/response) — see `follow!`."
  [snapshot-of body opts]
  (sse/response (fn [frame!] (follow! snapshot-of body frame! opts))))
