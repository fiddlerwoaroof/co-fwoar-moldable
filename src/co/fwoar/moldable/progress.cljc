(ns co.fwoar.moldable.progress
  "What goes on in the background, as any UI shows it: a workflow and the sources
  that follow what is happening (ticket:4fd2ffc8, facts#4956b6f9).

  A **workflow** is data an application registers (`workflow!`): an ordered set
  of steps, each named, said in words, and either awaiting one action (`:awaits`,
  what it waits for, in words) or following by itself. How far one has come is
  what is known of its steps — rows of [step state], a source like any other — and
  `progress` settles the rest by the order: a step known done, skipped, failed or
  running is that; the first that is not is awaiting its action, or due where it
  follows by itself; the steps after it are pending (and after a failed or running
  step, pending too). The `:workflow` view draws it: a line a step, its state, and
  what an awaiting step waits for.

  A source **followed** (`:follow true` in a document's sources) is one whose rows
  change while the UI is shown, because something goes on in the background: the
  view that draws it says so (`follow-attrs`: data-follow, the query and its inputs
  as refs) and a port keeps it current — the browser's co.fwoar.moldable.follow asks
  the application's stream of it (POST <api>/follow) and draws the view's body again
  from each payload (`payload`, made where the graph is) by the drawer of its kind.
  A UI is known to show a background action by that and nothing else: it follows a
  source. What it shows of the action is then watched, not read, and is drawn again
  as the action goes on; what is read is never (co.fwoar.moldable.interact/underneath;
  facts#7ac442e1, facts#e90bbcd2)."
  (:require [clojure.set]
            [clojure.string :as str]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.ui :as ui :refer [esc register! rows-of]]
            [co.fwoar.moldable.views :as views]))

;; ------------------------------------------------------------------ workflows

(defonce ^{:private true :doc "The workflows registered: name -> {:doc :steps [{:step :label :awaits}]}."}
  workflows (atom {}))

(defn workflow!
  "Register the workflow `name` (a string or keyword): `:steps`, in order, each
  {:step <name> :label <words> :awaits <what it waits for, in words>} — a step with
  no :awaits follows by itself once the one before it is done — and `:doc`."
  [name {:keys [steps] :as wf}]
  (assert (and (sequential? steps) (every? #(and (string? (:step %)) (string? (:label %))) steps)))
  (swap! workflows assoc (clojure.core/name name) (update wf :steps vec))
  name)

(defn workflow "The workflow registered as `name`, or nil." [name]
  (get @workflows (when name (clojure.core/name name))))

(def states
  "What a step may be, as `progress` says it."
  #{"done" "skipped" "failed" "running" "awaiting" "due" "pending"})

(defn progress
  "How far a workflow has come, from what is known of its steps (`known`, rows of
  [step state]: done, skipped, failed or running) -> rows of [n step label state
  awaits], in its order. A step not known is settled by the order: the first is
  awaiting its action, or due where it follows by itself; the rest pending, as are
  all after a step failed or running."
  [{:keys [steps]} known]
  ;; (what is known of a step is the most it is known to have come to: done over
  ;; skipped over failed over running, where two rows say it differently)
  (let [rank {"done" 3 "skipped" 2 "failed" 1 "running" 0}
        said (reduce (fn [m [step state]]
                       (let [step (str step) state (str state)]
                         (if (and (contains? states state)
                                  (> (rank state -1) (rank (get m step) -1)))
                           (assoc m step state)
                           m)))
                     {} known)]
    (loop [[s & more] steps n 1 open? true out []]
      (if-not s
        out
        (let [k     (get said (:step s))
              state (cond (#{"done" "skipped"} k)     k
                          (and open? k)               k
                          (not open?)                 "pending"
                          (seq (str (:awaits s)))     "awaiting"
                          :else                       "due")]
          (recur more (inc n)
                 (and open? (contains? #{"done" "skipped"} state))
                 (conj out [n (:step s) (:label s) state (str (or (:awaits s) ""))])))))))

(defn steps-html
  "A workflow's steps as `progress` gives them: a line each, keyed by the step, its
  state a word and a class, an awaiting step with what it waits for."
  [rows]
  (if (empty? rows)
    "<p class=\"g-empty\">no steps</p>"
    (str "<ol class=\"ui-workflow\">"
         (apply str (for [[n step label state awaits] rows]
                      (str "<li class=\"ui-step ui-step-" (esc state) "\" data-key=\"" (esc step) "\" data-state=\"" (esc state) "\">"
                           "<span class=\"ui-step-n\">" (esc (str n)) "</span> "
                           "<span class=\"ui-step-label\">" (esc label) "</span> "
                           "<span class=\"ui-step-state\">" (esc state) "</span>"
                           (when (and (= "awaiting" state) (seq awaits))
                             (str " <span class=\"ui-step-awaits\">" (esc awaits) "</span>"))
                           "</li>")))
         "</ol>")))

(register! :workflow
  {:kind :view
   :doc "a workflow's steps in order — each done, skipped, failed, running, awaiting its action (and what it waits for), due (it follows by itself) or pending — from what its source knows of them (rows of [step state]). The steps are the workflow an application registered (:of); follow the source (:follow true) to see them change as the work goes on"
   :props (assoc ui/view-props
                 :of {:type :string :required true :doc "the workflow, by the name it was registered under"})
   :prepare (fn [_ {:keys [source title of]} _]
              (let [wf (workflow of)]
                (cond-> {"of" (str of)
                         "steps" (if wf
                                   (vec (for [[n step label state awaits] (progress wf (rows-of source))]
                                          {"n" n "step" step "label" label "state" state "awaits" awaits}))
                                   [])}
                  (nil? wf) (assoc "problem" (str "no workflow " of))
                  title     (assoc "title" title)
                  (:follow source) (assoc "follow" (:follow source)))))
   :html (fn [{:strs [steps problem]} ctx {:keys [source title of]} _]
           (ui/view-figure ctx source {:title title :attrs (str " data-of=\"" (esc (str of)) "\"")}
                           (fn [_]
                             (if problem
                               (str "<p class=\"g-err\">" (esc problem) "</p>")
                               (steps-html (for [{:strs [n step label state awaits]} steps] [n step label state awaits]))))))})

;; ------------------------------------------------------------------ following

(defn- input-of
  "An input as a stream is asked for it: a rule set by its name ({\"rules\" name}),
  anything else as itself."
  [x]
  (if (and (map? x) (contains? x "rules")) (g/rule-set (keyword (str (get x "rules")))) x))

(defn payload
  "What a followed source holds now, for the view `view` (its tag's name) that
  draws it -> {\"columns\" \"rows\" (data, as a port draws them) \"cells\" (HTML, as
  the framework's list and stat draw them)} and, for a table, \"html\": the body as
  the server draws one. `inputs` as `follow-attrs` gave them (refs, rule sets by
  name); `opts` {:types :headings} as a table's. Throws on a bad query."
  [snapshot q inputs view {:keys [types headings]}]
  (let [ins   (mapv input-of inputs)
        {:keys [columns rows]} (views/data-cells snapshot q ins types)
        cells (:rows (views/cells snapshot q ins types))]
    (cond-> {"columns" columns "rows" rows "cells" cells}
      (= "table" (str view))
      (assoc "html" (let [{:keys [html rows]} (views/render snapshot q ins "table" {:types types :headings headings})]
                      (if (zero? rows) "<p class=\"g-empty\">no results</p>" html))))))

(defn workflow-html
  "A followed workflow's body, from a payload's data rows ([step state] …)."
  [of rows]
  (if-let [wf (workflow of)]
    (steps-html (progress wf rows))
    (str "<p class=\"g-err\">no workflow " (esc (str of)) "</p>")))

(defn stat-html
  "A followed stat's body, from a payload's cells and its label."
  [cells label]
  (str "<div class=\"ui-stat\"><span class=\"ui-stat-value\">" (or (ffirst cells) "—") "</span>"
       (when (seq (str label)) (str "<span class=\"ui-stat-label\">" (esc label) "</span>"))
       "</div>"))

(defn list-html
  "A followed list's body (one that draws no item by a view), from a payload's cells."
  [cells]
  (if (empty? cells)
    "<p class=\"g-empty\">no results</p>"
    (str "<ul class=\"ui-list\">"
         (apply str (for [[head & more] cells]
                      (str "<li>" head (when (seq more) (str " <span class=\"ui-note\">" (str/join " · " more) "</span>")) "</li>")))
         "</ul>")))

;; ------------------------------------------------------------------ a port's pane, followed
;;
;; A native port draws a pane, not HTML: a view's pane that says "follow" (`ui/view-pane`,
;; the workflow's own) is kept current as the browser keeps its figure (co.fwoar.moldable.follow),
;; and the same views are: a table, a list, a stat, a workflow — those whose body is drawn
;; from the rows alone. What to ask for it and what each payload makes of the pane is
;; said here, once, for every port; a port opens the stream and draws the pane it is given.

(def ^:private followed-views #{"table" "list" "stat" "workflow"})

(defn- by-views?
  "Whether a pane draws its rows' objects by views of theirs (a table's :views, a list's
  :view): those are drawings the rows do not make, so the pane is not made again from
  them (nor is the browser's figure)."
  [{:strs [props rows items]}]
  (boolean (or (get props "views") (get props "view")
               (some #(and (map? %) (contains? % "view")) (concat (mapcat #(when (sequential? %) %) rows) items)))))

(defn- type-names [xs] (when (sequential? xs) (mapv #(when % (name %)) xs)))

(defn follow-request
  "What a port asks for a pane that follows its source -> {\"path\" \"body\"}: POSTed
  to the application (its <api>/follow), answered by Server-Sent Events, each a
  `payload` — or nil where the pane follows nothing, or is no view drawn from its rows
  alone (a page is never followed: nothing it draws says \"follow\")."
  [{:strs [tag props follow] :as pane}]
  (when (and (map? follow) (contains? followed-views tag) (not (by-views? pane)))
    (let [{:strs [q in]} follow
          types (case tag
                  "table" (type-names (get props "presents"))
                  "list"  (when-let [p (get props "presents")] [(name p)])
                  nil)
          heads (when (= "table" tag) (when (sequential? (get props "columns")) (mapv #(when % (str %)) (get props "columns"))))]
      {"path" "/api/follow"
       "body" (cond-> {"query" q "inputs" (vec in) "view" tag}
                types (assoc "types" types)
                heads (assoc "headings" heads))})))

(defn- chosen-again
  "Which of `rows` hold what the rows `was` held at `chosen` did: the objects every
  chosen row named (what its :chosen slot holds is one of them)."
  [was chosen rows]
  (let [names (fn [row] (set (keep #(when (map? %) [(get % "object") (boolean (get % "value"))]) row)))
        held  (some->> (seq (keep #(get was %) chosen)) (map names) (reduce clojure.set/intersection))]
    (if (empty? held)
      []
      (vec (keep-indexed (fn [i row] (when (some held (names row)) i)) rows)))))

(defn followed-pane
  "The pane `pane` made again from a payload of the source it follows (`payload`), as
  the server would have made it over the graph the payload was read from -> the pane,
  or nil where it is not made from rows (see `follow-request`) or the payload says
  what went wrong (\"error\": what is drawn stays)."
  [{:strs [tag props] :as pane} {:strs [rows error] :as payload}]
  (when (and (map? payload) (nil? error) (contains? payload "rows") (follow-request pane))
    (let [rows (vec rows)]
      (case tag
        ;; (its columns are its query's, as the pane has them: they do not change)
        "table" (cond-> (assoc (dissoc pane "error") "rows" rows)
                  (contains? pane "chosen") (assoc "chosen" (chosen-again (vec (get pane "rows")) (get pane "chosen") rows)))
        "list"  (let [{:strs [order items]} pane
                      limit (get props "limit")
                      step  (if (and (number? limit) (pos? limit)) (long limit) ui/view-rows)
                      ;; how many it shows stays as it was: its order says, or all it showed
                      n     (if order (get order "shown") (max step (count items)))
                      total (count rows)
                      more  (or (get order "more")
                                (when-let [slot (get props "shown")]
                                  (ui/gadget "push-button" :label "more" :activate ["set-slot" (name slot) (str ui/value-mark (+ n step))])))]
                  (cond-> (assoc (dissoc pane "error" "order")
                                 "items" (mapv (fn [[head & more]] (cond-> {"item" head} (seq more) (assoc "note" (vec more))))
                                               (take n rows)))
                    (> total n) (assoc "order" (cond-> {"shown" n "total" total} more (assoc "more" more)))))
        "stat"  (assoc (dissoc pane "error") "value" (ffirst rows))
        "workflow" (if-let [wf (workflow (get pane "of"))]
                     (assoc pane "steps" (vec (for [[n step label state awaits] (progress wf rows)]
                                                {"n" n "step" step "label" label "state" state "awaits" awaits})))
                     pane)
        nil))))

;; ------------------------------------------------------------------ one stream per client
;;
;; A client follows every source it shows on one stream of the application's
;; (co.fwoar.moldable.follow; facts#e0a96377, ticket:acf33e88): opened once (POST
;; <api>/follow, the sources it follows then in its body), kept, and changed by small
;; requests against it — <api>/follow/subscribe and /unsubscribe — as what is shown
;; changes; each event says the key of the source it is of, and the client hands it to
;; what follows that key. What to ask, and what an event is, is said here once for every
;; port (the browser's co.fwoar.moldable.follow, a native port's loop): a port sends the
;; requests and keeps the state it is given.

(defn stream-requests
  "What a client asks to make its stream carry what it follows -> {\"requests\" [{\"route\"
  \"body\"} …], \"held\" the keys the server carries after them, \"opening\"}. `said`:
  \"followed\" (key -> the source's body), \"held\" (the keys the server carries now),
  \"stream\" (its id, once it has said it; nil where there is none), \"opening\" (one is
  asked for and has not said its id yet). With no stream, one is opened with every
  source followed (none where nothing is followed); while one is opening nothing is
  asked; with one, what is followed and not carried is subscribed and what is carried
  and no longer followed is let go. A route is under the application's <api>/."
  [{:strs [followed held stream opening]}]
  (let [followed (or followed {})
        wanted   (set (keys followed))
        held     (set held)
        sources  (fn [ks] (vec (for [k (sort ks)] (assoc (get followed k) "key" k))))]
    (cond
      opening {"requests" [] "held" (vec (sort held)) "opening" true}
      (nil? stream)
      (if (empty? wanted)
        {"requests" [] "held" [] "opening" false}
        {"requests" [{"route" "follow" "body" {"sources" (sources wanted)}}]
         "held" (vec (sort wanted)) "opening" true})
      :else
      (let [add  (clojure.set/difference wanted held)
            gone (clojure.set/difference held wanted)]
        {"requests" (cond-> []
                      (seq add)  (conj {"route" "follow/subscribe" "body" {"stream" stream "sources" (sources add)}})
                      (seq gone) (conj {"route" "follow/unsubscribe" "body" {"stream" stream "keys" (vec (sort gone))}}))
         "held" (vec (sort wanted)) "opening" false}))))

(defn stream-event
  "An event of a client's stream -> {\"do\" \"opened\" \"stream\" id} (the stream says its
  id: what it carries may be changed now), {\"do\" \"route\" \"key\" k} (a payload of the
  source followed as `k`: hand it to what follows that), or {\"do\" \"keep\" \"why\"} (a
  keep-alive, an error of the stream's own, what is not one of these)."
  [ev]
  (cond
    (not (map? ev)) {"do" "keep" "why" "not an event"}
    (and (= "open" (get ev "type")) (string? (get ev "stream"))) {"do" "opened" "stream" (get ev "stream")}
    (string? (get ev "key")) {"do" "route" "key" (get ev "key")}
    (= "alive" (get ev "type")) {"do" "keep" "why" "alive"}
    :else {"do" "keep" "why" (or (get ev "message") (get ev "error") "not a source's")}))

(defn stream-refused
  "What a client does when a request against its stream (`route`) was answered `status`
  -> \"reopen\" (the stream is gone: open another, with all that is followed),
  \"unfollow\" (the server will not keep these sources: say so, and let them go), or
  \"again\" (it failed on the way, or the server could not answer: ask again later). A
  stream refused as it is opened is never \"reopen\": it is not there to be gone."
  [route status]
  (cond
    (and (= 410 status) (not= "follow" route)) "reopen"
    (contains? #{400 401 403 404 410} status) "unfollow"
    :else "again"))

(def ^{:doc "The first wait before a lost stream is opened again, in milliseconds."} reopen-base 1000)
(def ^{:doc "The longest wait before a lost stream is opened again, in milliseconds."} reopen-cap 30000)

(defn reopen-wait
  "How long to wait before the `attempt`th try (0, 1, …) at opening again a stream that
  was lost, in milliseconds: full jitter — a wait drawn evenly from [0, base·2^attempt),
  the bound capped at `reopen-cap`. `random` is (fn []) -> a number in [0, 1) (the
  platform's, or a test's). Every page a server had streams to loses them together
  when it restarts or the network goes; with a wait drawn from the whole of the bound
  they come back spread over it, not in waves at each doubling, and the bound still
  doubles, so a server that is down long is asked rarely (facts#8fc2b25f)."
  [attempt random]
  (let [bound (min reopen-cap (* reopen-base (reduce * 1 (repeat (min attempt 16) 2))))]
    (long (* bound (random)))))

(defn stream-lost
  "What a client does when its stream failed or ended -> {\"do\" \"unfollow\"} (the server
  refused it: say so beside its views, and ask no more), or {\"do\" \"again\" \"wait\" ms
  \"attempt\" n} (open it again after `wait`; `attempt` is what to give the next loss).
  `lost`: \"status\" (what the server answered as it was opened, where it answered one
  that is not ok; nil where it failed on the way — a connection lost, a host not
  reached — or where it ended), \"opened\" (it had said its id), \"ended\" (the server
  ended it, rather than its failing), \"attempt\" (the tries since a stream last
  opened; 0 where one has just been open). A refusal is what `stream-refused` says
  for opening it (400, 401, 403, 404, 410); any other status (a 5xx: the server could
  not answer now) and a failure on the way are tried again, as is a stream that ended
  before it opened; one the server ended once open is opened again at once."
  [{:strs [status opened ended attempt]} random]
  (let [attempt (or attempt 0)]
    (cond
      (and status (= "unfollow" (stream-refused "follow" status))) {"do" "unfollow"}
      (and ended opened) {"do" "again" "wait" 0 "attempt" 0}
      :else {"do" "again" "wait" (reopen-wait attempt random) "attempt" (inc attempt)})))
