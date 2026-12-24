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
  (:require [clojure.string :as str]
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
