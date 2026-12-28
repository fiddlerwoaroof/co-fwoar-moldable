;; see the docstring
(ns co.fwoar.moldable.outbox-view
  "The device's outbox as a UI reads it (co.fwoar.moldable.outbox): what waits to be sent
  and what the server did not take, as the data of an invisible component, and the two
  things a person does with a draft, as effects.

  Whoever draws holds the outbox and gives it to the drawing (`render`'s :outbox — a
  native port's core, from what its port keeps); the :outbox capability answers with it,
  and nil where there is none: a browser's writes are sent as they are made, so the
  server and the browser draw this with nothing waiting. What was drawn of it is kept
  only while whoever draws says it holds the same (:cap-version).

  The component draws nothing. It provides the outbox's rows — `:pending`, `:drafts`,
  `:says` and `:choices`, the drafts as a menu offers them; which drafts there is a text to
  settle of (`:conflicts`) and which not (`:unmade`); and, given one (its :draft), what a
  person needs to settle it — to whatever in the document is given them as a source ({:from
  <its :as> :relation …}): the document `outbox`, a draft's own views (outbox-conflict,
  outbox-unmade), the sheet it is settled in (outbox-settle) and the view that asks which
  draft (outbox-draft-chooser).

  `:differences` draws how one text differs from another, from rows that say so
  (co.fwoar.moldable.differing/differences): in the browser as text taken out and put in,
  and for a port as a document of the kind its Markdown is, so that one that draws struck
  and strong text draws it with nothing of its own.

  The effects are a port's to carry to its core's outbox (its step \"redo\" or
  \"discard\"); a browser, which has no outbox, has no draft to name."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.differing :as differing]
            [co.fwoar.moldable.outbox :as outbox]
            [co.fwoar.moldable.ui :refer [behaviour-mark capability! extend-table! register! rows-of slot-value]]
            [co.fwoar.moldable.views :refer [esc]]))

(capability! :outbox
  "(fn []) -> the device's outbox as it is held now (co.fwoar.moldable.outbox: {\"queue\" \"drafts\" …}), or nil where whoever draws holds none — a browser, whose writes are sent as they are made. It comes from whoever is drawing (`render`'s :outbox)."
  (fn [env] (fn [] (:outbox (:given env))))
  {:arrives? true})

(defn- choice
  "A draft as a menu offers it: its id, and a line that says which it is."
  [[id doc _about did]]
  [id (str doc " (" did ")")])

(defn- of-draft
  "The draft named, as the outbox keeps it, with what is known to settle it by
  (`outbox/reconciling`; nil where there is no text to settle) -> [draft settling]."
  [held id]
  (let [id (str (slot-value id))]
    (when-let [draft (first (filter #(= id (get % "id")) (get held "drafts")))]
      [draft (outbox/reconciling held draft)])))

(defn- quoted [s] (if (str/blank? s) "nothing" (str "“" (str/trim s) "”")))

(defn- how-they-meet
  "What is said of two changes of one text: whether they fit together."
  [{:strs [was mine theirs clashes]}]
  (cond
    (= mine theirs) "The server says the same as yours already."
    (nil? was)      "What both began from is not known here, so the two cannot be put together: the editor begins with yours."
    (= was theirs)  "The server holds what you began from again: yours can be sent as it is."
    (empty? clashes) "Both changes fit together."
    :else (str "You both changed the same words: "
               (str/join "; " (for [[m t] (take 3 clashes)] (str (quoted m) " here, " (quoted t) " on the server")))
               (when (> (count clashes) 3) (str "; and " (- (count clashes) 3) " more"))
               ". Put together, yours stand there until you change them.")))

(defn- about-draft
  "A relation about the draft named by :draft: `f` of [draft settling held]; no row where
  there is no such draft."
  [doc columns f]
  {:doc doc :columns columns
   :rows (fn [{held :outbox} {:keys [draft]} _]
           (let [held (held), [d settling] (of-draft held draft)]
             (if d (vec (f d settling held)) [])))})

(defn- which
  "The drafts with a text to settle, or those without -> [[id] …]."
  [settled? held]
  (vec (for [d (get held "drafts") :when (= settled? (some? (outbox/reconciling held d)))] [(get d "id")])))

(register! :outbox
  {:kind :behaviour
   :doc "invisible: the changes this device made that the server has not answered for, and those it did not take, as data — :pending (the oldest first: the one being sent, the ones waiting), :drafts (each with what became of it, what it expected, what the server holds now and what the server said), :says (one line, where there is anything) and :choices (the drafts, as a menu offers them); :conflicts and :unmade (the drafts there is a text to settle of, and the others); and of the one :draft names, what it does, what became of it, how it and what the server holds differ from what both began from, and the two put together. Empty where whoever draws holds no outbox: a browser sends each change as it is made"
   :props {:draft {:type :string :doc "one of the drafts, by its id: whose :what :told :yours :theirs :meet and :together are given"}}
   :needs #{:outbox}
   ;; (a write's id names it to the outbox and says nothing to a person: it is the
   ;; menu's value, :choices, and no column of what is listed)
   :provides {:pending {:doc "the changes waiting to be sent, the oldest first" :columns ["change" "of" "state"]
                        :rows (fn [{held :outbox} _ _] (mapv (comp vec rest) (outbox/waiting (held))))}
              :drafts  {:doc "the changes the server did not take, kept until made again or let go of"
                        :columns ["change" "of" "outcome" "expected" "the server holds" "the server said"]
                        :rows (fn [{held :outbox} _ _] (mapv (comp vec rest) (outbox/drafts (held))))}
              :says    {:doc "one line saying how many wait and how many are drafts; no row where nothing does" :columns ["text"]
                        :rows (fn [{held :outbox} _ _] (if-let [s (outbox/says (held))] [[s]] []))}
              :choices {:doc "the drafts as a menu offers them: the draft, and a line saying which it is" :columns ["draft" "text"]
                        :rows (fn [{held :outbox} _ _] (mapv choice (outbox/drafts (held))))}
              :conflicts {:doc "the drafts there is a text to settle of: yours and the server's, each changed from one" :columns ["draft"]
                          :rows (fn [{held :outbox} _ _] (which true (held)))}
              :unmade    {:doc "the other drafts: a refusal, or a change of what is no text" :columns ["draft"]
                          :rows (fn [{held :outbox} _ _] (which false (held)))}
              :what   (about-draft "what the draft does" ["text"] (fn [d _ _] [[(str (get-in d ["write" "doc"]))]]))
              :told   (about-draft "what became of it, and what it expected and the server holds where that is known" ["text"]
                                   (fn [d _ _]
                                     (let [[_ _ _ did expected holds said] (first (outbox/drafts {"drafts" [d]}))]
                                       (cond-> [[(str "Not made: " did ".")]]
                                         (seq expected) (conj [(str "It was made from " expected ".")])
                                         (seq holds)    (conj [(str "The server holds " holds ".")])
                                         (seq said)     (conj [said])))))
              :yours  (about-draft "how what the draft says differs from what it was made from (or, where that is not known, from what the server holds)"
                                   ["line" "kind" "text"]
                                   (fn [_ {:strs [was mine theirs]} _] (when mine (differing/differences (or was theirs) mine))))
              :theirs (about-draft "how what the server holds differs from what the draft was made from: none where that is not known"
                                   ["line" "kind" "text"]
                                   (fn [_ {:strs [was theirs]} _] (when was (differing/differences was theirs))))
              :meet   (about-draft "whether the two changes fit together, and where they do not" ["text"]
                                   (fn [_ settling _] (when settling [[(how-they-meet settling)]])))
              :together (about-draft "the two changes put together: what settling begins from" ["text"]
                                     (fn [_ {:strs [text]} _] (when text [[text]])))}
   :pane (fn [_ _ _] {})
   :render (fn [_ _ _] (behaviour-mark "outbox"))})

;; ----------------------------------------------------- how one text differs from another

(defn- shown-lines
  "The rows of a difference by their lines: [[[kind text] ...] ...]."
  [source]
  (mapv (fn [line] (mapv (comp vec rest) line)) (partition-by first (rows-of source))))

(defn- read-out
  "The lines of a difference as a reader who does not see them hears it: what was taken
  out and what was put in, in order."
  [ls]
  (str/join "; " (for [[kind text] (apply concat ls) :when (#{"removed" "added"} kind)]
                   (str kind " " (quoted text)))))

(register! :differences
  {:kind :view
   :doc "how one text differs from another: what was taken out struck, what was put in strong, and the lines between that did not change (those far from any change left out, and said to be)"
   :props {:source {:type :source :required true :doc "the difference, a row for each run of text: the line it is on, its kind (\"same\", \"removed\", \"added\", or \"skipped\", which says what is left out) and the text"}
           :label  {:type :string :doc "whose change it is"}
           :empty  {:type :string :doc "what to say where nothing differs (default: No difference.)"}}
   :render (fn [_ {:keys [source label] nothing :empty} _]
             (let [ls (shown-lines source)]
               (str "<div class=\"ui-differences\" role=\"group\"" (when label (str " aria-label=\"" (esc label) "\"")) ">"
                    (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                    (if (empty? ls)
                      (str "<p class=\"g-empty\">" (esc (or nothing "No difference.")) "</p>")
                      (apply str (for [line ls]
                                   (str (if (= "skipped" (ffirst line)) "<p class=\"ui-skipped\">" "<p>")
                                        (apply str (for [[kind text] line]
                                                     (case kind
                                                       "removed" (str "<del>" (esc text) "</del>")
                                                       "added"   (str "<ins>" (esc text) "</ins>")
                                                       (esc text))))
                                        "</p>"))))
                    "</div>")))
   :pane (fn [_ {:keys [source label] nothing :empty} _]
           (let [ls (shown-lines source)]
             (cond-> (if (empty? ls)
                       {"empty" (or nothing "No difference.")}
                       {"doc" (into ["doc" {}]
                                    (for [line ls]
                                      (into ["p" {}]
                                            (for [[kind text] line]
                                              (case kind
                                                "removed" ["del" {} text]
                                                "added"   ["strong" {} text]
                                                "skipped" ["em" {} (str "… " text)]
                                                text)))))})
               (seq ls) (assoc "said" (read-out ls))
               label    (assoc "label" label))))})

(extend-table!
 {:effects
  {:outbox-redo    {:doc "send a draft again: one the server refused under the id it has, one that conflicted as a new change over what the server said it holds" :arity 1}
   :outbox-settle  {:doc "send a draft that conflicted, saying the text given: made of the draft's and what the server holds" :arity 2}
   :outbox-discard {:doc "let go of a draft: the change is not made" :arity 1}}
  :commands
  {:show-outbox {:doc "Show what this device has yet to send, and what was not made" :do [[:show-ui "outbox"]]}}})
