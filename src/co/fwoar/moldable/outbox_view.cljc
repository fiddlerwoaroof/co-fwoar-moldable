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
  `:says` and `:choices`, the drafts as a menu offers them — to whatever in the document
  is given them as a source ({:from <its :as> :relation …}): the document `outbox`, and
  the view that asks which draft (outbox-draft-chooser). So a view of the outbox is made
  of the components there are, and a port needs none of its own to draw it.

  The effects are a port's to carry to its core's outbox (its step \"redo\" or
  \"discard\"); a browser, which has no outbox, has no draft to name."
  (:require [co.fwoar.moldable.outbox :as outbox]
            [co.fwoar.moldable.ui :refer [behaviour-mark capability! extend-table! register!]]))

(capability! :outbox
  "(fn []) -> the device's outbox as it is held now (co.fwoar.moldable.outbox: {\"queue\" \"drafts\" …}), or nil where whoever draws holds none — a browser, whose writes are sent as they are made. It comes from whoever is drawing (`render`'s :outbox)."
  (fn [env] (fn [] (:outbox (:given env))))
  {:arrives? true})

(defn- choice
  "A draft as a menu offers it: its id, and a line that says which it is."
  [[id doc _about did]]
  [id (str doc " (" did ")")])

(register! :outbox
  {:kind :behaviour
   :doc "invisible: the changes this device made that the server has not answered for, and those it did not take, as data — :pending (the oldest first: the one being sent, the ones waiting), :drafts (each with what became of it, what it expected, what the server holds now and what the server said), :says (one line, where there is anything) and :choices (the drafts, as a menu offers them). Empty where whoever draws holds no outbox: a browser sends each change as it is made"
   :props {}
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
                        :rows (fn [{held :outbox} _ _] (mapv choice (outbox/drafts (held))))}}
   :pane (fn [_ _ _] {})
   :render (fn [_ _ _] (behaviour-mark "outbox"))})

(extend-table!
 {:effects
  {:outbox-redo    {:doc "send a draft again: one the server refused under the id it has, one that conflicted as a new change over what the server said it holds" :arity 1}
   :outbox-discard {:doc "let go of a draft: the change is not made" :arity 1}}
  :commands
  {:show-outbox {:doc "Show what this device has yet to send, and what was not made" :do [[:show-ui "outbox"]]}}})
