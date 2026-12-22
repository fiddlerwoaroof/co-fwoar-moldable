(ns co.fwoar.moldable.layout
  "Semantic layout combinators: a document says what its parts are *for*, and
  each port lays them out as its platform does (facts#dc1408f0). None takes a
  length, a ratio or a column count: the browser's arrangement is the
  stylesheet's (container queries on the combinator's own box), a native
  port's its own (Panes.swift), and what a part is — a table, a list, a stat —
  decides how much room it is given, not the document.

    :actions        what can be done here: a group of commands, the one it is
                    for marked :primary on its button
    :summary        figures about one object (stats, values): read at a glance,
                    a figure each, without the chrome a view has
    :together       related parts read together: side by side where there is
                    room, one after another where there is not
    :list-detail  a collection, and what is chosen from it: the second shows
                    what the first picks — columns where there is room, the next
                    level of a port's navigation where there is not
    :form           values asked for together, one after another, and what is
                    done with them

  A row (:row) is still there for what none of them says; a document reaches
  for it last."
  (:require [co.fwoar.moldable.ui :refer [esc register!]]))

(defn- parts
  "Each child drawn in a part of the combinator `kind` (its class `ui-<kind>-part`)."
  [draw kind children]
  (apply str (map #(str "<div class=\"ui-part ui-" kind "-part\">" (draw %) "</div>") children)))

(register! :actions
  {:kind :container
   :doc "what can be done here: a group of commands (buttons, and anything that runs one), each as wide as its label and wrapping where the box is narrow; the one the group is for says :primary on its button. A port draws it as its platform draws a group of actions"
   :props {:label {:type :string :doc "what the group is, for a reader who cannot see it (default: Actions)"}}
   :render (fn [{:keys [draw]} {:keys [label]} children]
             (str "<div class=\"ui-actions\" role=\"group\" aria-label=\"" (esc (or label "Actions")) "\">"
                  (apply str (map draw children))
                  "</div>"))
   :pane (fn [_ {:keys [label]} _] (cond-> {} label (assoc "label" (str label))))})

(register! :summary
  {:kind :container
   :doc "figures about one object — stats, values — read at a glance: each its figure and what it counts, side by side as many as there is room for, without the heading and query line a view has"
   :props {:label {:type :string :doc "what the figures are of, for a reader who cannot see them (default: Summary)"}}
   :render (fn [{:keys [draw]} {:keys [label]} children]
             (str "<div class=\"ui-summary\" role=\"group\" aria-label=\"" (esc (or label "Summary")) "\">"
                  (parts draw "summary" children)
                  "</div>"))
   :pane (fn [_ {:keys [label]} _] (cond-> {} label (assoc "label" (str label))))})

(register! :together
  {:kind :container
   :doc "related parts read together: side by side where there is room, one after another where there is not. How wide each is is the port's to say, from what it is (a table or a tree is given more than a list or a stat), never the document's"
   :render (fn [{:keys [draw]} _ children]
             (str "<div class=\"ui-together\">" (parts draw "together" children) "</div>"))
   :pane (fn [_ _ _] {})})

(register! :list-detail
  {:kind :container
   :doc "a collection and what is chosen from it: its first child is what to choose from (a table, a list, a stack of them), the rest show what is chosen (an inspector, a view of the slot the first fills). Beside each other where there is room, the collection first, as columns; where there is not, as a port's own navigation would: the browser one above the other, a port whose navigation has levels the collection alone, what is chosen pushed as the next level (and put away again on going back)"
   :render (fn [{:keys [draw]} _ [collection & detail]]
             (str "<div class=\"ui-list-detail\">"
                  "<div class=\"ui-part ui-collection\">" (when collection (draw collection)) "</div>"
                  "<div class=\"ui-part ui-detail\">" (apply str (map draw detail)) "</div>"
                  "</div>"))
   :pane (fn [_ _ _] {})})

(register! :form
  {:kind :container
   :doc "values asked for together — choosers, fields, acceptors — one after another, each with what it is, and the buttons that do something with them last: a port draws it as its platform draws a form"
   :props {:label {:type :string :doc "what is asked, for a reader who cannot see it"}}
   :render (fn [{:keys [draw]} {:keys [label]} children]
             (str "<div class=\"ui-form\" role=\"group\""
                  (when label (str " aria-label=\"" (esc label) "\"")) ">"
                  (parts draw "form" children)
                  "</div>"))
   :pane (fn [_ {:keys [label]} _] (cond-> {} label (assoc "label" (str label))))})

