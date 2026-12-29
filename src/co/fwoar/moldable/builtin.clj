(ns co.fwoar.moldable.builtin
  "The screens and views the framework comes with — its *meta UI*: documents and
  composite components made of its own components, for looking at any graph and
  shaping an application from within.

    browse   the types there are, the objects of one, the attributes in use
    inspect  the inspector of many columns: an object through its views
    query    a Datalog query written and run
    facts    what the graph says of one object, to assert and retract
    schema   the graph's attributes
    import   data brought in from a file
    moldable the UIs themselves, as the graph has them: documents, views, components
    uis      the list of UIs (what /ui shows): each document in brief, the ways to a
             new one, the components and views with the examples of each
    layout   the ways a document is laid out, each used once
    outbox   what a device has changed and the server has not answered for, and the
             changes it did not take, kept as drafts to send again or discard
             (co.fwoar.moldable.outbox-view; in a browser nothing waits)
    designer the designer's frame, drawn in the browser around the working copy
             (internal: co.fwoar.moldable.designer draws it with the state it holds)

  and, as views of any object, object-facts and object-text; of a part of the UI,
  its card (document-card …) and the small views the list is made of
  (document-brief, component-props, component-examples); and, as the way a kind of
  value is edited (:edits), text-editor (prose: an attribute whose role is text) and
  object-chooser (another object: an attribute that holds one), files-chooser (files
  given to a command: the :files gadget) and kind-chooser (a kind of value some view
  edits: what an :acceptor asks for) and outbox-draft-chooser (a draft of the outbox's:
  which one); outbox-conflict and outbox-unmade, what a draft is shown as, and
  outbox-settle, the sheet two changes of one text are put together in; and object-moves, the moves an object may make
  from what it holds now (its attributes' :graph/moves), a button each, and move-values,
  the sheet a move that asks for a value asks in. An application
  gives them to its store (co.fwoar.moldable.store/configure!: :builtin,
  :builtin-components); one of its own by the same name takes a document's
  place, and a view of its own that presents the same type under the same title
  takes a view's."
  (:require [clojure.java.io :as io]
            ;; (the outbox's component, which the document `outbox` is made of)
            [co.fwoar.moldable.outbox-view]))

(defn- text [path] (some-> (io/resource (str "co/fwoar/moldable/app/ui/" path)) (slurp :encoding "UTF-8")))

(defn documents "The documents the framework comes with -> {name EDN-text}." []
  (into (sorted-map) (for [n ["browse" "describe" "inspect" "query" "facts" "schema" "import" "moldable" "uis" "layout" "outbox" "designer"]
                           :let [t (text (str n ".edn"))] :when t]
                       [n t])))

(defn guide
  "Where to begin and what one might make, for an application that is nothing yet
  but the framework: the document `guide` -> {\"guide\" EDN-text}. Not among
  `documents`: an application with pages of its own has its own way of saying
  such things."
  []
  (if-let [t (text "guide.edn")] {"guide" t} {}))

(defn components "The views the framework comes with -> {tag-name EDN-text}." []
  (into (sorted-map) (for [n ["object-facts" "object-text"
                              "document-brief" "component-props" "component-examples"
                              "document-card" "view-card" "component-card"
                              "command-card" "tx-card"
                              ;; what an object may do from where it stands: its attributes' moves
                              "object-moves" "move-values"
                              ;; how a kind of value is edited, wherever one is asked for
                              "text-editor" "object-chooser" "files-chooser" "kind-chooser"
                              "outbox-draft-chooser"
                              ;; a change the server did not take: shown, and settled with what it holds
                              "outbox-conflict" "outbox-unmade" "outbox-settle"]
                           :let [t (text (str "components/" n ".edn"))] :when t]
                       [n t])))
