;; (the engine and the basic components of what was wiki.ui)
(ns co.fwoar.moldable.ui
  "Moldable UIs: a UI is one EDN document — named Datalog queries (its data
  sources), a tree of components laid over them, and the commands that act on
  what they show — and this namespace reads, checks and draws it.

      {:ui/title   \"Works by author\"
       :ui/state   {:author nil}
       :ui/sources {:authors {:query [:find ?a (count ?w) :where [?w :work/author ?a]]}
                    :works   {:query  [:find ?w ?year :in $ ?a
                                       :where [?w :work/author ?a] [?w :work/year ?year]]
                              :inputs [[:state :author]]}}
       :ui/commands    {:show {:doc \"Show this author's works\"
                               :args [[:author :person]]
                               :do   [[:set :author :author]]}}
       :ui/translators [{:from :person :gesture :select :command [:show :object]}]
       :ui/layout  [:row {:ratio [1 2]}
                    [:table {:source :authors}]
                    [:timeline {:source :works}]]}

  A layout node is `[tag props? child ...]`, hiccup-style. A document is data
  only: a query runs under the same limits as any other
  (co.fwoar.moldable.graph/*granted*), and nothing in a document is evaluated.

  **Components** are added, never built in, in two ways (as Delphi has
  installed components and frames):

  - a **code component** registers itself with `register!`: a tag, its published
    props, and a function that draws it. The ones below are registered the same
    way, so a new one is a new namespace that requires this one.
  - a **composite component** is data: `{:doc :props :sources :layout}` (a view
    of a kind of object adds `:presents` a type and, optionally, `:when` it
    applies: a query on the object), in a
    document's `:ui/components` or in a library handed to `render` (the server's
    is ui/components/<tag>.edn). Its layout is made of other components; inside
    it `[:prop :name]` stands for the value an instance gives that published
    prop, and a `[:children]` node for the instance's children. Its sources are
    its own (one copy per instance), so an instance's props can feed their
    `:inputs`.

  **Interaction** is CLIM's. Everything a view draws that stands for something
  is a *presentation*: its element carries a presentation type (data-pt) and the
  object (data-pobj; co.fwoar.moldable.views/presentation-type). Components wire no events. A
  *command* is a named operation with typed arguments whose body is a list of
  effects, as data; a *translator* says that a gesture on a presentation of one
  type, in a context wanting another, is a command (or a value of the wanted
  type). Both live in a *command table*: the document's, over `global-table`.
  `:ui/state` is the frame's slots: commands set them, sources read them
  (`[:state :slot]` among their `:inputs`), and the viewer's one listener
  (viewer/ui.js) runs the applicability test and redraws what changed.
  `:ui/slots` says what a slot holds — `{:ticket {:type :ticket}}`, a
  presentation type: a type of the graph or one of the document's `:ui/types`
  — so that what is offered for the slot (the views an `:object-view` on it
  may name, in the designer) is what fits it. A slot it does not name holds
  anything.

  An *object* is an entity. A slot set from a presentation holds its ref; when a
  query takes it as an input — a source fed from the state, a translator's
  `:when` or `:value` — it is bound to the entity itself (`?a` above), not to
  the ref's text.

  `vocabulary` lists the components as plain data: a designer's palette and
  inspector, and what a model drafting a UI is told it may use.

  Drawing is a pure function of (document, library, state, graph snapshot), so
  anything holding those — the server, and eventually the share edge mirror with
  a share's cut-down snapshot — draws the same UI. Portable for that reason: what
  only one platform can do is asked of co.fwoar.moldable.platform."
  (:require [clojure.edn :as edn]
            [co.fwoar.moldable.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [co.fwoar.markdown :as md]
            [co.fwoar.markdown.gfm :as gfm]
            [co.fwoar.moldable.markdown-data :as markdown-data]
            [co.fwoar.moldable.markdown-presentations :as markdown-presentations]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.routes :as routes]
            [co.fwoar.moldable.command-views :as command-views]
            [co.fwoar.moldable.toolbar :as toolbar]
            [co.fwoar.moldable.views :as views]))

;; ------------------------------------------------------------------- registry

(defonce ^{:doc "The code components: tag -> {:kind :doc :props :render}."} registry (atom {}))

(defonce ^{:doc "What a component may declare it needs: need -> {:doc :make} (see `capability!`)."}
  capabilities (atom {}))

(defn capability!
  "Add something a component may declare it needs beyond its props (`:needs`),
  and is then granted in its context under the same key. `make` is (fn [env]) ->
  what the component gets (usually a function), made from the drawing's
  environment: {:snapshot :doc :library :state :design? :regions :once} and
  :given — whatever else whoever is drawing passed to `render` (:text, :listing,
  :search, :models …) — so what a capability reads, it reads under the authority of the
  one drawing. The framework has :place and :inspect; an application adds its
  own (a page drawn, a search) before the components that need them.

  `opts`: `:arrives?` true of a capability whose answers come to whoever draws
  over time (a browser fetches them, and draws again): what a component that
  needs it drew is kept only by a drawing that says which answers it holds
  (`render`'s :cap-version), or how they are versioned (:versioned, `noting-reads`),
  as for the gated needs of `cache-key`."
  ([need doc make] (capability! need doc make nil))
  ([need doc make opts]
  {:pre [(keyword? need) (string? doc) (ifn? make)]}
  (swap! capabilities assoc need (cond-> {:doc doc :make make} (:arrives? opts) (assoc :arrives? true)))
  need))

(def prop-types
  "What a published prop may hold: :string, :number, :numbers (a vector of positive
  numbers), :source (a keyword naming a data source), :slot (a keyword naming a
  slot of :ui/state), :command (`[name arg ...]`, a command of the table),
  :object (an entity: a node's ref, or `[:state slot]` for the one a slot holds —
  bound as the entity where a composite's sources take it as an input), :type (a
  presentation type: a keyword), :types (one per column: a vector of keywords
  and nils), :length (a CSS length: a number and one of the units of
  `length-units`, \"56rem\"), :value (anything)."
  #{:string :number :numbers :source :slot :command :object :type :types :length :value})

(def common-props
  "The props every component takes, code and composite alike, beside its own:
  what a stylesheet, a script or an address finds it by. They go on the
  component's *main* element — the one that is the component (a table's <table>,
  a view's panel), which need not be the outermost: a component says which with
  `:main` (see `register!`) — and a pane carries them in its props for a port. A
  composite's go to the root of what it is made of."
  {:id    {:type :string :common true :doc "its id: one a document gives only once (what a fragment of the address, a label or a script finds it by)"}
   :class {:type :string :common true :doc "classes added to its own: what a stylesheet finds it by"}})

(defn props-of
  "A code component's published props: its own, and the ones every component has."
  [tag]
  (merge common-props (:props (@registry tag))))

(def component-kinds
  "The kinds of code component: :island marks an intentional HTML-only component
  that has no native pane representation."
  #{:container :text :view :control :island :behaviour})

(defn register!
  "Add (or replace) a code component.
    :kind    :container (takes child nodes), :text (takes strings), :view (draws
             a data source, named by its required :source prop), :control (a
             gadget: no children), :island (explicitly HTML-only: drawn as an
             island on native ports) or :behaviour (invisible: it draws nothing a
             reader sees, and turns something on for the UI it is placed in — as
             a Delphi form's non-visual components do. What it turns on is an
             enhancement a script adds to what was drawn; the component only
             leaves the mark that asks for it. A designer shows it as a badge.)
    :doc     one line, for the palette
    :props   published props: name -> {:type (see prop-types) :doc [:required true]};
             every component also takes `common-props` (:id, :class)
    :main    optional: which element of what it draws is the component itself, where
             that is not the first: a tag (\"table\") or a class (\".ui-panel\"). The
             first such element takes the node's :id and :class (the first element
             of all where there is none)
    :needs   capabilities it must be granted beyond its props (see `needs`)
    :prepare optional: (fn [ctx props children]) -> a map, the single model for
             both `panes` (emitted directly) and `:html`
    :html    optional (required with :prepare): (fn [data ctx props children]) -> HTML
    :render  (fn [ctx props children]) -> HTML (derived from :prepare + :html when
             those are given)
    :pane    optional: (fn [ctx props children]) -> a map, what its abstract pane
             carries for a port that draws it natively (see `panes`), from the same
             handles: a source's data through `data-cells`, a slot's object through
             its :presentation. A container's children and a text component's
             strings are put in for it. Every non-behaviour component must define
             :prepare or :pane unless marked :kind :island.
    :browser optional: true where it is a part of a browser tool — drawn only where
             the browser's script for it runs (the designer's frame, whose parts
             follow what the designer publishes). A document that places one is
             the browser's alone (`browser-only?`): no native port is given it.

  A component is built on capabilities: it can use what it is handed, and it is
  handed nothing ambient. `props` are the node's, except that a prop of type
  :source is a *source handle* (read it with `render-view`, `cells`, `entities`,
  or frame a view with `view-figure`) and a prop of type :slot is a *slot
  handle* ({:name :value :present}). `ctx` is {:tag, :draw (a child node ->
  HTML)} plus one entry per declared need. There is no graph, document or state
  in either: a component cannot start a query, read a source it was not given,
  or see a slot it was not pointed at.

  A component may also be a **data source**: `:provides` is relation -> {:doc
  :columns [name ...] :rows (fn [ctx props children]) -> [[value ...] ...]}, what it knows
  as rows — a Markdown block's headings, its notes. A node of the layout is
  named with `:as`, and a source of the document is then `{:from <name>
  :relation <relation>}`: any component given that source reads the rows as it
  would a query's. `:rows` gets what `render` gets (the capabilities declared,
  the props handed) and so can say only what the component could draw. A
  relation that is `:live true` has its rows made in the browser, by the script
  the component asks for (a behaviour): where the UI is drawn it is empty, and a
  component that follows it draws the hook the script fills (see `live-name`)."
  [tag {:keys [kind props provides prepare html] :as spec}]
  (let [spec (if (and (ifn? prepare) (ifn? html))
               (assoc spec
                      :pane   (or (:pane spec) prepare)
                      :render (or (:render spec)
                                  (fn [ctx props children]
                                    (html (prepare ctx props children) ctx props children))))
               spec)]
    (assert (and (keyword? tag)
                 (component-kinds kind)
                 (= (some? prepare) (some? html))
                 (ifn? (:render spec))
                 (or (nil? (:main spec)) (string? (:main spec)))
                 (every? (comp prop-types :type val) props)
                 (every? #(contains? @capabilities %) (:needs spec))
                 (every? (fn [[rel {:keys [columns rows]}]] (and (keyword? rel) (vector? columns) (ifn? rows))) provides)))
    (swap! registry assoc tag spec)
    tag))

(def ^:private doc-keys
  #{:ui/title :ui/doc :ui/internal :ui/exemplifies :ui/sources :ui/state :ui/slots :ui/layout :ui/components :ui/types
    :ui/commands :ui/translators :ui/view :ui/as-of :ui/tables})

(def ^:private source-keys #{:query :inputs :doc :from :relation :follow})

(def ^:private composite-keys #{:doc :props :sources :layout :presents :when :title :order :example :accepts :args
                                :edits :value :commands :translators})

;; -------------------------------------------------------------------- reading

(defn parse
  "EDN text -> the data (a UI document, or a composite component's definition).
  Throws ex-info on text that is not one EDN map. No tagged literals are read
  beyond EDN's own (#inst, #uuid)."
  [text]
  (let [doc (try (edn/read-string {:readers {} :default (fn [tag _] (throw (ex-info (str "tagged literal #" tag " is not allowed") {})))}
                                  text)
                 (catch #?(:clj Exception :cljs :default) e
                   (throw (ex-info (str "not readable as EDN: " (or (ex-message e) (str e))) {:wiki/error true}))))]
    (when-not (map? doc)
      (throw (ex-info "expected one EDN map" {:wiki/error true})))
    doc))

(defn node-parts
  "A layout node `[tag props? child ...]` -> [tag props children]."
  [node]
  (let [[tag & more] node
        props? (map? (first more))]
    [tag (if props? (first more) {}) (vec (if props? (rest more) more))]))

(defn- form-ref? [head x] (and (vector? x) (= 2 (count x)) (= head (first x)) (keyword? (second x))))

(def ^:private prop-ref? (partial form-ref? :prop))

(def ^:private state-ref? (partial form-ref? :state))
;; `[:rules name]` among a source's inputs: a rule set an application registered (g/rules!)
(def ^:private rules-ref? (partial form-ref? :rules))

;; `[:source name]` where text is wanted (a prop of type :string): the first value
;; the source holds when the node is drawn — what an object holds now, read by a
;; query (an entity gives its ref), nothing where the source has no row.
(def ^:private source-ref? (partial form-ref? :source))

(defn- prop-sources
  "The sources a node's props read: each prop that names one (type :source in
  `spec`) and each text prop written `[:source name]`."
  [spec props]
  (for [[k v] props
        :let [s (cond (and (= :source (:type (spec k))) (keyword? v)) v
                      (source-ref? v) (second v))]
        :when s]
    s))

(def ^:private arg-ref? (partial form-ref? :arg))

(defn- when-about
  "The argument a command's :when asks about (`[:arg name]` among its inputs), or nil."
  [c]
  (let [w (when (map? c) (:when c))]
    (when (and (map? w) (sequential? (:inputs w)))
      (second (first (filter arg-ref? (:inputs w)))))))

;; ---------------------------------------------------------------- interaction

(def root-type "The presentation type every entity's type is a subtype of." :entity)

(def value-root
  "The root of the other lattice: a presentation of a plain value (an ingredient's
  name, a year — a list's or a table column's `:presents`) is a subtype of this,
  never of `entity`, so what applies to any entity (open its page) does not apply
  to a word."
  :value)

(def value-mark
  "In a slot of the state, in the address, and where the viewer names an object
  to the server, a plain value is written with this in front (\"=egg\"), so it is
  never taken for the entity that happens to have that name."
  "=")

(defn slot-value
  "What a slot holds, as a query should see it: a marked value is the value itself
  (a number, when it reads as one); anything else is returned as it is."
  [v]
  (if (and (string? v) (str/starts-with? v value-mark))
    (let [text (subs v 1)]
      (if (re-matches #"-?\d+(\.\d+)?" text)
        (or (if (str/includes? text ".") (parse-double text) (parse-long text)) text)
        text))
    v))

(defn value?
  "Does a slot hold a plain value (not an object)?"
  [v]
  (and (string? v) (str/starts-with? v value-mark)))

(def gestures
  "The pointer gestures a translator may name, as CLIM's: :select (click),
  :describe (alt-click), :menu (the context menu, which lists every applicable
  translator whatever its gesture), and :drop (what is dragged let go on another
  presentation: the translator's `:onto` names the type it may be let go on, and
  its command names what is dragged `:object` and what it is dropped on
  `:target`; chosen from the menu instead, the target is pointed at), and :hover
  (a mouse come to rest on it: what is shown for as long as the pointer stays — a
  convenience a finger has no way to, so never the only way to anything, and not
  in the menu)."
  #{:select :describe :menu :drop :hover})

(def ^:private own-effects
  "What a command's body may do: effect -> its doc. An argument is the name of
  one of the command's arguments (its value is substituted) or a literal.
    [:navigate x]   open x's page
    [:open-window x] open x's page in a new window (a browser's tab; where there
                    is only one window, as on a phone, in place)
    [:describe x]   show every fact about x
    [:moldable/explore x]  open x in the graph explorer
    [:set slot x]   put x in a slot of the state — what it is given, the empty
                    text included; what reads the slot is redrawn
    [:clear slot]   empty a slot (the one way a command's own effect does)
    [:drill slot x] extend the path of objects a slot holds (the :columns
                    component's) with x, after the pane the gesture was made in
    [:inspect x]    open x in the inspector UI (ui/inspect.edn)
  and, for the gadgets' own commands (their arguments are all substituted; the
  last three act on the view the gadget is in):
    [:assign slot x]  put x in the slot named by an argument (empty: the slot is
                      emptied, as a field emptied holds nothing)
    [:unassign slot]  empty the slot named by an argument
    [:tab name]       show one of an inspector's views
    [:sort column]    sort a table by a column (again: the other way)
    [:explain]        have a model say what the view's query finds
    [:design view object]
                      open the designer on a view, over what is shown, with the
                      object it is showing in hand (molding in place);
                      [:design view object type]: on a new view of that type
  and those that only move what is on the screen (no state):
    [:fold what]        fold away, or unfold, the list the gadget heads (it stays
                        so on the next page: `what` names the list)
    [:scroll-to id]     bring the element with that id to the top of the page
    [:scroll where]     move the scroll of the main part of the window: \"top\",
                        \"bottom\", \"page-up\" or \"page-down\" (a page as the
                        platform pages it)
    [:copy text]        put text on the clipboard
    [:copy-link id]     put the address of a place on the page (its id) on the clipboard
    [:open-url url]     open an address outside the application, beside it
    [:reload]           show what is shown as it now is: the drawing that has come
                        underneath it, where one has (co.fwoar.moldable.interact/
                        underneath: a port keeps what it drew and says it has
                        changed, facts#8d71877c), else drawn again
  and the one that changes the graph from a view:
    [:change object attribute from to]
                        change one attribute of an object from the value it holds
                        (`from`; nil for none) to another (`to`; nil to take it
                        away) — refused when it no longer holds `from`, and, where
                        the attribute declares its moves, when it is none of them
    [:change object attribute from to asks value]
                        the same, for a move that asks for a value of another
                        attribute (`asks`): set to `value` with it
  and the palette's (every command by name, in a sheet):
    [:palette]              open it
    [:palette-filter text]  narrow its list to what was typed
    [:palette-run name]     close it and run the command of that name
    [:palette-move by]      select the row after (1) or before (-1) the one selected
  a sheet's field that decides how another is asked for:
    [:sheet-follow]         the sheet that is asking is made again from what its
                            fields hold
  and a completing field's:
    [:complete text]        offer, in the field the command came from, what of its
                            source fits what was typed (asked of the store)
  An application adds its own with `extend-table!`."
  {:assign           {:doc "put a value in a slot" :arity 2}
   :unassign         {:doc "empty a slot" :arity 1}
   :tab              {:doc "show a view" :arity 1}
   :sort             {:doc "sort by a column" :arity 1}
   :explain          {:doc "explain the query" :arity 0}
   :design           {:doc "open the designer on a view, with an object in hand (and, for a new view, the type it is to present)" :arity #{2 3}}
   :import-data      {:doc "import a file's rows as it is mapped" :arity 2}
   :schema-set       {:doc "add or change an attribute of the graph" :arity 1}
   :schema-remove    {:doc "take an attribute away" :arity 1}
   :schema-declare   {:doc "declare a kind of object: all its attributes at once" :arity 1}
   :fact-assert      {:doc "assert a fact" :arity 2}
   :fact-retract     {:doc "retract a fact" :arity 3}
   :change           {:doc "change one attribute of an object, from the value it holds to another (and set the one its move asks for)" :arity #{4 6}}
   :sheet-accept     {:doc "accept the sheet that is asking" :arity 0}
   :sheet-follow     {:doc "make the sheet that is asking again, by what its fields now hold" :arity 0}
   :sheet-cancel     {:doc "cancel the sheet that is asking" :arity 0}
   :accept-name      {:doc "ask, in a sheet, for the object being pointed at" :arity 0}
   :accept-cancel    {:doc "give up the command an object is being pointed at for" :arity 0}
   :accept-default   {:doc "take the object offered for the one being pointed at: the last pointed at that fits" :arity 0}
   :palette          {:doc "list the commands there are, to run one by name" :arity 0}
   :palette-filter   {:doc "narrow the palette's list to what was typed" :arity 1}
   :palette-run      {:doc "close the palette and run the command chosen in it" :arity 1}
   :palette-move     {:doc "move the palette's selection down (1) or up (-1) its list" :arity 1}
   :complete         {:doc "offer, in the field typed into, what of its source fits the text" :arity 1}
   :show-home        {:doc "show the home page" :arity 0}
   :show-page        {:doc "show a page" :arity 1}
   :show-ui          {:doc "show a UI" :arity 1}
   :show-graph       {:doc "show the graph explorer" :arity 0}
   :design-ui        {:doc "open a UI in the designer: one there is, or a new one of that name" :arity 1}
   :design-shown     {:doc "open the UI being shown in the designer" :arity 0}
   :ask-for-ui       {:doc "open the designer on a new UI, for a model to draft from what was asked for" :arity 1}
   :design-set-prop  {:doc "in the designer: give a property of the component selected a value" :arity 2}
   :navigate         {:doc "open the page" :arity 1}
   :open-window      {:doc "open its page in a new window" :arity 1}
   :describe         {:doc "show every fact about it" :arity 1}
   :moldable/explore {:doc "open it in the graph explorer" :arity 1}
   :set              {:doc "put it in a slot of the state" :arity 2}
   :clear            {:doc "empty a slot of the state" :arity 1}
   :drill            {:doc "open it in the next pane" :arity 2}
   :inspect          {:doc "open it in the inspector" :arity 1}
   :fold             {:doc "fold or unfold the list" :arity 1}
   :scroll-to        {:doc "scroll to it" :arity 1}
   :scroll           {:doc "scroll the main part of the window: to the top, the bottom, a page up or down" :arity 1}
   :copy             {:doc "copy it to the clipboard" :arity 1}
   :copy-link        {:doc "copy the address of that place on the page" :arity 1}
   :open-url         {:doc "open the address beside the application" :arity 1}
   :reload           {:doc "show what is shown as it now is" :arity 0}})

(defonce ^{:private true :doc "What an application has added to the table: {:effects :commands}."}
  added (atom {:effects {} :commands {}}))

(defn extend-table!
  "Add to the command table every UI inherits: `:effects` (effect -> {:doc :arity}
  or a doc string: what a command's body may also do; the script that runs it is
  the application's) and `:commands` (name -> {:doc :args :do …}, as a document's
  :ui/commands)."
  [{:keys [effects commands]}]
  (swap! added #(-> % (update :effects merge effects) (update :commands merge commands)))
  nil)

(defn effect-specs
  "Every effect a command's body may name -> {:doc :arity}."
  []
  (into {}
        (for [[k v] (merge own-effects (:effects @added))]
          [k (if (map? v) v {:doc (str v)})])))

(defn effects "Every effect a command's body may name -> its doc." []
  (into {} (for [[k {:keys [doc]}] (effect-specs)] [k doc])))

(def global-table
  "The command table every UI inherits: what can be done with any entity, and the
  commands the components' gadgets issue. A component is a gadget in CLIM's
  sense: what can be done to it — a column header, a tab, a menu, a ✕ — is not a
  handler of its own but an element naming a command (data-command; a control
  whose value changes names one with data-value-command, and the new value is
  its last argument). So everything a UI does goes through the one command
  loop, and a designer has one thing to switch off.

  A command that is only a gadget's — it acts on the element that names it, or
  takes what only a gadget holds — says `:unlisted true`: the palette, which
  offers commands by name, leaves it out (co.fwoar.moldable.interact/listed?)."
  {:commands
   ;; (a slot of the UI's state is of the kind `state-slot`: a name of its own, so that an
   ;; application's graph type — the wiki's `slot` of a frame — is never taken for it)
   {:set-slot     {:unlisted true :doc "Put a value in a slot" :args [[:slot :state-slot] [:value :any]] :do [[:assign :slot :value]]}
    :clear-slot   {:unlisted true :doc "Empty a slot" :args [[:slot :state-slot]] :do [[:unassign :slot]]}
    ;; an example query chosen (the :query component's menu): its name in its slot, and
    ;; the query's own slots emptied, so that the example is what its box holds and
    ;; what is run — a query to start from, which the box offers to be edited
    :query-preset {:unlisted true :doc "Run an example query"
                   :args [[:preset :state-slot] [:query :state-slot] [:inputs :state-slot] [:view :state-slot] [:name :any]]
                   :do [[:assign :preset :name] [:unassign :query] [:unassign :inputs] [:unassign :view]]}
    ;; a query run from its box (the :query component's Run): the text is the query, and
    ;; what it was shown with — its inputs and its view, an example's too — is put in
    ;; their own slots, so the example it began as is no longer what is held
    :query-run    {:unlisted true :doc "Run the query"
                   :args [[:query :state-slot] [:preset :state-slot] [:inputs :state-slot] [:view :state-slot]
                          [:given :any] [:shown :any] [:text :any]]
                   :do [[:unassign :preset] [:assign :inputs :given] [:assign :view :shown] [:assign :query :text]]}
    :show-tab     {:unlisted true :doc "Show a view" :args [[:view :view]] :do [[:tab :view]]}
    :sort-view    {:unlisted true :doc "Sort by a column" :args [[:column :column]] :do [[:sort :column]]}
    ;; (a model is asked: only for a session that may)
    :explain-view {:unlisted true :doc "Explain this view's query" :args [] :do [[:explain]] :ops ["ask"]}
    ;; molding in place: the designer on the view an inspector shows, over the UI
    ;; it is in (only for a session that may design)
    :design-view  {:unlisted true :doc "Design this view" :args [[:view :any] [:object :any]]
                   :do [[:design :view :object]] :ops ["design"]}
    ;; … and on a new view of the kind of thing it shows, this one its example
    :new-view     {:unlisted true :doc "Design a new view of this kind of thing"
                   :args [[:view :any] [:object :any] [:type :any]]
                   :do [[:design :view :object :type]] :ops ["design"]}
    ;; importing data (the :import component's gadgets): the file as it was mapped
    ;; (it and the five after it write the graph: only for a session that may edit)
    :import-data  {:unlisted true :doc "Import the file as it is mapped" :args [[:file :any] [:mapping :any]]
                   :do [[:import-data :file :mapping]] :ops ["edit"]}
    ;; the graph edited (the :schema and :facts components' gadgets)
    :schema-set    {:unlisted true :doc "Add or change an attribute" :args [[:attribute :any]] :do [[:schema-set :attribute]]
                    :ops ["edit"]}
    :schema-remove {:unlisted true :doc "Take an attribute away" :args [[:attribute :any]] :do [[:schema-remove :attribute]]
                    :ops ["edit"]}
    :schema-declare {:unlisted true :doc "Declare a kind of object: all its attributes at once" :args [[:kind :any]] :do [[:schema-declare :kind]]
                     :ops ["edit"]}
    :fact-assert   {:unlisted true :doc "Assert a fact about an object" :args [[:object :any] [:fact :any]]
                    :do [[:fact-assert :object :fact]] :ops ["edit"]}
    :fact-retract  {:unlisted true :doc "Retract a fact about an object" :args [[:object :any] [:attribute :any] [:value :any]]
                    :do [[:fact-retract :object :attribute :value]] :ops ["edit"]}
    ;; one attribute of the object a view presents, from the value the view saw to
    ;; another: refused if the object no longer holds the first (co.fwoar.moldable.change).
    ;; A button gives all four — [:change [:prop :object] ":ticket/status" "open" "doing"];
    ;; one that leaves the new value out has it asked for as a value of that attribute
    ;; ({:of :attribute}: the view that edits what the attribute holds, else a menu of the
    ;; values its schema lists, else a field — `signature-view`; :on :object: beginning on
    ;; what that object holds). It names no operation: which one a change needs is the
    ;; application's keeper's, asked of the token narrowed to the object
    ;; (co.fwoar.moldable.change), not of the session
    :change        {:unlisted true :doc "Change an attribute of an object, from one value to another"
                    :args [[:object :any] [:attribute :any] [:from :any] [:to :any {:of :attribute :on :object}]]
                    :do [[:change :object :attribute :from :to]]}
    ;; a move that asks for something (the schema's :graph/moves; the :moves gadget offers
    ;; it): the change, and a value of the attribute it asks for — asked for in the sheet
    ;; its signature makes, as a value of that attribute, beginning on what the object
    ;; holds of it — set with it. The server holds the change to the move (co.fwoar.moldable.change)
    :move          {:unlisted true :doc "Make a move that asks for a value: change an attribute of an object, giving what the move asks for"
                    :args [[:object :any] [:attribute :any] [:from :any] [:to :any] [:asks :any]
                           [:value :any {:of :asks :on :object}]]
                    :do [[:change :object :attribute :from :to :asks :value]]}
    ;; the choice of a menu of commands (the :moves gadget drawn as a menu): the option
    ;; chosen is the command it runs, written as JSON ([name arg ...]), and every port
    ;; runs that one in its place, as a gadget naming it would
    ;; (co.fwoar.moldable.interact/chosen) — what it lacks asked for in its sheet, and
    ;; nothing run for an option that names none (the one that says what is held)
    :run-chosen    {:unlisted true :doc "Run the command chosen in a menu"
                    :args [[:command :any]] :runs :command}
    ;; a field of the sheet that decides what another is (the attribute a value is of)
    ;; has changed: the sheet is made again from what its fields now hold
    :sheet-follow {:unlisted true :doc "Ask again, by what the sheet now holds" :args [[:value :any]] :do [[:sheet-follow]]}
    ;; the sheet that asks for a command's values: its buttons issue these
    :sheet-accept {:unlisted true :doc "Accept what the sheet holds" :args [] :do [[:sheet-accept]]}
    :sheet-cancel {:unlisted true :doc "Cancel the sheet" :args [] :do [[:sheet-cancel]]}
    ;; while an object is pointed at for a command: name it in a sheet instead (an
    ;; object not on the screen; a port with no pointer), or give the command up
    :accept-name   {:unlisted true :doc "Name it instead of pointing at it" :args [] :do [[:accept-name]]}
    :accept-cancel {:unlisted true :doc "Give the command up" :args [] :do [[:accept-cancel]]}
    ;; … or take the one offered: the last pointed at that can be what is wanted (the
    ;; history of presentations, co.fwoar.moldable.interact/default-object)
    :accept-default {:unlisted true :doc "Use the one last pointed at" :args [] :do [[:accept-default]]}
    ;; what is shown has changed underneath it (a newer drawing came that nobody asked
    ;; for): what was drawn stays, and the note that says so (interact/changed-note)
    ;; names this to show it as it now is. It always applies: with nothing waiting,
    ;; what is shown is drawn again
    :reload       {:doc "Show this as it now is" :label "Reload" :args [] :do [[:reload]]}
    ;; every command by name: a sheet that lists those of the table in force, narrowed
    ;; as their names or what they do are typed; the one chosen is run as a gadget
    ;; would run it (its arguments asked for as any command's are). Its own gadgets'
    ;; commands follow.
    :command-palette {:doc "Run a command by name" :args [] :do [[:palette]] :unlisted true
                      :label "Commands…" :short-label "Commands"
                      ;; (the second chord is for where a browser keeps the first for
                      ;; itself: Firefox opens a private window with it)
                      :keys ["cmd+shift+p" "cmd+/"]
                      ;; a port's visible ways to it: its menu bar, and its toolbar
                      :menu "Go" :toolbar "primary" :symbol "command" :order 90}
    :palette-filter  {:unlisted true :doc "Narrow the commands listed" :args [[:text :any]] :do [[:palette-filter :text]]}
    :palette-run     {:unlisted true :doc "Run the command chosen" :args [[:command :any]] :do [[:palette-run :command]]}
    ;; (the arrow keys': the row selected in its list, which Enter runs, moved by +1 or -1)
    :palette-move    {:unlisted true :doc "Select the next or the previous command listed" :args [[:by :any]] :do [[:palette-move :by]]}
    ;; a field that completes among more than it holds: what is typed in it is
    ;; searched for (the field's own gadget issues this as typing rests)
    :complete-field  {:unlisted true :doc "Offer what fits what was typed" :args [[:text :any]] :do [[:complete :text]]}
    :open     {:doc "Open the page" :args [[:object :entity]] :do [[:navigate :object]]}
    :open-window {:doc "Open in a new window" :args [[:object :entity]] :do [[:open-window :object]]
                  :menu "Object" :label "Open in New Window"}
    ;; what an address shows: the commands of the route table (the :router component),
    ;; each run for its address and, run by anything else, giving the address
    :show-home       {:doc "Show the home page" :args [] :do [[:show-home]]
                      :menu "Go" :label "Home" :keys "cmd+shift+h"}
    :show-page       {:doc "Show a page" :args [[:page :any]] :do [[:show-page :page]]}
    :show-ui         {:doc "Show a UI" :args [[:name :any]] :do [[:show-ui :name]]}
    :show-graph      {:doc "Show the graph explorer" :args [] :do [[:show-graph]]
                      :menu "Go" :label "Graph Explorer" :keys "cmd+shift+g"}
    ;; the designer, opened by name: on a UI there is, or on a new one of that name;
    ;; and on a new one a model is to draft from a request — what to find and show
    ;; (the designer shows the models first: nothing is asked until one is chosen
    ;; there). Their docs are short: a sheet that asks is headed by one
    :design-ui       {:doc "Design a UI" :args [[:name :any]] :do [[:design-ui :name]]
                      :ops ["design"]}
    ;; … and on the one being shown: in a port's menu bar, where it is listed whatever the
    ;; session may do (disabled, and saying why), so that there being a designer is seen
    :design-shown    {:doc "Design this view" :args [] :do [[:design-shown]] :ops ["design"]
                      :menu "Go" :label "Design This View" :order 80}
    :ask-for-ui      {:doc "Ask for a UI" :args [[:request :any]]
                      :do [[:ask-for-ui :request]] :ops ["design" "ask"]}
    ;; what can be done to any object, from the menu bar too (a port that has one: it
    ;; asks to be pointed at the object): :menu, its :label there and its :keys
    :describe {:doc "Describe: every fact about it" :args [[:object :entity]] :do [[:describe :object]]
               :menu "Object" :label "Describe" :keys "cmd+opt+d"}
    :explore  {:doc "Show in the graph explorer" :args [[:object :entity]] :do [[:moldable/explore :object]]
               :menu "Object" :label "Show in Graph Explorer"}
    :inspect  {:doc "Inspect: its views, and where they lead" :args [[:object :entity]] :do [[:inspect :object]]
               :menu "Object" :label "Inspect" :keys "cmd+opt+i"}
    :fold       {:unlisted true :doc "Fold or unfold a list" :args [[:what :any]] :do [[:fold :what]]}
    :scroll-to  {:unlisted true :doc "Scroll to a part of the page" :args [[:target :any]] :do [[:scroll-to :target]]}
    ;; what a document's parts offer (co.fwoar.moldable.markdown-presentations)
    :copy-text  {:doc "Copy it" :args [[:text :value]] :do [[:copy :text]]}
    :copy-link  {:doc "Copy a link to this section" :args [[:section :heading]] :do [[:copy-link :section]]}
    :open-link  {:doc "Open the link" :args [[:link :link]] :do [[:open-url :link]]}}
   ;; the framework's own presentation types, under the graph's and a document's
   :types (merge markdown-presentations/types {:kind [:value] :attribute [:value]
                                               ;; a draft of a device's outbox, by its id
                                               ;; (co.fwoar.moldable.outbox-view)
                                               :outbox-conflict [:value] :outbox-unmade [:value]})
   :translators
   [{:from :entity :gesture :select   :command [:open :object]}
    {:from :entity :gesture :menu     :command [:open-window :object]}
    ;; a record (a row of tabular data: a wine, a purchase) has no page to open
    {:from :record :gesture :select   :command [:inspect :object]}
    {:from :entity :gesture :describe :command [:describe :object]}
    {:from :entity :gesture :menu     :command [:inspect :object]}
    {:from :entity :gesture :menu     :command [:explore :object]}
    ;; a document's parts: a heading is a place to link to, a code block and an
    ;; address are text to copy, a link out opens beside the application. Nothing
    ;; in the text a reader is reading moves it on a click (no select on prose)
    {:from :heading    :gesture :menu   :command [:copy-link :object]}
    {:from :code-block :gesture :menu   :command [:copy-text :object]}
    {:from :link       :gesture :select :command [:open-link :object]}
    {:from :link       :gesture :menu   :command [:copy-text :object]}]})

(defn app-commands
  "The commands every UI inherits — the global table's and the application's
  (`extend-table!`) — name -> {:doc :args :do :sheet …}: what a :command prop, a
  translator or a view's :accepts may name."
  []
  (merge (:commands global-table) (:commands @added)))

;; A view's own table. A composite may say what can be done inside it: `:commands`
;; and `:translators`, written as a document's are. They are scoped to the view:
;; in the table a UI runs on a view's command is named `<view>.<name>` (so it is
;; no document's command, and a document's by the same name is a different one;
;; a dot and not a slash, which the JVM's JSON and a browser's write differently),
;; and each of its translators names its "view" — it applies only to a
;; presentation drawn inside the view, and there it outranks the document's
;; (co.fwoar.moldable.interact/applicable).

(defn- own-table?
  "Does a composite say what can be done inside it?"
  [d]
  (and (map? d)
       (or (and (map? (:commands d)) (seq (:commands d)))
           (and (sequential? (:translators d)) (seq (:translators d))))))

(defn- scoped-name
  "A view's own command, as the table a UI runs on names it: :<view>.<name>."
  [tag n]
  (keyword (str (name tag) "." (name n))))

(defn- scoped-command
  "A command `[name arg ...]` written in a view, as the table has it: one of the
  view's own by its scoped name, any other as it is."
  [tag d command]
  (if (and (vector? command) (keyword? (first command))
           (map? (:commands d)) (contains? (:commands d) (first command)))
    (assoc command 0 (scoped-name tag (first command)))
    command))

(defn- scoped-views
  "The composites that have a table of their own — `library`'s, and over them the
  document's own :ui/components — as [[tag definition] ...], by tag. Which views
  a document draws is settled only as it is drawn (an inspector finds them by the
  object's type), so its table holds those of every view it could draw."
  [doc library]
  (->> (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
       (filter (fn [[tag d]] (and (keyword? tag) (own-table? d))))
       (sort-by (comp name key))))

(declare inherited)

(defn- commands-of
  ([doc] (commands-of doc nil))
  ([doc library]
   (merge (:commands global-table) (:commands @added)
          (:commands (inherited doc))
          (into {} (for [[tag d] (scoped-views doc library)
                         [n c] (when (map? (:commands d)) (:commands d))
                         :when (keyword? n)]
                     ;; (it says whose it is: what lists commands by name leaves it out)
                     [(scoped-name tag n) (cond-> c (map? c) (assoc :view tag))]))
          (when (map? (:ui/commands doc)) (:ui/commands doc)))))

;; Named command tables (CLIM's define-command-table, :inherit-from): a frame defines
;; them (:ui/tables {name {:inherits [name ...] :commands {...} :translators [...]}}),
;; and a pane of its layout says which one whatever is displayed in it inherits (the
;; pane's :table; facts#55bd55fe, facts#69c8a9fe). A document drawn into panes is
;; drawn with their tables under its own: its own commands outrank theirs, and its
;; translators come first. A command of theirs that does not apply to what it shows
;; (a :when about a slot it lacks) is then disabled there (facts#6caa95e8).

(defn table-names
  "The frame's tables `names` (innermost first) and those they inherit, in the
  order they are consulted: each, then what it inherits, each once."
  [tables names]
  (loop [todo (vec names) seen #{} out []]
    (if-let [n (first todo)]
      (if (or (seen n) (not (contains? tables n)))
        (recur (subvec todo 1) seen out)
        (recur (into (vec (:inherits (get tables n))) (subvec todo 1)) (conj seen n) (conj out n)))
      out)))

(defn inheriting
  "`doc` as it is drawn in panes holding the `frame` document's tables `names`
  (innermost first): its commands over theirs, its translators before theirs."
  [doc frame names]
  (let [tables (when (map? (:ui/tables frame)) (:ui/tables frame))
        ts     (keep #(get tables %) (table-names tables names))]
    (if (or (empty? ts) (not (map? doc)))
      doc
      ;; (beside the document, not in it: what it says itself stays its own — and is
      ;; checked as its own — and what it inherits is checked where it is defined, the
      ;; frame's :ui/tables; `commands-of` and `translators-of` read both)
      (vary-meta doc assoc ::inherited
                 {:commands    (apply merge (reverse (keep #(when (map? (:commands %)) (:commands %)) ts)))
                  :translators (vec (mapcat #(when (sequential? (:translators %)) (:translators %)) ts))}))))

(defn- inherited
  "What a document inherits from the frame's panes it is shown in (`in-frame`): {:commands :translators}."
  [doc]
  (::inherited (meta doc)))

(defn pane-tables
  "The frame's places, by name -> the tables of the panes around each (innermost
  first): where a document's region goes, what it inherits. And under :article the
  place whose role is \"article\" (what is read), where a UI without regions goes."
  [frame]
  (let [out (atom {})]
    (letfn [(walk [node around]
              (when (vector? node)
                (let [[tag props] node
                      props  (when (map? props) props)
                      around (if-let [t (:table props)] (cons t around) around)]
                  (when (and (= :place tag) (:name props))
                    (swap! out assoc (str (:name props)) (vec around))
                    (when (= "article" (str (:role props))) (swap! out assoc :article (vec around))))
                  (doseq [c (drop (if props 2 1) node)] (walk c around)))))]
      (walk (:ui/layout frame) ()))
    @out))

(defn regions-of
  "The names of the regions a document's layout puts in a frame's places."
  [doc]
  (let [out (atom [])]
    (letfn [(walk [node]
              (when (vector? node)
                (let [[tag props] node]
                  (when (and (= :region tag) (map? props) (:name props)) (swap! out conj (str (:name props))))
                  (doseq [c (rest node)] (walk c)))))]
      (walk (:ui/layout doc)))
    (distinct @out)))

(defn in-frame
  "`doc` as the frame `frame` shows it: with the tables of the panes its regions are
  put in (a UI without regions is put in the frame's article)."
  [doc frame]
  (if-not (and (map? frame) (map? (:ui/tables frame)) (map? doc) (not= doc frame))
    doc
    (let [panes (pane-tables frame)
          names (distinct (mapcat #(get panes %) (or (seq (regions-of doc)) [:article])))]
      (inheriting doc frame names))))

(defn- translators-of
  "The document's translators, then the global table's, then those of the views
  that have their own (`library`), each with its defaults: `:to` the top-level
  context, the :select gesture, priority 0 (a document's outrank the global
  table's whatever the type they name: a document that says what a click on an
  :entity does has said it of a record too, though the global table has a rule
  for records; the global ones are marked `:global`), `:doc` its command's. A
  view's are marked with their `:view`, and name the view's own commands by
  their scoped names. (They come last so that a translator's id — its place
  here, by which its tested answers are asked — is the same whatever views
  there are.)"
  ([doc] (translators-of doc nil))
  ([doc library]
   (let [commands (commands-of doc library)]
     (vec (for [t (concat (when (sequential? (:ui/translators doc)) (:ui/translators doc))
                          ;; then what it inherits from the frame's panes, nearest first
                          (:translators (inherited doc))
                          (map #(assoc % :global true) (:translators global-table))
                          (for [[tag d] (scoped-views doc library)
                                t (when (sequential? (:translators d)) (:translators d))
                                :when (map? t)]
                            (cond-> (assoc t :view tag)
                              (:command t) (update :command #(scoped-command tag d %)))))
                :when (map? t)]
            (merge {:to :command :gesture :select :priority 0
                    :doc (:doc (commands (first (:command t))))}
                   t))))))

(defn plain
  "Data for the viewer: keywords as their names (preserving any namespace), map keys as strings."
  [x]
  (cond (keyword? x) (if-let [ns (namespace x)] (str ns "/" (name x)) (name x))
        (map? x)     (into {} (for [[k v] x] [(plain k) (plain v)]))
        (coll? x)    (mapv plain x)
        :else        x))

(defn- types-of-table
  "{type [supertype ...]}: the graph's type hierarchy (graph/types.json, as the
  snapshot holds it), and over it the document's own :ui/types."
  [doc db]
  (merge-with (fn [a b] (vec (distinct (concat b a))))
              (:types global-table)
              (when db
                (into {} (for [[n ps] (:parents (g/type-lattice db)) :when (seq ps)]
                           [(keyword n) (mapv keyword ps)])))
              (into {} (for [[t {:keys [isa]}] (when (map? (:ui/types doc)) (:ui/types doc))]
                         [t (if (keyword? isa) [isa] (vec isa))]))))

(def ^:dynamic *operations*
  "What the session a UI is drawn for may do: the operations of its capability, as
  the application names them ([\"read\" \"ask\" …]), or nil where it is not said
  (nothing is then held back on that account). The application binds it around
  what it draws — access is granted by a capability and by nothing else, so it is
  read from the request's token — and `table` gives it to the table (\"ops\"),
  where every port finds it: a command that names operations (`:ops`) is enabled
  only for a session that holds them all (co.fwoar.moldable.interact/enabled?)."
  nil)

(defn- table-commands
  "A document's commands as its table has them: a :when stays here, and the
  command says only that it has one (:tested) and, where it asks about an object
  the command is given, which argument that is (:about)."
  [doc library]
  (into {} (for [[n c] (commands-of doc library)]
             [n (if (and (map? c) (contains? c :when))
                  (let [about (when-about c)
                        hint  (when (map? (:when c)) (:enabled-by (:when c)))]
                    (cond-> (assoc (dissoc c :when) :tested true)
                      ;; what would make it hold: what a port says where it is disabled
                      (string? hint) (assoc :hint hint)
                      ;; the argument it asks about: answered for each object
                      about (assoc :about about)))
                  c)])))

(defn table
  "The command table a document's UI runs on, as JSON-ready data: {\"root\"
  \"value-root\" \"types\"
  {type [supertype ...]} \"commands\" {name {doc args do key ops tested}}
  \"translators\" [{id
  from to gesture command doc priority action tested value view} ...] [\"ops\"]}. A
  translator's queries stay here: `tested` says it has a `:when` or `:value`,
  which `applicable` answers for the objects on the page. So does a command's
  `:when`: \"tested\" says it has one, answered by `enabled-commands` for the
  state. \"ops\" is what the session may do, where the application says
  (`*operations*`). With a `library` (the
  composites), the table holds what the views that have a table of their own
  bring: their commands as \"<view>.<name>\", their translators with \"view\"."
  ([doc] (table doc nil nil))
  ([doc db] (table doc db nil))
  ([doc db library]
  (plain (cond->
         {:root  root-type
          :value-root value-root
          :types (types-of-table doc db)
          :commands (table-commands doc library)
          :translators (vec (map-indexed
                             (fn [i t]
                               (cond-> (assoc (dissoc t :when :value) :id i)
                                 (or (:when t) (:value t)) (assoc :tested true)
                                 (:value t) (assoc :value true)))
                             (translators-of doc library)))}
           (some? *operations*) (assoc :ops (vec (sort (map str *operations*))))))))

(defn sequence-slots
  "The slots of a document that say they hold a sequence of a presentation type
  (`:ui/slots {path {:type [:entity]}}`: a drill-down's path) -> {slot the type
  each of its items is}."
  [doc]
  (into {} (for [[slot d] (when (map? (:ui/slots doc)) (:ui/slots doc))
                 :let [t (when (map? d) (:type d))]
                 :when (and (vector? t) (= 1 (count t)) (keyword? (first t)))]
             [slot (first t)])))

(defn- held
  "What a slot holds as a component or a query that knows one value is given it:
  a sequence as its text by the one rule (`interact/path-text` — what such a slot
  always held, so a path of one object is that object), nil while it is empty;
  anything else as it is."
  [v]
  (if (sequential? v) (not-empty (interact/path-text v)) v))

(defn- object
  "A state value or a translator's object as a query sees it: the entity, when it
  is a node's ref (or an integer eid string); a marked value (\"=egg\"), the value itself."
  [db v]
  (cond (sequential? v) (recur db (held v))
        (value? v)  (slot-value v)
        (string? v) (or (g/entid db v)
                        (when (re-matches #"\d+" v)
                          (parse-long v))
                        v)
        :else       v))

(defn- presented
  "An entity as the viewer knows a presentation: {\"object\" ref \"type\" pt \"eid\" id}."
  [db eid]
  (let [e (g/describe db eid)]
    (when (:ref e)
      (cond-> {"object" (:ref e) "type" (views/presentation-type db e) "eid" eid}
        (seq (g/extra-types db (g/type-lattice db) eid))
        (assoc "also" (g/extra-types db (g/type-lattice db) eid))))))

(declare state)

(defn- shows?
  "Whether the document's layout draws a component of the tag `tag` anywhere in it."
  [doc tag]
  (letfn [(walk [x] (and (vector? x)
                         (or (= tag (first x))
                             (some walk (rest x)))))]
    (boolean (walk (:ui/layout doc)))))

(defn- command-answerer
  "What `enabled-commands` answers with, for one command at a time: (fn [c keys])
  -> for a command whose :when asks about an object it is given, {object-key
  true} for those of `keys` it holds for (nil where none does); for any other,
  true where its :when finds anything in the state (else nil). `given` is the
  state, over the document's initial values; :held is that state."
  [{:keys [db]} doc given]
  (let [held  (state doc (into {} (for [[k v] given] [(keyword k) v])))
        ask   (fn [q vals]
                (and db
                     (not-any? nil? vals)
                     (try (let [r (apply g/run-query db (pr-str q) vals)]
                            (some? (if (coll? r) (first (flatten (seq r))) r)))
                          (catch #?(:clj Exception :cljs :default) _ false))))
        lattice (delay (plain {:root root-type :value-root value-root :types (types-of-table doc db)}))
        ;; (a key the db cannot look up — a graph whose refs are not unique, as a
        ;; designer's working copy draws over — is of no type: the command is not asked)
        kind  (memoize (fn [key]
                         (when-let [eid (and db (not (value? key))
                                             (try (g/entid db key) (catch #?(:clj Exception :cljs :default) _ nil)))]
                           (presented db eid))))
        ;; is the object one the argument could be: of its type (an entity), or
        ;; a value where the argument is one
        fits? (fn [type key]
                (cond
                  (= :any type) true
                  (value? key)  (boolean (some #{(get @lattice "value-root")}
                                               (interact/chain-from #(get-in @lattice ["types" %]) (get @lattice "root") [(name type)])))
                  :else         (when-let [p (kind key)]
                                  (boolean (some #{(name type)}
                                                 (interact/ancestors-of @lattice (get p "type") false (get p "also")))))))]
    {:held   held
     :answer (fn [c keys]
               (let [w       (:when c)
                     shown   (when (map? w) (:shows w))
                     source? (and (map? w) (contains? w :query))
                     q       (if source? (:query w) w)
                     ins     (if source? (vec (:inputs w)) [])
                     about   (when-about c)
                     fill    (fn [obj] (mapv (fn [i] (cond (state-ref? i) (object db (get held (second i)))
                                                           (arg-ref? i)   obj
                                                           ;; a rule set, as a source asks for one
                                                           (rules-ref? i) (g/rule-set (second i))
                                                           :else          i))
                                             ins))]
                 (cond
                   ;; what the document shown draws (a behaviour it asks for): no query
                   shown (when (shows? doc shown) true)
                   about
                   (let [type (some (fn [spec] (when (and (vector? spec) (= about (first spec))) (second spec)))
                                    (:args c))]
                     (not-empty
                      (into {} (for [k keys
                                     ;; (no graph: nothing to ask, and no object to find)
                                     :when (and db type (fits? type k) (ask q (fill (object db k))))]
                                 [k true]))))
                   :else (when (ask q (fill nil)) true))))}))

(defn enabled-commands
  "Which of the document's commands that say `:when` apply in a state -> {name
  true} (by the names `table` gives them; absent where it does not hold). A
  `:when` is a query, or {:query q :inputs [...]} as a source is written: an input
  `[:state slot]` is what the slot holds (an object as the entity), `[:rules name]`
  the rule set registered under that name (g/rules!), and the
  command applies where the query finds anything. Where a slot it reads is empty,
  or is no slot of this document, it does not apply — so a command about \"the
  page shown\" is enabled exactly in the documents that show one. A query that
  throws counts as not applicable. `given` is the state ({slot value}, keys as
  keywords or their names), over the document's initial values.

  A `:when` that asks about an object the command is given (an input `[:arg
  name]`: `table` says \"about\") is answered for each object it could be given
  -> {name {object-key true}}: every object a slot of the state holds (each of a
  path's), and each of `refs` (the objects on the page, as a port asks about
  them; the objects a drawing's gadgets give, `gadget-objects`) — those that are
  of the argument's type."
  ([snapshot doc given] (enabled-commands snapshot doc given nil nil))
  ([snapshot doc given library] (enabled-commands snapshot doc given library nil))
  ([snapshot doc given library refs]
   (let [{:keys [held answer]} (command-answerer snapshot doc given)
         ;; what the commands could be given: what the slots hold, then the page's
         in-slots (for [v (vals held) :when (and (string? v) (seq v))
                        r (if (value? v) [v] (remove str/blank? (str/split v #"\|")))]
                    r)]
     (into {}
           (for [[n c] (commands-of doc library)
                 :when (and (map? c) (contains? c :when))
                 :let [about (when-about c)
                       type  (when about
                               (some (fn [spec] (when (and (vector? spec) (= about (first spec))) (second spec)))
                                     (:args c)))
                       out   (answer c (when about
                                         (distinct
                                          (concat (keep #(interact/held-key (some-> type name) %) in-slots)
                                                  (filter #(and (string? %) (seq %)) refs)))))]
                 :when out]
             [(plain n) out])))))

(defn applicable
  "Run the document's tested translators against objects (node refs) -> {id {ref
  result}}: for a `:when`, whether its query finds anything with the object bound
  to its input; for a `:value`, the entity its query finds, as a presentation
  (absent when it finds none). A query that throws counts as not applicable.
  `library`: the composites, for the translators of the views that have their own
  (as `table` is given it: the ids are the same table's). Given the `state` the
  UI is in ({slot value}), the answer also says which commands that have a
  `:when` apply in it, under \"commands\" (`enabled-commands`): the whole of what
  a port must ask to know what can be done."
  ([snapshot doc refs] (applicable snapshot doc refs nil))
  ([snapshot doc refs library state]
   (cond-> (applicable snapshot doc refs library)
     (map? state) (assoc "commands" (enabled-commands snapshot doc state library refs))))
  ([{:keys [db]} doc refs library]
  (into {}
        (for [[i t] (map-indexed vector (translators-of doc library))
              :when (or (:when t) (:value t))]
          [(str i)
           (into {}
                 (for [ref (distinct refs)
                       :let [obj (object db ref)
                             ask (fn [q] (try (let [r (g/run-query db (pr-str q) obj)]
                                                (if (coll? r) (first (flatten (seq r))) r))
                                              (catch #?(:clj Exception :cljs :default) _ nil)))
                             ok? (or (nil? (:when t)) (some? (ask (:when t))))
                             out (cond (not ok?) nil
                                       (:value t) (let [v (ask (:value t))]
                                                    (when (integer? v) (presented db v)))
                                       :else true)]
                       :when out]
                   [ref out]))]))))

(defn state
  "The state a UI is drawn in: the document's slots with their initial values,
  overridden by `given` ({slot value}) for the slots it declares. A slot that
  says it holds a sequence (`sequence-slots`) holds a vector of refs."
  [doc given]
  (let [slots (if (map? (:ui/state doc)) (:ui/state doc) {})
        held  (merge slots (select-keys given (keys slots)))]
    ;; a slot that says it holds a sequence holds a vector, however it came: as
    ;; text from an address (the one rule, `interact/path-refs`) or as a vector
    ;; from a port; nil while it is empty
    (reduce (fn [m slot] (if (contains? m slot) (update m slot #(not-empty (interact/path-refs %))) m))
            held
            (keys (sequence-slots doc)))))

(defn moment
  "The moment a document is to be drawn as of: what its :ui/as-of slot holds in `state`
  (a value's mark dropped), or nil while it holds none."
  [doc state]
  (when-let [slot (when (map? doc) (:ui/as-of doc))]
    (let [v (get state slot)]
      (when (and (string? v) (seq v))
        (let [m (if (str/starts-with? v value-mark) (subs v 1) v)]
          (when (seq (str/trim m)) m))))))

(defn as-of-problems
  "A document to be drawn as of a moment, over a graph that is not of that moment: the
  problem it draws as, on every side alike — never the present in its place. A graph
  of the past says which moment it is (`:as-of` in the snapshot, set by whoever read
  it): only the server, from a store with history, gives one."
  [doc state snapshot]
  (when-let [m (moment doc state)]
    (when-not (= m (:as-of snapshot))
      [{:path [:ui/as-of]
        :message (str "this UI is to be drawn as of " m ", and only the present is held here"
                      " (the past is read by the server, from a store that keeps its history)")}])))

(defn slot-types
  "What each slot of a document holds, where that is said -> {slot type}: the
  presentation type a slot declares (`:ui/slots {slot {:type type}}`), and, in a
  view's document, the type the view presents for the slot that holds its
  object."
  [doc]
  (let [declared (when (map? (:ui/slots doc)) (:ui/slots doc))
        presents (when (map? (:ui/view doc)) (:presents (:ui/view doc)))]
    (cond->> (into {} (for [[slot d] declared :when (and (map? d) (keyword? (:type d)))] [slot (:type d)]))
      (keyword? presents) (merge {:object presents}))))

(defn types-fit?
  "May an object of one presentation type be shown as, or put where, another is
  wanted? Where one is the other or among its supertypes — a view of a ticket
  fits a slot that holds an open ticket, and one of an open ticket a slot that
  holds a ticket (the ticket there may be open). `supers` gives a type's
  declared supertypes, `root` is what every type comes under."
  [supers root a b]
  (or (some #{b} (interact/chain supers root a))
      (some #{a} (interact/chain supers root b))
      false))

(defn- check-slots
  "Problems in a document's :ui/slots."
  [doc]
  (when (contains? doc :ui/slots)
    (let [declared (:ui/slots doc)
          slots    (if (map? (:ui/state doc)) (:ui/state doc) {})]
      (if-not (and (map? declared) (every? keyword? (keys declared)))
        [{:path [:ui/slots] :message "must be a map of slot -> {:type presentation-type :doc \"…\"}"}]
        (for [[slot d] declared
              :let [msg (cond
                          (not (contains? slots slot)) (str "no slot " slot " in :ui/state")
                          (not (and (map? d) (or (keyword? (:type d))
                                                 (and (vector? (:type d)) (= 1 (count (:type d))) (keyword? (first (:type d)))))))
                          "must be {:type type}: the presentation type the slot holds, a keyword — or [type], for a slot that holds a sequence of them (a path)"
                          (some #(not (#{:type :doc} %)) (keys d)) "unknown key (known: :doc :type)"
                          (and (contains? d :doc) (not (string? (:doc d)))) ":doc must be a string")]
              :when msg]
          {:path [:ui/slots slot] :message msg})))))

(defn misfit-views
  "The `:object-view`s of a document that name a view which cannot show what
  their slot holds -> problems: the object is `[:state slot]`, the slot says its
  type, and the view presents a type that is neither it, above it nor under it.
  `library` is the composites, `db` the graph (its type hierarchy)."
  [doc library db]
  (let [types  (types-of-table doc db)
        holds  (slot-types doc)
        found  (volatile! [])
        walk   (fn walk [node path]
                 (when (and (vector? node) (keyword? (first node)))
                   (let [props (when (map? (second node)) (second node))
                         {:keys [object view]} props
                         slot  (when (state-ref? object) (second object))
                         shows (when (seq (str view)) (:presents (get library (keyword (str view)))))]
                     (when (and (= :object-view (first node)) (keyword? shows) (holds slot)
                                (not (types-fit? types root-type shows (holds slot))))
                       (vswap! found conj
                               {:path (conj path :view)
                                :message (str "the view " view " presents " shows ", but the slot " slot
                                              " holds " (holds slot))}))
                     (doseq [[i kid] (map-indexed vector (drop (if props 2 1) node))]
                       (walk kid (conj path i))))))]
    (walk (:ui/layout doc) [:ui/layout])
    @found))

(def ^:private command-keys
  #{:args :confirm :do :doc :group-order :icon :id :key :keys :label :menu :ops :order :pressed :runs :sheet :short-label :symbol :toolbar :unlisted :views :when})

(def normalize-keys
  "Canonical chord string for a `:keys` shortcut (\"Shift+Cmd+H\" -> \"cmd+shift+h\"),
  or nil when it is not one or more modifiers plus a single-character key
  (`co.fwoar.moldable.interact/normalize-keys`: every port reads a chord by it)."
  interact/normalize-keys)

(def ^:private renamed-effects
  {:explore :moldable/explore})

(defn- check-command
  "Problems in one command definition `c` at `path`. `slots` is the document's
  `:ui/state` map, or nil when checking the global table."
  [path n c slots]
  (cond
    (not (keyword? n)) [{:path path :message "a command's name is a keyword"}]
    (not (map? c))     [{:path path :message "must be a map: {:doc :args :do}"}]
    :else
    (let [specs     (effect-specs)
          ;; [name type], and for a value the kind it is ([name :any "routes"]: what a
          ;; view that :edits that kind is found by, as a prop's :is) — or whose it is:
          ;; [name :any {:of other}], a value of the attribute another argument names
          ;; (`attribute-kinds`: its kind is read from that attribute when it is asked for)
          named     (when (sequential? (:args c [])) (set (keep #(when (vector? %) (first %)) (:args c []))))
          ;; — or, an argument of any type, the slot it is taken from where the
          ;; command is run without it: [name type {:slot slot}]
          ;; (co.fwoar.moldable.interact/slot-args)
          slot-of   (fn [spec] (let [kind (when (and (vector? spec) (= 3 (count spec))) (nth spec 2))]
                                 (when (and (map? kind) (= [:slot] (keys kind))) (:slot kind))))
          args-ok?  (and (sequential? (:args c []))
                         (every? #(and (vector? %) (<= 2 (count %) 3) (every? keyword? (take 2 %))
                                       (or (= 2 (count %))
                                           (keyword? (slot-of %))
                                           (and (= :any (second %))
                                                (let [kind (nth % 2)]
                                                  (or (and (string? kind) (seq kind))
                                                      ;; ({:of attribute :on object}: as that object holds it)
                                                      (and (map? kind) (contains? kind :of)
                                                           (every? #{:of :on} (keys kind))
                                                           (every? (fn [other] (and (contains? named other) (not= (first %) other)))
                                                                   (vals kind))
                                                           (not= (:of kind) (:on kind))))))))
                                 (:args c [])))
          arg-names (when args-ok? (set (map first (:args c []))))]
      (concat
       (for [k (keys c) :when (not (command-keys k))]
         {:path (conj path k)
          :message (str "unknown key (known: " (str/join " " (sort command-keys)) ")")})
       (when (and (contains? c :unlisted) (not (boolean? (:unlisted c))))
         [{:path (conj path :unlisted) :message "must be true or false: whether the command is left out of what is offered by name (the palette)"}])
       (when (and (contains? c :sheet) (not (boolean? (:sheet c))))
         [{:path (conj path :sheet) :message "must be true or false: whether the command asks in or opens a sheet"}])
       (when (and (contains? c :confirm) (not (string? (:confirm c))))
         [{:path (conj path :confirm) :message "must be a string: what to ask before the command is run"}])
       ;; when it applies: the operations the session must hold, and a query over the state
       (when (and (contains? c :ops)
                  (not (and (vector? (:ops c)) (seq (:ops c)) (every? #(and (string? %) (seq %)) (:ops c)))))
         [{:path (conj path :ops) :message "must be a vector of operations the session must hold, e.g. [\"edit\"]"}])
       ;; when it applies is a condition and the words that say what would make it hold,
       ;; said where it is disabled (facts#1c19c138, facts#8fed11e1)
       (when (and (contains? c :when)
                  (or (vector? (:when c)) (and (map? (:when c)) (or (contains? (:when c) :query) (contains? (:when c) :shows))))
                  (not (and (map? (:when c)) (string? (:enabled-by (:when c))) (not (str/blank? (:enabled-by (:when c)))))))
         [{:path (conj path :when :enabled-by)
           :message "a command's :when is {:query q :inputs [...] :enabled-by \"…\"}: the condition, and what would make it hold, in words a reader can act on (said where the command is disabled)"}])
       (when (contains? c :when)
         (let [w (:when c)
               q (if (and (map? w) (contains? w :query)) (:query w) w)]
           (cond
             ;; {:shows tag}: it applies where the document shown draws that component
             (and (map? w) (contains? w :shows))
             (concat
              (when-not (keyword? (:shows w))
                [{:path (conj path :when :shows) :message "must name a component (a keyword): the command applies where the document shown draws one"}])
              (when (some #(not (#{:shows :enabled-by} %)) (keys w))
                [{:path (conj path :when) :message "unknown key (known, with :shows: :enabled-by :shows)"}]))
             (and (map? w) (contains? w :query) (some #(not (#{:query :inputs :enabled-by} %)) (keys w)))
             [{:path (conj path :when) :message "unknown key (known: :enabled-by :inputs :query)"}]
             (not (or (vector? q) (map? q)))
             [{:path (conj path :when) :message "must be a Datalog query, or {:query q :inputs [[:state slot] …]}: the command applies where it finds anything"}]
             (and (map? w) (contains? w :inputs) (not (sequential? (:inputs w))))
             [{:path (conj path :when :inputs) :message "must be a vector of values for the query's :in"}]
             :else
             (concat
              (for [i (when (map? w) (:inputs w))
                    :when (and slots (state-ref? i) (not (contains? slots (second i))))]
                {:path (conj path :when :inputs) :message (str "no slot " (second i) " in :ui/state")})
              ;; [:arg name]: the object the command is given for that argument —
              ;; one of its own, and one only (the answer is one for each object)
              (let [asked (distinct (map second (filter arg-ref? (when (map? w) (:inputs w)))))]
                (concat
                 (for [a asked :when (and named (not (contains? named a)))]
                   {:path (conj path :when :inputs) :message (str "no argument " a " in :args")})
                 (when (< 1 (count asked))
                   [{:path (conj path :when :inputs) :message "a :when asks about one argument only"}])))))))
       (for [k [:id :menu :toolbar :label :short-label :symbol]
             :when (and (contains? c k) (not (and (string? (c k)) (seq (c k)))))]
         {:path (conj path k) :message "must be a non-empty string"})
       (when (and (:toolbar c) (not (and (string? (:symbol c)) (seq (:symbol c)))))
         [{:path (conj path :toolbar) :message "a :toolbar command must name an icon in :symbol"}])
       (when (and (contains? c :order) (not (number? (:order c))))
         [{:path (conj path :order) :message "must be a number"}])
       (when (and (contains? c :group-order) (not (number? (:group-order c))))
         [{:path (conj path :group-order) :message "must be a number"}])
       (when (and (contains? c :icon) (not (and (string? (:icon c)) (seq (:icon c)))))
         [{:path (conj path :icon) :message "must be a non-empty string: a glyph, or the address of an image"}])
       (when (and (contains? c :pressed) (not (boolean? (:pressed c))))
         [{:path (conj path :pressed) :message "must be true or false: the state of the switch a toggle stands for"}])
       (when (contains? c :views)
         (let [vs (:views c)]
           (if-not (map? vs)
             [{:path (conj path :views) :message "must be a map of place (:toolbar :menu :palette) to the view the command is presented in there"}]
             (keep identity
              (for [[place v] vs
                    :let [p (if (keyword? place) (name place) (str place))]]
               (cond (not (contains? command-views/places p))
                     {:path (conj path :views place) :message (str "no such place (known: " (str/join " " (sort (keys command-views/places))) ")")}
                     (not (or (and (string? v) (seq v)) (keyword? v)))
                     {:path (conj path :views place) :message "must name a view"}))))))
       (when-not args-ok?
         [{:path (conj path :args) :message "must be a vector of [name type] pairs (a value may say its kind: [name :any \"kind\"], or the argument that names the attribute it is a value of: [name :any {:of other}]; any argument may say the slot it is taken from: [name type {:slot slot}])"}])
       (when args-ok?
         (for [spec (:args c [])
               :let [slot (slot-of spec)]
               :when (and slots slot (not (contains? slots slot)))]
           {:path (conj path :args) :message (str "no slot " slot " in :ui/state (argument " (first spec) ")")}))
       (when (and (contains? c :key) (not (interact/bare-key? (:key c))))
         [{:path (conj path :key) :message (str "must be a one-character string or a key's name (" (str/join " " (sort (keys interact/named-keys))) ")")}])
       (when (and (contains? c :keys)
                  (let [ks (:keys c)]
                    (not (if (sequential? ks)
                           (and (seq ks) (every? normalize-keys ks))
                           (normalize-keys ks)))))
         [{:path (conj path :keys) :message "must be modifiers+key (e.g. \"cmd+shift+h\"), or a vector of such chords"}])
       (cond
         ;; (one that runs the command it is given does nothing itself: it names the argument)
         (contains? c :runs)
         (when-not (some #(= (keyword (:runs c)) (keyword (first %))) (:args c))
           [{:path (conj path :runs) :message "must name one of its arguments: the one that holds the command it runs"}])
         (not (and (sequential? (:do c)) (seq (:do c))))
         [{:path (conj path :do) :message "required: a vector of effects, e.g. [[:set :slot :arg]]"}]
         :else
         (for [[i e] (map-indexed vector (:do c))
               :let [eff   (when (vector? e) (first e))
                     spec  (when eff (specs eff))
                     arity (:arity spec)
                     given (when (vector? e) (dec (count e)))
                     slot? (#{:set :clear :drill} eff)
                     bad-arg (when (and spec arg-names)
                               (first (for [x (drop (if slot? 2 1) e)
                                            :when (and (keyword? x) (not (contains? arg-names x)))]
                                        x)))
                     msg   (cond
                             (not (and (vector? e) spec))
                             (if-let [replacement (and (vector? e) (renamed-effects eff))]
                               (str "effect " eff " was renamed to " replacement)
                               (str "unknown effect" (when (vector? e) (str " " eff))
                                    " (known: " (str/join " " (sort (keys specs))) ")"))
                             (and (some? arity) (if (set? arity) (not (contains? arity given)) (not= arity given)))
                             (str "effect " eff " takes " (if (set? arity) (str/join " or " (sort arity)) arity)
                                  " argument(s), got " given)
                             (and slots slot? (not (contains? slots (second e))))
                             (str "no slot " (second e) " in :ui/state")
                             bad-arg
                             (str "unknown command argument " bad-arg))]
               :when msg]
           {:path (conj path :do i) :message msg}))))))

(defn- check-shortcuts
  "Duplicate `:keys` chords or `:key` characters across `commands` (reporting
  entries whose command name is in `report-names`)."
  [path-prefix commands report-names]
  (let [by-chord (->> (for [[n c] commands :when (map? c)
                            chord (distinct (interact/chords {"keys" (:keys c)}))]
                        [chord n])
                      (group-by first))
        by-key   (->> (for [[n c] commands :when (and (map? c) (interact/bare-key? (:key c)))]
                        [(:key c) n])
                      (group-by first))]
    (concat
     (for [[chord pairs] (sort-by key by-chord)
           :let [ns (sort (map second pairs))]
           :when (< 1 (count ns))
           n ns :when (contains? report-names n)]
       {:path (conj path-prefix n :keys)
        :message (str "duplicate shortcut " chord " (also on " (str/join ", " (remove #{n} ns)) ")")})
     (for [[k pairs] (sort-by key by-key)
           :let [ns (sort (map second pairs))]
           :when (< 1 (count ns))
           n ns :when (contains? report-names n)]
       {:path (conj path-prefix n :key)
        :message (str "duplicate key " (pr-str k) " (also on " (str/join ", " (remove #{n} ns)) ")")}))))

(defn check-global-table
  "Validate every command in the global and application-extended command table:
  effect existence, effect arities, `:toolbar` symbols, and shortcut uniqueness."
  []
  (let [cmds (merge (:commands global-table) (:commands @added))]
    (vec
     (concat
      (mapcat (fn [[n c]] (check-command [:commands n] n c nil)) (sort-by key cmds))
      (check-shortcuts [:commands] cmds (set (keys cmds)))))))

(defn check-components
  "Validate registered code components: every non-behaviour component must carry
  pane data (:prepare or :pane) unless explicitly marked :kind :island."
  []
  (vec
   (for [[tag {:keys [kind pane]}] (sort-by key @registry)
         :let [msg (cond
                     (and (= :island kind) (some? pane))
                     "is :kind :island but defines :pane"
                     (and (not (#{:behaviour :island} kind)) (not (ifn? pane)))
                     "has no :prepare or :pane (mark :kind :island if HTML-only)")]
         :when msg]
     {:path [tag] :message msg})))

(defn- check-translators
  "Problems in a vector of translators `ts` at `path`; `commands` is what one may name."
  [path ts commands]
  (let [query? #(or (vector? %) (map? %))]
    (if-not (sequential? ts)
      [{:path path :message "must be a vector of translators"}]
      (apply concat
             (for [[i t] (map-indexed vector ts) :let [path (conj path i)]]
               (if-not (map? t)
                 [{:path path :message "must be a map: {:from :gesture :command …}"}]
                 (concat
                  (for [k (keys t) :when (not (#{:from :to :gesture :command :value :when :priority :doc :action :onto} k))]
                    {:path (conj path k) :message "unknown key (known: :action :command :doc :from :gesture :onto :priority :to :value :when)"})
                  (when (and (= :drop (:gesture t)) (not (keyword? (:onto t))))
                    [{:path (conj path :onto) :message "a :drop translator names the type it may be dropped on in :onto"}])
                  (when (and (contains? t :onto) (not= :drop (:gesture t)))
                    [{:path (conj path :onto) :message ":onto is for the :drop gesture"}])
                  (when-not (keyword? (:from t))
                    [{:path (conj path :from) :message "required: the presentation type it applies to"}])
                  (when (and (contains? t :gesture) (not (gestures (:gesture t))))
                    [{:path (conj path :gesture) :message (str "must be one of " (str/join " " (sort gestures)))}])
                  (when (and (contains? t :priority) (not (number? (:priority t))))
                    [{:path (conj path :priority) :message "must be a number"}])
                  (for [k [:when :value] :when (and (contains? t k) (not (query? (t k))))]
                    {:path (conj path k) :message "must be a Datalog query taking the object as its input"})
                  (cond
                    (and (:command t) (:value t))
                    [{:path path :message "has both :command and :value: it is one or the other"}]
                    (:value t)
                    (when-not (and (keyword? (:to t)) (not= :command (:to t)))
                      [{:path (conj path :to) :message "a :value translator names the type it yields in :to"}])
                    (not (and (vector? (:command t)) (keyword? (first (:command t)))))
                    [{:path (conj path :command) :message "required: [command-name arg ...] (or :value, a query)"}]
                    (not (contains? commands (first (:command t))))
                    [{:path (conj path :command) :message (str "no command " (first (:command t)))}]))))))))

(def ^:private frame-keys
  "What of a command is the frame's to act on — a key, a place in the menu bar or
  the toolbar: a view's own command has none, it is run by a gesture made inside
  the view (a translator of the view's, a gadget in its layout)."
  [:key :keys :menu :toolbar])

(defn- check-scoped-commands
  "Problems in a view's own commands `cs` at `path` beyond a command's own: it
  takes no place in the frame."
  [path cs]
  (for [[n c] (when (map? cs) cs)
        k frame-keys
        :when (and (map? c) (contains? c k))]
    {:path (conj path n k)
     :message "a view's own command has no key and no place in the menu bar or the toolbar: it is run from inside the view"}))

(defn- check-interaction
  "Problems in a document's :ui/types, :ui/commands and :ui/translators: its own
  (what it inherits from a frame's tables, `in-frame`, is checked there, though what
  its own name may be what it inherits). `any-slot?`: the commands are a
  frame's table's, whose slots are those of whatever is shown with it."
  ([doc library] (check-interaction doc library false))
  ([doc library any-slot?]
  (let [;; a view designed as a document: its slots are its props, and a slot one
        ;; of its commands sets is a slot of the document the view is drawn in
        slots    (when-not (or any-slot? (contains? doc :ui/view)) (if (map? (:ui/state doc)) (:ui/state doc) {}))
        commands (commands-of doc library)]
    (concat
     (when-let [types (:ui/types doc)]
       (if-not (map? types)
         [{:path [:ui/types] :message "must be a map of type -> {:isa supertype}"}]
         (for [[t d] types
               :when (not (and (keyword? t) (map? d)
                               (or (keyword? (:isa d)) (and (sequential? (:isa d)) (every? keyword? (:isa d))))))]
           {:path [:ui/types t] :message "must be {:isa type} or {:isa [type ...]}"})))
     (when-let [cs (:ui/commands doc)]
       (if-not (map? cs)
         [{:path [:ui/commands] :message "must be a map of name -> {:doc :args :do}"}]
         (concat
          (mapcat (fn [[n c]] (check-command [:ui/commands n] n c slots)) cs)
          (check-shortcuts [:ui/commands] commands (set (filter keyword? (keys cs)))))))
     (when-let [ts (:ui/translators doc)]
       (check-translators [:ui/translators] ts commands))))))

;; ----------------------------------------------------------------- composites

(defn- substitute
  "A composite's layout or sources with every `[:prop k]` replaced by its value.
  A prop passed on from one the instance did not give (and that has no default)
  is left out, not passed as nothing."
  [form values]
  (cond
    (prop-ref? form) (get values (second form))
    (map? form)      (into {} (for [[k v] form
                                    :let [v' (substitute v values)]
                                    :when (not (and (prop-ref? v) (nil? v')))]
                                [k v']))
    (vector? form)   (mapv #(substitute % values) form)
    :else            form))

(defn- splice-children
  "A composite's layout with each `[:children]` node replaced by `children`."
  [node children]
  (if-not (and (vector? node) (keyword? (first node)))
    node
    (let [[tag props kids] (node-parts node)]
      (into (if (seq props) [tag props] [tag])
            (mapcat (fn [k] (if (= k [:children]) children [(splice-children k children)])) kids)))))

(defn- local-sources
  "Point a composite's props that name one of its own sources (`:source :local`, and
  any other prop its component says is a source) at its instance's copies. `defs`
  is the composites: an instance of one placed in the layout says which of its
  props are sources in its definition, so a view is handed a source of the view
  that places it as a code component is."
  [node renames defs]
  (if-not (and (vector? node) (keyword? (first node)))
    node
    (let [[tag props kids] (node-parts node)
          spec  (if (contains? defs tag) (:props (defs tag) {}) (props-of tag))
          props (reduce-kv (fn [m k v]
                             (cond
                               (and (keyword? v) (renames v)
                                    (or (= :source k) (= :source (:type (get spec k)))))
                               (assoc m k (renames v))
                               ;; text read from one of its own sources ([:source name])
                               (and (source-ref? v) (renames (second v)))
                               (assoc m k [:source (renames (second v))])
                               :else m))
                           props props)]
      (into (if (seq props) [tag props] [tag]) (map #(local-sources % renames defs) kids)))))

(defn- with-common
  "A composite's layout with its instance's common props (:id, :class) on its root."
  [node common]
  (if (and (seq common) (vector? node) (keyword? (first node)))
    (let [[tag props kids] (node-parts node)]
      (into [tag (merge props common)] kids))
    node))

(defn- scope-commands
  "A view's layout with every command a node names (a prop of type :command)
  that is one of the view's own under its scoped name, so that it is the view's
  command wherever the view is drawn. `defs` is the composites (a composite
  instance's props are read from its definition)."
  [node tag d defs]
  (if-not (and (vector? node) (keyword? (first node)))
    node
    (let [[t props kids] (node-parts node)
          spec  (if (contains? defs t) (:props (defs t) {}) (props-of t))
          props (reduce-kv (fn [m k v]
                             (if (= :command (:type (get spec k)))
                               (assoc m k (scoped-command tag d v))
                               m))
                           props props)]
      (into (if (seq props) [t props] [t]) (map #(scope-commands % tag d defs) kids)))))

(defn record-scope
  "The views with a table of their own that an expanded layout node is the whole
  drawing of -> their tags' names, the innermost first, or nil: what is drawn for
  the node is inside them (`data-scope` on its element; \"views\" on the
  presentations of its pane)."
  [node]
  (:ui/scope (meta node)))

(defn record-presents
  "What an expanded layout node is the whole drawing of, as views present it ->
  [{:object (a ref, a marked plain value, or [:state slot]) :type (what the view
  presents)} ...], the innermost view first, or nil: **drawing an object through a
  view presents it**, so what is drawn for the node is, all of it, a presentation
  of the object (`data-presents` on its elements, \"presents\" on its pane)."
  [node]
  (:ui/presents (meta node)))

(defn- carries-name?
  "Is `d` (a composite's definition, or nil) one an unnamed instance of which, inside
  an instance named after something, is named with it — so the nodes it is made of
  are named after that instance too? Any composite but a view that :edits (named
  by `named-editor`, only its value's node) or one with an :as prop of its own."
  [d props]
  (and (map? d) (not (:edits d)) (not (contains? (:props d) :as)) (not (keyword? (:as props)))))

(defn- node-names
  "The names (:as) the nodes of a layout are given — with `defs`, those of the
  unnamed composite instances in it too (`carries-name?`): they are named with
  the instance the layout is of."
  ([node] (node-names node nil 0))
  ([node defs depth]
   (if (and (vector? node) (keyword? (first node)) (< depth 16))
     (let [[tag props kids] (node-parts node)
           d (get defs tag)]
       (cond-> (into (if (keyword? (:as props)) #{(:as props)} #{}) (mapcat #(node-names % defs depth) kids))
         (carries-name? d props) (into (node-names (:layout d) defs (inc depth)))))
     #{})))

(defn- instance-name
  "What a node of a composite named `inner` is called in an instance of it named
  `as`: the instance's name before its own (`:who` and `:chosen` -> `:who.chosen`),
  so two instances of one composite provide their data under two names."
  [as inner]
  (keyword (str (name as) "." (name inner))))

(defn- name-nodes
  "A composite's layout with each node's name (:as) made its instance's
  (`instance-name`), and each unnamed instance of a composite in it (of `defs`,
  `carries-name?`) named as the instance is: what it is made of is named after
  the instance too, so two instances of a view made of views read each its own."
  ([node as] (name-nodes node as nil))
  ([node as defs]
   (if-not (and (vector? node) (keyword? (first node)))
     node
     (let [[tag props kids] (node-parts node)
           props (cond
                   (keyword? (:as props))              (update props :as #(instance-name as %))
                   (carries-name? (get defs tag) props) (assoc props :as as)
                   :else                               props)]
       (into (if (seq props) [tag props] [tag]) (map #(name-nodes % as defs) kids))))))

(def ^:private max-depth "Composites inside composites, before it is called a cycle." 16)

(defn snapshot-token
  "O(1) identity token for a graph snapshot, combining its build/generation marker
  with its database object's identity."
  [snapshot]
  (when snapshot
    [(or (:built snapshot) (:generation snapshot))
     (when-let [db (:db snapshot)] (platform/identity-token db))]))

(defn- nested-state-slots
  "Any slot keyword referenced via `[:state slot]` anywhere in nested data `x`."
  [x]
  (into #{} (for [node (tree-seq coll? seq x)
                  :when (state-ref? node)]
              (second node))))

(defn- direct-node-slots
  "Slots read directly by a single expanded node (excluding its children and :from sources)."
  [tag props sources]
  (let [spec (props-of tag)]
    (-> (nested-state-slots props)
        (into (for [[k v] props :when (and (= :slot (:type (spec k))) (keyword? v))] v))
        (into (mapcat (fn [s]
                        (when-let [src (sources s)]
                          (into (if (state-ref? (:query src)) #{(second (:query src))} #{})
                                (nested-state-slots (:inputs src)))))
                      (prop-sources spec props))))))

(defn- annotate-deps
  "Attach `:ui/deps` (`{:slots :sources :needs :provides? :region? :live?}`) bottom-up
  to every expanded vector node in `layout`, propagating `:from` provider slots."
  [layout sources]
  (let [raw-providers
        (let [walk-prov (fn walk-prov [node]
                          (if-not (and (vector? node) (keyword? (first node)))
                            {}
                            (let [[tag props kids] (node-parts node)
                                  child-provs (apply merge (map walk-prov kids))
                                  as-name     (:as props)
                                  live?       (boolean (some :live (vals (:provides (@registry tag)))))]
                              (cond-> child-provs
                                as-name
                                (assoc as-name {:node node :live? live?
                                                :needs (set (:needs (@registry tag)))
                                                :direct (direct-node-slots tag props sources)})))))]
          (walk-prov layout))
        from-sources (fn [tag props]
                       (for [s (prop-sources (props-of tag) props)
                             :let [src (sources s)]
                             :when (:from src)]
                         (:from src)))
        provider-slots
        (reduce (fn [acc _]
                  (into {}
                        (for [[as-name {:keys [node direct]}] raw-providers
                              :let [walk-s (fn walk-s [n]
                                             (if-not (and (vector? n) (keyword? (first n)))
                                               #{}
                                               (let [[t p ks] (node-parts n)
                                                     from-s (mapcat #(get acc % #{}) (from-sources t p))]
                                                 (into (into (direct-node-slots t p sources) from-s)
                                                       (mapcat walk-s ks)))))]]
                          [as-name (into direct (walk-s node))])))
                (into {} (for [[k {:keys [direct]}] raw-providers] [k direct]))
                (range (inc (count raw-providers))))
        walk-deps
        (fn walk-deps [node]
          (if-not (and (vector? node) (keyword? (first node)))
            [node {:slots #{} :sources #{} :needs #{} :provides? false :region? false :live? false}]
            (let [[tag props kids] (node-parts node)
                  spec        (props-of tag)
                  {:keys [needs provides]} (@registry tag)
                  annotated   (mapv walk-deps kids)
                  kids'       (mapv first annotated)
                  child-deps  (mapv second annotated)
                  direct-srcs (set (prop-sources spec props))
                  src-slots   (into #{}
                                    (mapcat (fn [s]
                                              (when-let [from (:from (sources s))]
                                                (get provider-slots from #{})))
                                            direct-srcs))
                  src-needs   (into #{}
                                    (mapcat (fn [s]
                                              (when-let [from (:from (sources s))]
                                                (:needs (raw-providers from) #{})))
                                            direct-srcs))
                  from-live?  (boolean (some (fn [s]
                                               (when-let [from (:from (sources s))]
                                                 (:live? (raw-providers from))))
                                             direct-srcs))
                  deps        {:slots     (-> (into (direct-node-slots tag props sources) src-slots)
                                              ;; (the object a view here is of, where a slot holds it)
                                              (into (nested-state-slots (record-presents node)))
                                              (into (mapcat :slots child-deps)))
                               :sources   (into direct-srcs (mapcat :sources child-deps))
                               :needs     (into (into (set needs) src-needs) (mapcat :needs child-deps))
                               :provides? (boolean (or (and (:as props) (seq provides))
                                                       (some :provides? child-deps)))
                               :region?   (boolean (or (= :region tag) (some :region? child-deps)))
                               :live?     (boolean (or from-live? (some :live? child-deps)))}
                  node'       (into (if (seq props) [tag props] [tag]) kids')]
              [(with-meta node' (assoc (meta node) :ui/deps deps))
               deps])))]
    (first (walk-deps layout))))

(defn record-uid
  "The stable output-record identifier for an expanded layout node, or nil."
  [node]
  (:ui/uid (meta node)))

(defn record-deps
  "The static slot, source, capability, and structural dependencies for an expanded
  layout node, or nil."
  [node]
  (:ui/deps (meta node)))

(def ^:private uncacheable-needs #{:import :schema :facts :history})
(def ^:private gated-needs #{:page :text :listing :search :models :opens})

(defn cache-key
  "Cache key for an expanded output-record node under `env`, or nil when the
  node cannot be cached (missing uid, missing snapshot, designer mode, or
  capabilities whose backing data is not versioned in `env`). Where what is asked
  of them is noted (`noting-reads`) the key is only half of what a drawing is kept
  under: the other is what it read, asked again (`reads-stand?`)."
  [env node]
  (let [m   (meta node)
        uid (:ui/uid m)]
    (when (and uid (not (:design? env)) (:snapshot env))
      (let [{:keys [slots needs]} (:ui/deps m)
            ;; the framework's own, and what an application said of its capabilities
            gated? (some #(or (gated-needs %) (:arrives? (@capabilities %))) needs)
            ;; what finds views as it draws (an inspector) draws components this node
            ;; does not name, with needs of their own: its drawing is of the answers
            ;; held too, wherever whoever draws says which those are
            finds? (contains? (set needs) :inspect)]
        (when (and (not (some uncacheable-needs needs))
                   (or (not gated?)
                       (some? (:cap-version env))
                       (some? (:noted env))))
          (cond->
          [(snapshot-token (:snapshot env))
           (:doc-key env)
           uid
           (:authority env)
           (when (or gated? finds?) (:cap-version env))
           (mapv (fn [s] [s (get (:state env) s)]) (sort slots))
           ;; a gadget is drawn as its command stands: the commands that are not
           ;; enabled for this session, in this state
           (some-> (:disabled env) deref (dissoc :off?))
           ;; and whether the session is known: what is there for a command's
           ;; sake alone is shown or hidden for it only then
           (some? *operations*)]
            (:noted env) (conj (:askable env))))))))

(defn- named-editor
  "A view that :edits a kind of value, for an instance of it named `as` (its :as):
  the node that holds the edited value — the one its :value source reads :from —
  is called `as` in that instance. So the instance is read as any component that
  provides data is (a source `{:from <as> :relation ...}`, the live name
  `edit-view` gives), and two of the same view in one document do not hold their
  values under one name."
  [d as]
  (let [from (:from (get (:sources d) (:value d)))
        named (fn named [node]
                (if-not (and (vector? node) (keyword? (first node)))
                  node
                  (let [[tag props kids] (node-parts node)
                        props (cond-> props (= from (:as props)) (assoc :as as))]
                    (into (if (seq props) [tag props] [tag]) (map named kids)))))]
    (if-not from
      d
      (-> d
          (update :layout named)
          (update :sources (fn [m] (into {} (for [[k src] m]
                                             [k (cond-> src (= from (:from src)) (assoc :from as))]))))))))

(declare editing live-name accepted-command)

(defn- editor-node
  "The view that :edits a `kind` of value, as a node named `as` — so the value it
  holds is read under a name of its own — given `value` where it has a :value
  prop -> [node relation] (the relation its value is read by), or nil where no
  view edits the kind (or it says none). What `:edit` and `:acceptor` are both
  made of."
  [defs kind as value]
  (when-let [[tag d] (when (and (string? kind) (seq kind)) (editing defs kind))]
    (when-let [relation (:relation (get (:sources d) (:value d)))]
      [[tag (cond-> {:as as} (and (contains? (:props d) :value) (some? value)) (assoc :value value))]
       relation])))

(defn- edit-in-place
  "An `[:edit {:is kind :value v :command c}]` node made whole: its child is the
  view that :edits that kind of value (`editor-node`) — or, where no view edits
  the kind (or it says none), a `:field`; and the node says the live name that
  value is read under (`:live`). `as` is the name: the node's own `:as`, else one
  made for it. -> the node. With `:current` (a source) the view's value is that
  source's first, read when it is drawn (`[:source name]`), not text written here."
  [props defs as]
  (let [value   (if (keyword? (:current props)) [:source (:current props)] (:value props))
        [child relation] (or (editor-node defs (:is props) as value)
                             [[:field (cond-> {:as as} (some? value) (assoc :value value))] :value])]
    [:edit (-> props (dissoc :as) (assoc :live (live-name as relation))) child]))

(defn- written-editor
  "The name of the view an `:edit` is written with — its one child, a node named
  with :as — or nil."
  [kids]
  (let [k (first kids)]
    (when (and (vector? k) (keyword? (first k)))
      (:as (second (node-parts k))))))

(defn- acceptor-node
  "An `[:acceptor {:type kind :as name}]` node made whole: its child is the view
  that :edits that kind of value (`editor-node`, as an `:edit`'s is), given no
  value and running no command, and the node says the live name what is chosen
  is read under (`:live`) — the instance's name, so another view's source
  `{:from <name> :relation …}` reads it. -> the node, or nil where no view edits
  the kind: a value is asked for only as some view accepts it (no field stands
  in)."
  [props defs as]
  (when-let [[child relation] (editor-node defs (:type props) as nil)]
    [:acceptor (-> props (dissoc :as) (assoc :live (live-name as relation))) child]))

(defn- node-tags
  "{name tag} of the named nodes of a layout — with `defs`, of the unnamed
  composite instances in it too (`carries-name?`), as `node-names` finds them."
  [node defs depth]
  (if (and (vector? node) (keyword? (first node)) (< depth 16))
    (let [[tag props kids] (node-parts node)
          d (get defs tag)]
      (cond-> (into (if (keyword? (:as props)) {(:as props) tag} {}) (map #(node-tags % defs depth)) kids)
        (carries-name? d props) (into (node-tags (:layout d) defs (inc depth)))))
    {}))

(defn- accepted-reads
  "Where a view that :accepts a command reads each argument it supplies: {argument
  live-name}, from its `:args` and the sources they name — a node of an instance
  named `named` read under the instance's name (`instance-name`) where `inner` (the
  view's own node names) has it. With `only` (a set of tags), those read from a node
  of those tags alone."
  ([d named inner] (accepted-reads d named inner nil nil))
  ([d named inner tags only]
   (into {} (for [[arg src] (:args d)
                  :let [{:keys [from relation]} (get (:sources d) src)]
                  :when (and from relation (or (nil? only) (contains? only (get tags from))))]
              [(name arg) (live-name (if (and named (contains? inner from)) (instance-name named from) from)
                                     relation)]))))

(def ^:private clearable
  "The nodes of a view that accepts a command where it stands whose state is cleared
  when it is shown and when the command is done (facts#edff91d5): its acceptors and
  its fields."
  #{:acceptor :field})

(defn- own-buttons
  "A layout with each `:button` naming `command` told where the view it is in holds
  the command's arguments (`:accept`, {argument live-name}): pressed, it accepts the
  command there, as a sheet's button does — and which of those are the view's
  acceptors and fields (`:clears`, their live names: what is cleared once it is done)."
  [node command reads clears]
  (if-not (and (vector? node) (keyword? (first node)))
    node
    (let [[tag props kids] (node-parts node)
          props (cond-> props
                  (and (= :button tag) (sequential? (:command props))
                       (= (name command) (some-> (first (:command props)) name)))
                  (cond-> true (assoc :accept reads)
                          (seq clears) (assoc :clears clears)))]
      (into (if (seq props) [tag props] [tag]) (map #(own-buttons % command reads clears) kids)))))

(defn- no-acceptor-message [kind]
  (str "no view accepts a value of the kind " (pr-str kind) " (none :edits it)"))

(defn check-acceptors
  "Every :acceptor in a layout (at `path`) whose kind no view of `defs` edits: a
  value is asked for only as some view accepts it. A composite's own layout is
  checked so whether or not a document places it."
  [path layout defs]
  (for [node (tree-seq vector? (fn [n] (nth (node-parts n) 2)) layout)
        :when (and (vector? node) (= :acceptor (first node)))
        :let [[_ props] (node-parts node)]
        ;; (a kind a composite is handed, `[:prop k]`, is checked where an instance gives it)
        :when (not (vector? (:type props)))
        :when (not (editing defs (:type props)))]
    {:path (conj path :acceptor :type) :message (no-acceptor-message (:type props))}))

(defn issues-own?
  "Does a view that :accepts a command have a button of its own for it? Then it
  is drawn where it stands, in a page, and is no sheet's."
  [d]
  (when-let [{:keys [command]} (accepted-command d)]
    (boolean (some (fn [node]
                     (and (vector? node) (= :button (first node))
                          (let [[_ props] (node-parts node)]
                            (and (sequential? (:command props))
                                 (= (name command) (some-> (first (:command props)) name))))))
                   (tree-seq vector? (fn [n] (nth (node-parts n) 2)) (:layout d))))))

(defn- detail-slot
  "The slot a list-detail's detail shows what is chosen by: its first inspector's
  (not one of a list-detail nested in it), or nil."
  [nodes]
  (some (fn find [node]
          (when (and (vector? node) (keyword? (first node)))
            (let [[tag props kids] (node-parts node)]
              (cond (= :inspector tag)   (when (keyword? (:slot props)) (:slot props))
                    (= :list-detail tag) nil
                    :else                (some find kids)))))
        nodes))

(defn- choosing
  "A list-detail's collection, each table in it (not in a list-detail nested in
  it) given `slot` as the one that holds what is chosen from it, where it names
  none: its row is then marked. Each node keeps what it is (its metadata)."
  [node slot]
  (if-not (and slot (vector? node) (keyword? (first node)))
    node
    (let [[tag props kids] (node-parts node)]
      (cond
        (= :list-detail tag) node
        (= :table tag)       (if (contains? props :chosen)
                               node
                               (with-meta (into [tag (assoc props :chosen slot)] kids) (meta node)))
        (empty? kids)        node
        :else                (with-meta (into (if (seq props) [tag props] [tag]) (map #(choosing % slot) kids))
                               (meta node))))))

(defn expand
  "Replace every composite instance in a document's layout with what it is made
  of -> {:doc (only code components left; the instances' sources added to
  :ui/sources) :problems}. `library` is tag -> definition; the document's own
  :ui/components are laid over it."
  [doc library]
  (let [defs     (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
        sources  (volatile! (if (map? (:ui/sources doc)) (:ui/sources doc) {}))
        problems (volatile! [])
        counter  (volatile! 0)
        problem! (fn [path message] (vswap! problems conj {:path path :message message}))
        ;; `at` is the node's place in the document's own layout (child indexes from
        ;; the root), kept as metadata on what it expands to so a designer can map
        ;; what is drawn back to the node; nil inside a composite's own layout.
        ;; `epath` is the node's path in the expanded tree for `:ui/uid`.
        walk
        (fn walk [node path depth at epath]
          (if-not (and (vector? node) (keyword? (first node)))
            node
            (let [[tag props kids] (node-parts node)
                  path (conj path tag)
                  d    (defs tag)
                  mark (fn [n] (if (and at (vector? n)) (vary-meta n assoc :ui/path at :ui/tag tag) n))]
              (cond
                (and d (> depth max-depth))
                (do (problem! path "composite components nest too deeply (does one contain itself?)") [:stack])

                d
                (let [d      (cond-> d (and (:edits d) (keyword? (:as props))) (named-editor (:as props)))
                      spec   (:props d {})
                      values (into {} (for [[k p] spec] [k (get props k (:default p))]))
                      n      (vswap! counter inc)
                      ;; an instance that is named (:as): the nodes it is made of are
                      ;; named after it, so two instances provide under two names
                      ;; (a view that :edits is named by `named-editor`: only the node that holds its value)
                      named  (when (and (keyword? (:as props)) (not (contains? spec :as)) (not (:edits d))) (:as props))
                      inner  (when named (node-names (:layout d) defs 0))
                      rename (into {} (for [k (keys (:sources d))]
                                        [k (keyword (str (name tag) "." (name k) "." n))]))]
                  (doseq [k (keys props) :when (not (or (contains? spec k) (contains? common-props k)
                                                        ;; an instance's name: its nodes' names begin with it
                                                        (and (= :as k) (keyword? (get props k)))))]
                    (problem! (conj path k) (str "unknown prop (known: " (str/join " " (sort (keys spec))) ")")))
                  (doseq [[k p] spec :when (and (:required p) (nil? (values k)))]
                    (problem! (conj path k) "required"))
                  ;; an :object prop is an entity to a query: mark it for bind-sources
                  (let [as-inputs (into values (for [[k p] spec :when (and (= :object (:type p)) (some? (values k)))]
                                                 [k [:object (values k)]]))]
                    (doseq [[k src] (:sources d)]
                      (vswap! sources assoc (rename k)
                              (cond-> (substitute src as-inputs)
                                ;; a named instance: its nodes' data is read under its name
                                (and named (contains? inner (:from src))) (update :from #(instance-name named %))))))
                  (let [scoped? (own-table? d)
                        ;; a view that accepts a command and has its own button for it:
                        ;; the button is told where the view holds each argument
                        accepted (when (and (issues-own? d) (seq (:args d))) (:command (accepted-command d)))
                        names   (or inner (node-names (:layout d) defs 0))
                        clears  (when accepted
                                  (vec (sort (vals (accepted-reads d named names (node-tags (:layout d) defs 0) clearable)))))
                        out     (-> (cond-> (:layout d)
                                      accepted (own-buttons accepted (accepted-reads d named names) clears)
                                      scoped? (scope-commands tag d defs))
                                    (local-sources rename defs)
                                    (substitute values)
                                    (cond-> named (name-nodes named defs))
                                    (splice-children kids)
                                    (with-common (select-keys props (keys common-props)))
                                    (walk path (inc depth) nil epath)
                                    mark)]
                    (cond-> out
                      ;; what it draws is inside the view: its own translators apply there
                      (and scoped? (vector? out))
                      (vary-meta update :ui/scope (fnil conj []) (name tag))
                      ;; and is a presentation of the object the view is of
                      (and (:presents d) (vector? out) (some? (values :object)))
                      (vary-meta update :ui/presents (fnil conj []) {:object (values :object) :type (:presents d)}))))

                ;; a value edited in place by a view written in it: its one child, named
                ;; (:as), is the view, and the value is what that child holds
                (and (= :edit tag) (= 1 (count kids)) (not (:live props)) (keyword? (written-editor kids)))
                (-> [:edit (-> props (dissoc :as) (assoc :live (live-name (written-editor kids) :value) :bare true)) (first kids)]
                    (walk (pop path) depth nil epath)
                    mark)

                ;; a value edited in place: the node is made whole here, where the views
                ;; are at hand — its child the view that edits that kind of value
                (and (= :edit tag) (empty? kids) (not (:live props)))
                (let [as (if (keyword? (:as props)) (:as props) (keyword (str "edit-" (vswap! counter inc))))]
                  (-> (edit-in-place props defs as)
                      (walk (pop path) depth nil epath)
                      mark))

                ;; a value asked for: the view that edits that kind of value, and only
                ;; that — a kind no view accepts is a problem, not a field
                (and (= :acceptor tag) (empty? kids) (not (:live props)))
                (let [as (if (keyword? (:as props)) (:as props) (keyword (str "acceptor-" (vswap! counter inc))))]
                  (if-let [node (acceptor-node props defs as)]
                    (-> node (walk (pop path) depth nil epath) mark)
                    ;; (one in a composite's own layout is the composite's problem, reported
                    ;; once: check-acceptors)
                    (do (when at (problem! (conj path :type) (no-acceptor-message (:type props))))
                        [:stack])))

                :else
                (let [_     (when (and (= :acceptor tag) at (not (editing defs (:type props))))
                              ;; (made whole, or written with its child: the kind is still one some view edits)
                              (problem! (conj path :type) (no-acceptor-message (:type props))))
                      kids' (vec (map-indexed (fn [i k] (walk k (conj path i) depth (when at (conj at i)) (conj epath i)))
                                              kids))
                      ;; a list-detail: its collection marks what its detail shows
                      kids' (if (and (= :list-detail tag) (seq kids'))
                              (assoc kids' 0 (choosing (first kids') (detail-slot (rest kids'))))
                              kids')
                      uid   (if (empty? epath) "root" (str/join "." epath))]
                  (-> (into (if (seq props) [tag props] [tag]) kids')
                      (vary-meta assoc :ui/uid uid)
                      ;; a component that says what is in it is a drawing of an object
                      (cond-> (and (:presents (@registry tag)) (some? (:object props)))
                        (vary-meta update :ui/presents (fnil conj [])
                                   {:object (:object props) :type (:presents (@registry tag))}))
                      mark))))))
        layout (when (contains? doc :ui/layout)
                 (some-> (walk (:ui/layout doc) [:ui/layout] 0 [] [])
                         (annotate-deps @sources)))]
    {:doc (cond-> (assoc doc :ui/sources @sources)
            (contains? doc :ui/layout) (assoc :ui/layout layout))
     :problems @problems}))

;; ------------------------------------------------------------------- lengths
;; A width a document gives its structure (:measure) is a length: what it says is
;; drawn by a stylesheet made from the documents (`stylesheet`), a rule per length,
;; never by a style on an element or by a script.

(def length-units "The units a :length prop may be in." #{"rem" "em" "ch" "px" "%"})

(defn length-parts
  "A length's [number-text unit], or nil when `v` is not one: a positive decimal
  number (digits, at most one point) and a unit of `length-units`."
  [v]
  (when (string? v)
    ;; (a set of characters: a character is a string in JavaScript, so no arithmetic on it)
    (let [n    (count (take-while (set "0123456789.") v))
          num  (subs v 0 n)
          unit (subs v n)
          pts  (count (filter #{\.} num))]
      (when (and (pos? n) (<= pts 1) (not= "." num)
                 (some #(not= \0 %) (remove #{\.} num))
                 (length-units unit))
        [num unit]))))

(defn measure-class
  "The class that gives a :measure of length `v` its width (\"56rem\" ->
  \"ui-measure-56rem\", \"62.5%\" -> \"ui-measure-62_5pc\"), or nil for no length."
  [v]
  (when-let [[num unit] (length-parts v)]
    (str "ui-measure-" (str/replace num "." "_") (if (= "%" unit) "pc" unit))))

(defn- layout-measures
  "The lengths the :measure nodes of a layout give, in a set."
  [node]
  (if (and (vector? node) (keyword? (first node)))
    (let [[tag props children] (node-parts node)]
      (into (if (and (= :measure tag) (length-parts (:width props))) #{(:width props)} #{})
            (mapcat layout-measures children)))
    #{}))

(defn stylesheet
  "The stylesheet the given documents and composite components need -> CSS text:
  a rule for each length a :measure in them gives, sorted, so it reads the same
  however the documents came."
  [docs]
  (let [lengths (into #{} (mapcat #(when (map? %) (concat (layout-measures (:ui/layout %)) (layout-measures (:layout %))))) docs)]
    (apply str
           "/* made from the UI documents: each width a :measure gives (co.fwoar.moldable.ui/stylesheet) */\n"
           (for [w (sort-by measure-class lengths)]
             (str "." (measure-class w) " { max-width: " w "; }\n")))))

;; ------------------------------------------------------------------- checking

(defn- prop-problem [type v]
  (case type
    :string  (when-not (or (string? v) (state-ref? v) (source-ref? v))
               "must be a string, or [:state slot] for the text a slot holds, or [:source name] for the first value a source holds")
    :number  (when-not (number? v) "must be a number")
    :numbers (when-not (and (sequential? v) (seq v) (every? #(and (number? %) (pos? %)) v))
               "must be a vector of positive numbers")
    :source  (when-not (keyword? v) "must be a keyword naming a source")
    :slot    (when-not (keyword? v) "must be a keyword naming a slot of :ui/state")
    :command (when-not (and (vector? v) (keyword? (first v))) "must be a command: [name arg ...]")
    :type    (when-not (keyword? v) "must be a presentation type (a keyword)")
    :types   (when-not (and (vector? v) (every? #(or (nil? %) (keyword? %)) v))
               "must be a vector of presentation types (keywords), nil for a column with none")
    :length  (when-not (length-parts v)
               (str "must be a length: a number and a unit, one of " (str/join " " (sort length-units)) " (\"56rem\")"))
    nil))

(defn browser-only?
  "Is `doc` a part of a browser tool: does its layout — expanded with `library` —
  place a component that says :browser? Such a document is drawn only in the
  browser; a native port is not given it (it is not in what the store lists for
  one, and no port's tree is made of it)."
  [doc library]
  (let [{expanded :doc problems :problems} (expand doc library)
        layout (if (seq problems) (:ui/layout doc) (:ui/layout expanded))]
    (boolean (some (fn [n] (and (vector? n) (keyword? (first n)) (:browser (@registry (first n)))))
                   (tree-seq vector? seq layout)))))

(defn- named-node
  "The node of a layout named `name` (its :as), or nil."
  [layout name]
  (when (and (vector? layout) (keyword? (first layout)))
    (let [[_ props children] (node-parts layout)]
      (if (= name (:as props))
        layout
        (some #(named-node % name) children)))))

(defn- check-node
  "`env`: what a node may refer to — :sources, :slots (of :ui/state), :holds (the
  slots that say they hold one object of a type -> the type), :commands."
  [{:keys [sources slots holds commands] :as env} path node]
  (if-not (and (vector? node) (keyword? (first node)))
    [{:path path :message (str "a layout node is a vector starting with a component keyword, not " (pr-str node))}]
    (let [[tag props children] (node-parts node)
          {:keys [kind]} (@registry tag)
          spec (props-of tag)
          path (conj path tag)]
      (if-not kind
        [{:path path :message (str "unknown component " tag " (known: " (str/join " " (sort (keys @registry))) ")")}]
        (concat
         (for [[k v] props
               :let [p (spec k)
                     msg (cond
                           ;; the node's name, for a source to take its data :from
                           (and (= :as k) (nil? p))
                           (cond (empty? (:provides (@registry tag))) "this component provides no data to name it for"
                                 (not (keyword? v)) "a node's name is a keyword")
                           (nil? p) (str "unknown prop (known: " (str/join " " (sort (keys spec))) ")")
                           (and (:common p) (not (string? v))) "must be a string"
                           :else (prop-problem (:type p) v))]
               :when msg]
           {:path (conj path k) :message msg})
         (for [[k p] spec :when (and (:required p) (not (contains? props k)))]
           {:path (conj path k) :message "required"})
         (for [[k v] props
               :let [msg (case (:type (spec k))
                           :source  (when (and (keyword? v) (not (contains? sources v)))
                                      (str "no source " v " in :ui/sources"))
                           :string  (when (and (source-ref? v) (not (contains? sources (second v))))
                                      (str "no source " (second v) " in :ui/sources"))
                           :slot    (cond
                                      (and (keyword? v) (not (contains? slots v)))
                                      (str "no slot " v " in :ui/state")
                                      ;; a path is shown: a slot that says it holds one object is not one
                                      (and (:sequence (spec k)) (keyword? v) (contains? holds v))
                                      (str "shows a sequence of objects (a path), and the slot " v " says it holds one "
                                           (get holds v) ": say :ui/slots {" (name v) " {:type [" (get holds v) "]}}"))
                           :command (when (and (vector? v) (keyword? (first v)) (not (contains? commands (first v))))
                                      (str "no command " (first v)))
                           nil)]
               :when msg]
           {:path (conj path k) :message msg})
         (case kind
           :container (apply concat (map-indexed (fn [i c] (check-node env (conj path i) c)) children))
           :text      (for [[i c] (map-indexed vector children) :when (not (string? c))]
                        {:path (conj path i) :message "takes only strings"})
           (:view :control :behaviour :island) (when (seq children)
                                                 [{:path path :message "takes no children"}])))))))

;; A branch of an (or …) or (or-join …) made only of tests — [(nil? ?chosen)],
;; [(= ?v ?chosen)] — is read differently by the engines: datascript filters by
;; it, Datahike drops an or-join's test without an error (every row comes back)
;; and fails on a plain or's. A wrong answer is worse than an error, so a
;; document's query is held to what both read alike: every branch binds by a
;; pattern or a rule.

(def ^:private where-forms '#{or or-join and not not-join})

(defn- source-var? [x] (and (symbol? x) (str/starts-with? (name x) "$")))

(defn- binds-by-pattern?
  "Whether a :where clause holds a pattern ([?e :attr ?v]) or a rule's call —
  itself, or under and / or. A test, a function's call and a negation do not."
  [clause]
  (cond
    (vector? clause) (not (seq? (first clause)))
    (seq? clause)    (let [clause (cond-> clause (source-var? (first clause)) rest)
                           [head & more] clause]
                       (case head
                         (and or)      (boolean (some binds-by-pattern? more))
                         or-join       (boolean (some binds-by-pattern? (rest more)))
                         (not not-join) false
                         true))
    :else false))

(defn- test-only-branches
  "The branches of every or / or-join among these clauses, however deep, that
  bind nothing by a pattern -> [[head branch] ...]."
  [clauses]
  (mapcat (fn [clause]
            (when (seq? clause)
              (let [clause (cond-> clause (source-var? (first clause)) rest)
                    [head & more] clause
                    body (if ('#{or-join not-join} head) (rest more) more)]
                (when (where-forms head)
                  (concat (when ('#{or or-join} head)
                            (for [b body :when (not (binds-by-pattern? b))] [head b]))
                          (test-only-branches body))))))
          clauses))

(defn- where-of
  "A query's :where clauses, the query a vector or a map."
  [q]
  (cond (map? q)    (:where q)
        (vector? q) (->> q (drop-while #(not= :where %)) rest (take-while (complement keyword?)))))

(defn- query-problems [path q]
  (for [[head branch] (test-only-branches (where-of q))]
    {:path path
     :message (str "a branch of (" head " …) binds nothing by a pattern: " (g/print-form branch)
                   " — the engines read a branch of tests differently. Write the tests as clauses and"
                   " combine their results: [(nil? ?x) ?none] [(= ?v ?x) ?same] [(or ?none ?same)]")}))

(defn- check-sources [path sources]
  (cond
    (nil? sources) nil
    (not (map? sources)) [{:path path :message "must be a map of name -> {:query […]}"}]
    :else
    (apply concat
           (for [[name src] sources :let [path (conj path name)]]
             (cond
               (not (keyword? name)) [{:path path :message "a source's name is a keyword"}]
               (not (map? src))      [{:path path :message "must be a map: {:query […]}"}]
               :else
               (concat
                (for [k (keys src) :when (not (source-keys k))]
                  {:path (conj path k) :message (str "unknown key (known: " (str/join " " (sort source-keys)) ")")})
                (cond
                  ;; a component's data: the node named, and which of its relations
                  (contains? src :from)
                  (concat
                   (when-not (keyword? (:from src))
                     [{:path (conj path :from) :message "names a node of the layout (its :as): a keyword"}])
                   (when-not (keyword? (:relation src))
                     [{:path (conj path :relation) :message "required: which of the component's relations (a keyword)"}])
                   (when (contains? src :query)
                     [{:path (conj path :query) :message "a source is a query or a component's data (:from), not both"}]))
                  (not (or (vector? (:query src)) (map? (:query src)) (state-ref? (:query src))))
                  [{:path (conj path :query) :message "must be a Datalog query, as data: [:find … :where …] — or [:state :slot], a query typed into that slot — or, for a component's data, {:from <node> :relation <relation>}"}])
                (when (or (vector? (:query src)) (map? (:query src)))
                  (query-problems (conj path :query) (:query src)))
                (when (and (contains? src :inputs) (not (sequential? (:inputs src))))
                  [{:path (conj path :inputs) :message "must be a vector of values for the query's :in"}])
                (when (sequential? (:inputs src))
                  (for [i (:inputs src) :when (rules-ref? i) :when (nil? (g/rule-set (second i)))]
                    {:path (conj path :inputs) :message (str "no rule set " (second i) " is registered (co.fwoar.moldable.graph/rules!)")}))))))))

(defn accepted-type
  "The presentation type a composite accepts an argument of (`:accepts {:type
  <type>}`), or nil: one that :accepts a command, or nothing."
  [d]
  (let [a (:accepts d)]
    (when (and (map? a) (= [:type] (keys a)) (keyword? (:type a)))
      (:type a))))

(defn- source-props
  "The props a composite's `:props` say are sources (`{:type :source}`), in a set:
  what a view is handed by the view or document that places it."
  [props]
  (into #{} (for [[k p] (when (map? props) props) :when (= :source (:type p))] k)))

(defn accepted-command
  "The command a composite gathers the arguments of (it `:accepts` it) ->
  {:command name [:ui document]}, or nil: one that accepts a type, or nothing. A
  command of the global table is named alone (`:accepts :refine-page`); a
  document's own is named with its document (`:accepts {:command :start :ui
  :tickets}`), since another document's `start` is another command."
  [d]
  (let [a (:accepts d)]
    (cond
      (keyword? a) {:command a}
      (and (map? a) (keyword? (:command a)) (every? #{:command :ui} (keys a))
           (or (not (contains? a :ui)) (keyword? (:ui a))))
      a)))

(defn check-composite
  "Every problem with a composite component's definition, found at `path` — with
  `defs` (the components it is checked among), the acceptors of its own layout too
  (`check-acceptors`)."
  ([path tag d] (check-composite path tag d nil))
  ([path tag d defs]
  (cond
    (not (keyword? tag)) [{:path path :message "a component's tag is a keyword"}]
    (@registry tag)      [{:path path :message (str tag " is already a code component")}]
    (not (map? d))       [{:path path :message "must be a map: {:doc :props :sources :layout}"}]
    :else
    (concat
     (for [k (keys d) :when (not (composite-keys k))]
       {:path (conj path k) :message (str "unknown key (known: " (str/join " " (sort composite-keys)) ")")})
     (when-not (contains? d :layout) [{:path (conj path :layout) :message "required"}])
     (when (and (contains? d :presents) (not (keyword? (:presents d))))
       [{:path (conj path :presents) :message "must be a presentation type (a keyword)"}])
     (when (and (:presents d) (not= :object (get-in d [:props :object :type])))
       [{:path (conj path :props :object) :message "a view that :presents a type takes the object: {:object {:type :object}}"}])
     (when (and (contains? d :when) (not (or (vector? (:when d)) (map? (:when d)))))
       [{:path (conj path :when) :message "must be a Datalog query taking the object as its input"}])
     (when (and (:when d) (not (:presents d)))
       [{:path (conj path :when) :message "only a view (:presents a type) has a :when"}])
     (when (and (contains? d :title) (not (string? (:title d))))
       [{:path (conj path :title) :message "must be a string"}])
     ;; a view that gathers a command's arguments: which command, and for each
     ;; argument the view supplies, the source of the view whose value it is
     (when (and (contains? d :accepts) (not (or (accepted-command d) (accepted-type d))))
       [{:path (conj path :accepts) :message "must be a command's name (a keyword; {:command <name> :ui <document>} for a document's own command), or {:type <presentation type>} for a view that accepts an argument of that type"}])
     (when (and (contains? d :args) (not (accepted-command d)))
       [{:path (conj path :args) :message "only a view that :accepts a command has :args"}])
     ;; a view that accepts an argument of a type says where the object chosen is read
     (when (and (accepted-type d) (not (let [{:keys [from relation]} (get (:sources d) (:value d))] (and from relation))))
       [{:path (conj path :value) :message "a view that :accepts a type names, as :value, the source of its that holds the object chosen (a component's data)"}])
     ;; a view that edits a kind of value says where the edited value is read
     (when (and (contains? d :edits) (not (and (string? (:edits d)) (seq (:edits d)))))
       [{:path (conj path :edits) :message "must name a kind of value (a string)"}])
     (when (and (:edits d) (not (let [{:keys [from relation]} (get (:sources d) (:value d))] (and from relation))))
       [{:path (conj path :value) :message "a view that :edits names, as :value, the source of its that holds the edited value (a component's data)"}])
     (when (and (contains? d :value) (not (or (:edits d) (accepted-type d))))
       [{:path (conj path :value) :message "only a view that :edits a kind of value, or :accepts a type, has :value"}])
     (when (contains? d :args)
       (if-not (and (map? (:args d)) (every? keyword? (keys (:args d))))
         [{:path (conj path :args) :message "must be a map of argument -> the source of this view that holds its value"}]
         (for [[arg src] (:args d)
               :when (not (keyword? (:from (get (:sources d) src))))]
           {:path (conj path :args arg)
            :message (str "must name a source of this view that is a component's data ({:from <node> :relation <relation>}), not " (pr-str src))})))
     (when (and (contains? d :example) (not (and (map? (:example d)) (every? keyword? (keys (:example d))))))
       [{:path (conj path :example) :message "must be a map of prop -> an example value, e.g. {:object \"example-author\"}"}])
     (when (and (contains? d :order) (not (number? (:order d))))
       [{:path (conj path :order) :message "must be a number"}])
     (if-not (or (nil? (:props d)) (map? (:props d)))
       [{:path (conj path :props) :message "must be a map of name -> {:type … :doc …}"}]
       (for [[k p] (:props d)
             :when (not (and (keyword? k) (map? p) (prop-types (:type p))))]
         {:path (conj path :props k) :message (str "must be {:type T …} with T one of " (str/join " " (sort prop-types)))}))
     ;; what can be done inside it: its own commands and translators, written as a
     ;; document's. A translator of its names one of its own commands, or one every
     ;; UI has; a slot a command sets is the document's the view is drawn in
     ;; a source it is handed is not one of its own: designed as a document, the
     ;; two would be one source
     (for [k (sort (source-props (:props d))) :when (and (map? (:sources d)) (contains? (:sources d) k))]
       {:path (conj path :props k) :message "a source the view is handed has the name of one of its own (:sources): call one of them something else"})
     (when (contains? d :commands)
       (if-not (map? (:commands d))
         [{:path (conj path :commands) :message "must be a map of name -> {:doc :args :do}"}]
         (concat
          (mapcat (fn [[n c]] (check-command (conj path :commands n) n c nil)) (:commands d))
          (check-scoped-commands (conj path :commands) (:commands d)))))
     (when (contains? d :translators)
       (check-translators (conj path :translators) (:translators d)
                          (merge (app-commands) (when (map? (:commands d)) (:commands d)))))
     (when (and defs (contains? d :layout))
       (check-acceptors (conj path :layout) (:layout d) (merge defs {tag d})))
     (check-sources (conj path :sources) (:sources d))))))

;; ------------------------------------------------- a view, as a document
;;
;; A composite component is designed as what it most resembles: a document. Its
;; props become slots holding an example — for a view, the object in hand — so
;; the designer draws it live on that object, with every tool it has for
;; documents. What is the view's own (the type it presents, when it applies, its
;; place among the tabs, its props' declarations, the command it :accepts and the
;; sources holding its :args, the kind of value it :edits and the source holding
;; the edited one) rides along in :ui/view. Its own commands and translators are
;; the document's (:ui/commands, :ui/translators): designed, the view is the whole
;; UI, so what can be done inside it can be done on the canvas.
;; `view->doc` and `doc->view` are the two directions; the application's store reads and
;; writes ui/components/<tag>.edn through them under the name `view:<tag>`.

(def ^:private view-keys #{:presents :when :order :props :accepts :args :edits :value})

(def ^:private view-carried
  "What of a composite rides along in a view document's :ui/view as it is."
  [:presents :when :order :accepts :args :edits :value])

(defn- handed->prop
  "A view document's layout with each source the view is handed read as the prop
  again: a node's prop that names one of `handed` — one its component says is a
  source, or any but its name (:as) where the node is not a code component (a
  view, whose props are not at hand here) — becomes `[:prop k]`."
  [node handed]
  (if-not (and (vector? node) (keyword? (first node)))
    node
    (let [[tag props kids] (node-parts node)
          code? (contains? @registry tag)
          spec  (props-of tag)
          props (reduce-kv (fn [m k v]
                             (if (and (keyword? v) (handed v)
                                      (if code?
                                        (or (= :source k) (= :source (:type (get spec k))))
                                        (not= :as k)))
                               (assoc m k [:prop v])
                               m))
                           props props)]
      (into (if (seq props) [tag props] [tag]) (map #(handed->prop % handed) kids)))))

(defn view->doc
  "A composite component as a document to design: `[:prop k]` becomes `[:state
  k]`, each prop a slot holding the composite's :example of it. A prop that is a
  source (`{:type :source}`) is no slot: it is a source of the document by the
  prop's name, the composite's :example of it (a source, `{:query …}`) — so the
  view is drawn on rows as it is on an object."
  [tag d]
  (let [props   (if (map? (:props d)) (:props d) {})
        handed  (source-props props)
        ->state (fn [x] (walk/postwalk #(cond (not (prop-ref? %)) %
                                              (handed (second %)) (second %)
                                              :else [:state (second %)])
                                       x))
        given   (into {} (for [k handed :let [src (get (:example d) k)] :when (map? src)] [k src]))]
    (cond-> {:ui/title   (or (:title d) (name tag))
             :ui/view    (merge {:props props} (select-keys d view-carried))
             :ui/state   (into {} (for [k (keys props) :when (not (handed k))] [k (get (:example d) k)]))
             :ui/sources (merge (->state (if (map? (:sources d)) (:sources d) {})) given)
             :ui/layout  (->state (:layout d [:stack]))}
      (string? (:doc d)) (assoc :ui/doc (:doc d))
      (contains? d :commands)    (assoc :ui/commands (:commands d))
      (contains? d :translators) (assoc :ui/translators (:translators d)))))

(defn doc->view
  "The composite a view document stands for: its slots are the props (declared
  as :ui/view's :props say, a new one as a plain value; the object of a view
  that presents a type is always there), their values the example, `[:state k]`
  becomes `[:prop k]`. A prop :ui/view says is a source is the document's source
  of that name: the source is the example, and what names it in the layout names
  the prop."
  [doc]
  (let [view   (if (map? (:ui/view doc)) (:ui/view doc) {})
        handed (source-props (:props view))
        ->prop (fn [x] (walk/postwalk #(if (state-ref? %) [:prop (second %)] %) x))
        slots  (if (map? (:ui/state doc)) (:ui/state doc) {})
        slots  (apply dissoc slots handed)
        names  (cond-> (into (vec (keys slots)) (sort handed))
                 (and (:presents view) (not (contains? slots :object))) (conj :object))
        props  (into {} (for [k names]
                          [k (or (get-in view [:props k])
                                 (if (= k :object) {:type :object :required true} {:type :value}))]))
        sources (if (map? (:ui/sources doc)) (:ui/sources doc) {})
        example (into (into {} (for [[k v] slots :when (some? v)] [k v]))
                      (for [k handed :when (map? (get sources k))] [k (get sources k)]))
        sources (apply dissoc sources handed)]
    (cond-> {:props props :layout (handed->prop (->prop (:ui/layout doc [:stack])) handed)}
      (string? (:ui/doc doc))    (assoc :doc (:ui/doc doc))
      (string? (:ui/title doc))  (assoc :title (:ui/title doc))
      (:presents view)           (assoc :presents (:presents view))
      (:when view)               (assoc :when (:when view))
      (number? (:order view))    (assoc :order (:order view))
      (:accepts view)            (assoc :accepts (:accepts view))
      (:args view)               (assoc :args (:args view))
      (:edits view)              (assoc :edits (:edits view))
      (:value view)              (assoc :value (:value view))
      (seq example)              (assoc :example example)
      (seq sources)              (assoc :sources (->prop sources))
      (seq (:ui/commands doc))   (assoc :commands (:ui/commands doc))
      (seq (:ui/translators doc)) (assoc :translators (:ui/translators doc)))))

(defn- check-view
  "Problems in a document's :ui/view (a document that stands for a composite)."
  [doc]
  (when (contains? doc :ui/view)
    (let [view (:ui/view doc)]
      (if-not (map? view)
        [{:path [:ui/view] :message "must be a map: {:presents :when :order :props :accepts :args :edits :value}"}]
        (concat
         (for [k (keys view) :when (not (view-keys k))]
           {:path [:ui/view k] :message (str "unknown key (known: " (str/join " " (sort view-keys)) ")")})
         (when (and (contains? view :presents) (not (keyword? (:presents view))))
           [{:path [:ui/view :presents] :message "must be a presentation type (a keyword)"}])
         (when (and (:when view) (not (:presents view)))
           [{:path [:ui/view :when] :message "only a view that :presents a type has a :when"}])
         (when (and (contains? view :accepts) (not (or (accepted-command view) (accepted-type view))))
           [{:path [:ui/view :accepts] :message "must be a command's name (a keyword; {:command <name> :ui <document>} for a document's own), or {:type <presentation type>}"}])
         (when (and (contains? view :args) (not (accepted-command view)))
           [{:path [:ui/view :args] :message "only a view that :accepts a command has :args"}])
         (for [[arg src] (when (map? (:args view)) (:args view))
               :when (not (contains? (:ui/sources doc) src))]
           {:path [:ui/view :args arg] :message (str "names no source of the view: " (pr-str src))})
         ;; a source the view is handed is drawn, here, on an example of it
         (for [k (sort (source-props (:props view)))
               :when (not (map? (get (:ui/sources doc) k)))]
           {:path [:ui/view :props k]
            :message (str "a source the view is handed: to design the view give an example of it — a source named " k " in :ui/sources (saved as the view's :example)")})
         ;; what can be done inside a view is its own (:ui/commands and
         ;; :ui/translators here, its :commands and :translators as a composite);
         ;; types and components belong to the documents that use it
         (check-scoped-commands [:ui/commands] (:ui/commands doc))
         (for [k [:ui/types :ui/components] :when (contains? doc k)]
           {:path [k] :message "a view has none of its own: it belongs to the documents that use the view"}))))))

(defn- check-tables
  "A frame's named command tables (:ui/tables) and the panes that hold them: each
  a map of {:inherits [name ...] :commands {...} :translators [...]} whose commands
  and translators are checked as a document's are, and a pane's :table one of them."
  [doc library]
  (let [tables (:ui/tables doc)]
    (concat
     (cond
       (nil? tables) nil
       (not (and (map? tables) (every? keyword? (keys tables)) (every? map? (vals tables))))
       [{:path [:ui/tables] :message "must be a map of name -> {:inherits [name ...] :commands {...} :translators [...]}"}]
       :else
       (apply concat
              (for [[n t] tables]
                (concat
                 (for [k (keys t) :when (not (#{:doc :inherits :commands :translators} k))]
                   {:path [:ui/tables n k] :message "unknown key (known: :commands :doc :inherits :translators)"})
                 (for [i (:inherits t) :when (not (contains? tables i))]
                   {:path [:ui/tables n :inherits] :message (str "no table " i " in :ui/tables")})
                 (for [{:keys [path message]} (check-interaction {:ui/commands (:commands t) :ui/translators (:translators t)}
                                                                 library true)]
                   {:path (into [:ui/tables n (case (first path) :ui/commands :commands :ui/translators :translators (first path))]
                                (rest path))
                    :message message})))))
     (let [named (atom [])]
       (letfn [(walk [node]
                 (when (vector? node)
                   (let [[_ props] node]
                     (when (and (map? props) (contains? props :table)) (swap! named conj (:table props)))
                     (doseq [c (rest node)] (walk c)))))]
         (walk (:ui/layout doc)))
       (for [t (distinct @named) :when (not (and (keyword? t) (map? tables) (contains? tables t)))]
         {:path [:ui/layout] :message (str "a pane holds the table " (pr-str t) ", which is not in :ui/tables")})))))

(defn check
  "Every problem with a document -> [{:path [...] :message \"…\"} ...] (empty when
  it is well formed), composites expanded from `library` and the document's own.
  Queries are not run here; one that fails shows its error where its view would be."
  ([doc] (check doc nil))
  ([doc library]
   (let [{expanded :doc expansion :problems} (expand doc library)
         slots (if (map? (:ui/state doc)) (:ui/state doc) {})]
     (vec
      (concat
       (for [k (keys doc) :when (not (doc-keys k))]
         {:path [k] :message (str "unknown key (known: " (str/join " " (sort doc-keys)) ")")})
       (when (and (contains? doc :ui/title) (not (string? (:ui/title doc))))
         [{:path [:ui/title] :message "must be a string"}])
       (when (and (contains? doc :ui/doc) (not (string? (:ui/doc doc))))
         [{:path [:ui/doc] :message "must be a string"}])
       (when (and (contains? doc :ui/internal) (not (boolean? (:ui/internal doc))))
         [{:path [:ui/internal] :message "must be a boolean"}])
       (when (and (contains? doc :ui/exemplifies)
                  (not (and (sequential? (:ui/exemplifies doc)) (every? keyword? (:ui/exemplifies doc)))))
         [{:path [:ui/exemplifies] :message "must be a vector of the component tags this document is an example of"}])
       (when (and (contains? doc :ui/state)
                  (not (and (map? (:ui/state doc)) (every? keyword? (keys (:ui/state doc))))))
         [{:path [:ui/state] :message "must be a map of slot -> initial value"}])
       (check-slots doc)
       (when (and (contains? doc :ui/as-of)
                  (not (and (keyword? (:ui/as-of doc)) (contains? (:ui/state doc) (:ui/as-of doc)))))
         [{:path [:ui/as-of] :message "must name a slot of :ui/state: the one that holds the moment the document is drawn as of"}])
       (if-not (or (nil? (:ui/components doc)) (map? (:ui/components doc)))
         [{:path [:ui/components] :message "must be a map of tag -> {:doc :props :sources :layout}"}]
         (apply concat (for [[tag d] (:ui/components doc)]
                                (check-composite [:ui/components tag] tag d
                                                 (merge {} library (:ui/components doc))))))
       (check-sources [:ui/sources] (:ui/sources doc))
       (check-view doc)
       (check-interaction doc library)
       (check-tables doc library)
       expansion
       (cond
         (not (contains? doc :ui/layout)) [{:path [:ui/layout] :message "required"}]
         ;; a misused composite expands into nonsense: report it, not what follows from it
         (empty? expansion)
         (concat
          (check-node {:sources (:ui/sources expanded) :slots slots :holds (slot-types doc) :commands (commands-of doc library)}
                      [:ui/layout] (:ui/layout expanded))
          ;; a component's data comes from a node there is, that provides it
          (for [[k src] (:ui/sources expanded)
                :when (and (keyword? (:from src)) (keyword? (:relation src)))
                :let [node (named-node (:ui/layout expanded) (:from src))
                      rels (when node (:provides (@registry (first node))))]
                :when (not (contains? rels (:relation src)))]
            {:path [:ui/sources k (if node :relation :from)]
             :message (if node
                        (str (first node) " provides no " (:relation src) " (it provides: " (str/join " " (sort (keys rels))) ")")
                        (str "no node of the layout is named " (:from src) " (:as)"))})
          ;; a source fed from the state must name a slot there is
          (for [[k src] (:ui/sources expanded)
                i (when (sequential? (:inputs src)) (:inputs src))
                :when (and (state-ref? i) (not (contains? slots (second i))))]
            {:path [:ui/sources k :inputs] :message (str "no slot " (second i) " in :ui/state")})
          (for [[k src] (:ui/sources expanded)
                :when (and (state-ref? (:query src)) (not (contains? slots (second (:query src)))))]
            {:path [:ui/sources k :query] :message (str "no slot " (second (:query src)) " in :ui/state")}))))))))

(defn load-library
  "Read composite component sources ({tag-name EDN-text}) -> {tag definition}, leaving
  out any that fail to parse or check (as the server's store does)."
  [sources]
  (into {}
        (for [[n text] sources
              :let [tag (keyword n)
                    d   (try (parse text) (catch #?(:clj Exception :cljs :default) _ nil))]
              :when (and d (empty? (check-composite [:ui/components tag] tag d)))]
          [tag d])))

;; -------------------------------------------------------------------- drawing

(def esc "HTML-escape text." views/esc)

(defn attr-json
  "A value as JSON, escaped for an attribute: the same bytes wherever it is drawn
  (co.fwoar.moldable.json), so every attribute that holds JSON is written by this."
  [v]
  (esc (json/write v)))

(def ^:private object-ref? (fn [x] (and (vector? x) (= 2 (count x)) (= :object (first x)))))

(def ^:private clause-keys #{:find :with :in :where :keys :syms :strs})

(defn- format-clause
  "One :where clause, on one line where it fits; a long or / and / not form is
  broken after its head (and, for the -join forms, its variables)."
  [clause indent]
  (let [flat (g/print-form clause)
        pad  (apply str (repeat indent " "))]
    (if (or (<= (+ indent (count flat)) 78)
            (not (and (seq? clause) ('#{or or-join and not not-join} (first clause)))))
      (str pad flat)
      (let [[head & more] clause
            join? ('#{or-join not-join} head)
            start (str pad "(" head (when join? (str " " (g/print-form (first more)))))
            body  (if join? (rest more) more)]
        (str start "\n"
             (str/join "\n" (map #(format-clause % (+ indent 3)) body))
             ")")))))

(defn format-query
  "A Datalog query laid out for reading: each of :find, :in, … on its own line
  and each :where clause on its own. A query that is not a vector prints as it
  is. (What is sent back to be run is always the compact text.)"
  [q]
  (if-not (vector? q)
    (g/print-form q)
    (let [parts (reduce (fn [acc x]
                          (if (clause-keys x)
                            (conj acc [x])
                            (if (seq acc) (update acc (dec (count acc)) conj x) (conj acc [x]))))
                        [] q)]
      (str "["
           (str/join
            "\n "
            (for [[k & xs] parts]
              (if (= k :where)
                (str ":where\n" (str/join "\n" (map #(format-clause % 1) xs)))
                (str/join " " (map g/print-form (cons k xs))))))
           "]"))))

(defn- bind-sources
  "The sources with the state in: each `[:state slot]` input replaced by the
  slot's value, each `[:object x]` (x a ref or `[:state slot]`) by its entity and
  each `[:rules name]` by the rule set registered under that name (g/rules!),
  and :waiting [name ...] on a source one of whose inputs is still empty — it
  cannot run yet. An input written `[:optional input]` does not make its source
  wait: while it is empty the query is given nil for it, and says what that
  means itself — [(nil? ?chosen) ?none] [(= ?v ?chosen) ?same] [(or ?none ?same)]
  is \"that venue, or any while none is chosen\". (Not an or-join of the two
  tests: Datahike drops them without an error; `check` refuses one.)"
  [db sources state]
  (let [optional? (fn [i] (and (vector? i) (= 2 (count i)) (= :optional (first i))))
        bare  (fn [i] (if (optional? i) (second i) i))
        value (fn [i]
                (cond (optional? i)   (recur (second i))
                      ;; `[:rules name]`: a rule set an application registered (g/rules!)
                      (rules-ref? i)  (g/rule-set (second i))
                      (state-ref? i)  (object db (state (second i)))
                      (object-ref? i) (let [x (second i)]
                                        (object db (if (state-ref? x) (state (second x)) x)))
                      :else i))
        slot  (fn [i] (cond (optional? i) (recur (second i))
                            (state-ref? i) (second i)
                            (and (object-ref? i) (state-ref? (second i))) (second (second i))
                            :else :object))]
    (into {}
          (for [[k src] sources
                :let [;; a query held in a slot (`:query [:state :slot]`): what was typed
                      ;; there, read as data; until it reads as a query the source waits
                      held    (when (state-ref? (:query src))
                                (let [v (state (second (:query src)))
                                      text (when (some? v) (str (if (value? v) (subs v (count value-mark)) v)))
                                      q (when-not (str/blank? text)
                                          (try (edn/read-string {:readers {}} text)
                                               (catch #?(:clj Exception :cljs :default) _ nil)))]
                                  (when (or (vector? q) (map? q)) q)))
                      src     (cond-> src (state-ref? (:query src)) (assoc :query held))
                      ins     (vec (:inputs src))
                      waiting (vec (concat
                                    (when (and (contains? src :query) (nil? (:query src)))
                                      [(second (:query (get sources k)))])
                                    (for [i ins :when (and (not (optional? i)) (or (state-ref? i) (object-ref? i)) (nil? (value i)))]
                                      (slot i))))]]
            [k (cond-> (assoc src :inputs (mapv value ins)
                              ;; a rule set by its name, for whoever asks the source again (:follow)
                              :given (mapv (fn [i] (if (rules-ref? i) {"rules" (name (second i))} ::bound)) ins)
                              ;; the slots it reads and what each holds: a view says so in its heading
                              :slots (vec (for [i ins
                                                :let [i (bare i)]
                                                :when (or (state-ref? i) (and (object-ref? i) (state-ref? (second i))))
                                                :let [s (slot i) v (state s)]
                                                :when (some? v)]
                                            ;; (an object is called by its title, not its ref)
                                            [s v (let [e (object db v)]
                                                   (when (and (integer? e) (not (value? v)))
                                                     (:title (g/describe db e))))])))
                 (seq waiting) (assoc :waiting waiting))]))))

;; Capabilities. A component is handed what it may use and nothing else: there
;; is no graph, no document and no other component's data in what it receives.
;; A prop of type :source arrives as a *source handle* — the one way to read
;; that one source — and a prop of type :slot as a *slot handle*. Children are
;; drawn through `:draw`. Anything more a component must declare in `:needs`
;; when it registers, and is then granted that one capability (see `grant`).
;; So what a component can see is exactly what the document passes it.

(declare provided)

(defn live-name
  "What a live relation is called between the component that draws its hook and
  the script that fills it: the providing node's name and the relation."
  [from relation]
  (str (name from) "/" (name relation)))

(defn- component-source
  "The handle on a component's data: the same one way to read as a query's, with
  the rows the component gives. :live is the relation's `live-name` when its rows
  are made in the browser."
  [env source-name {:keys [from relation]}]
  (let [data (fn [] (provided env from relation))
        rows (fn [] (:rows (data)))
        ;; a plain value in a column given a presentation type is a presentation of it, as a query's is
        cell (fn [types i v]
               (let [type (nth types i nil) html (views/esc (str v))]
                 (if (and type (some? v) (not (coll? v))) (views/value-presentation type v html) html)))]
    {:name     source-name
     :from     from
     :relation relation
     :live     (when (:live? (data)) (live-name from relation))
     :text     (str (name relation) " of " (name from))
     :inputs   []
     :render   (fn [_ {:keys [types]}]
                 {:rows (count (rows))
                  :html (str "<table class=\"g-table\"><thead><tr>"
                             (apply str (for [c (:columns (data))] (str "<th>" (views/esc c) "</th>")))
                             "</tr></thead><tbody>"
                             (apply str (for [r (rows)]
                                          (str "<tr>" (apply str (map-indexed (fn [i v] (str "<td>" (cell types i v) "</td>")) r)) "</tr>")))
                             "</tbody></table>")})
     :cells    (fn [types] {:columns (:columns (data)) :rows (mapv (fn [r] (vec (map-indexed #(cell types %1 %2) r))) (rows))})
     :entities (fn [] [])
     :records  (fn [] {:columns (:columns (data)) :rows (rows)})
     :data     (fn [types & _]
                 {:columns (:columns (data))
                  :rows (mapv (fn [r]
                                (vec (map-indexed
                                      (fn [i v]
                                        (let [v (plain v) type (nth types i nil)]
                                          (if (and type (some? v) (not (coll? v)))
                                            {"object" (str v) "type" (name type) "value" true "text" v}
                                            v)))
                                      r)))
                              (rows))})
     :values   (fn [] (vec (distinct (remove #(or (nil? %) (coll? %)) (map first (rows))))))
     :strings  (fn [] (mapv str (vec (distinct (remove #(or (nil? %) (coll? %)) (map first (rows)))))))}))

(defn- source-handle
  "The capability to read one data source: its name and query (for showing), and
  functions that run it — never the graph it runs over. A source that is a
  component's data (:from) is read the same way (`component-source`)."
  [{:keys [snapshot] :as env} source-name {:keys [query inputs waiting from follow given] :as src}]
  (if from
    (component-source env source-name src)
  (let [text   (g/print-form query)
        inputs (vec inputs)
        col    (delay (views/first-column snapshot text inputs))]
    {:name      source-name
     ;; followed (co.fwoar.moldable.progress): the query and its inputs as a stream is
     ;; asked for them — an object by its ref, a rule set by its name
     :follow    (when (and follow (not waiting))
                  {"q"  text
                   "in" (vec (map (fn [x g]
                                    (cond (map? g) g
                                          (and (integer? x) (g/node? (:db snapshot) x)) (:ref (g/describe (:db snapshot) x))
                                          :else x))
                                  inputs (concat given (repeat ::bound))))})
     :query     query
     :text      text
     :inputs    inputs
     :slots     (:slots src)
     :waiting   waiting
     :render    (fn [view opts] (views/render snapshot text inputs view opts))
     :cells     (fn [types] (views/cells snapshot text inputs types))
     :entities  (fn [] (:entities @col))
     :records   (fn [] (views/records snapshot text inputs))
     :data      (fn [types & [order]] (views/data-cells snapshot text inputs types order))
     :view-data (fn [view opts] (views/view-data snapshot text inputs view opts))
     :values    (fn [] (:values @col))
     :strings   (fn [] (:strings @col))})))

(defn render-view
  "A source drawn in one of co.fwoar.moldable.views' views (\"table\" \"graph\" \"timeline\"
  \"tree\") -> {:html :rows}."
  [source view opts]
  ((:render source) view opts))

(defn view-data
  "A source's result as a port draws it in one of co.fwoar.moldable.views' views
  (\"graph\" \"timeline\"): see co.fwoar.moldable.views/view-data. A component's data
  (a source with no query) has none -> {\"problem\" text}."
  [source view opts]
  (if-let [f (:view-data source)]
    (f view opts)
    {"problem" (str "a " view " draws a query's result")}))

(defn cells
  "A source's result as HTML cells -> {:columns [...] :rows [[html ...] ...]}.
  `types`: a presentation type per column, for the plain values in it."
  ([source] (cells source nil))
  ([source types] ((:cells source) types)))

(defn data-cells
  "A source's result as data for a port -> {:columns [...] :rows [[cell ...] ...]}:
  an entity as its presentation, a plain value as itself (see
  co.fwoar.moldable.views/data-cells). `types` as for `cells`; with `order`
  ({:sort :desc :limit}) the rows a table so sorted shows, and :order, how it
  stands (a component's own data is not sorted: it answers no :order)."
  ([source] (data-cells source nil))
  ([source types] ((:data source) types))
  ([source types order] ((:data source) types order)))

(defn first-values
  "The plain values in a source's first column, each once."
  [source]
  ((:values source)))

(defn entities
  "The entities in a source's first column -> [{:eid :ref :title :pt} ...]."
  [source]
  ((:entities source)))

(defn- slot-handle
  "The capability to read one slot of the state: its name, its value, and the
  value drawn as a presentation when it is an object."
  [snapshot state slot type]
  (let [v (held (get state slot))]
    {:name    slot
     :value   v
     ;; the presentation type the document says the slot holds (:ui/slots), if it says
     :type    type
     ;; an object drawn as a presentation; a plain value has no page to link to
     :present (fn [] (when (and (string? v) (not (value? v))) (views/present snapshot v)))
     ;; the same object as data, for a port that draws it itself
     :presentation (fn [] (when (and (string? v) (not (value? v))) (views/presentation snapshot v)))}))

(defn view-figure
  "The frame every view component draws in: the figure a ```datalog block is
  (same classes, so the viewer hydrates it the same way), with the source's query
  and inputs alongside. `source` is the component's source handle and `body` is
  (fn [source]) -> HTML; a query that throws shows its error in the body's
  place, and a source still waiting for a slot of the state says so. opts:
  :title, :explorer (the view the \"open in explorer\" link uses; nil for no
  caption), :attrs (extra attributes, already escaped).

  Every view is a *panel* of the same anatomy, so that views side by side line
  up without anyone arranging it: a heading — the title and, beside it, what
  the view is of: each slot its source reads, with what the slot holds and a ✕
  that empties it — then the body, which is what scrolls, then the query, under
  a disclosure. A document does not put a slot's value above a view by hand."
  [{:keys [tag]} source {:keys [title explorer attrs]} body]
  (let [{:keys [text inputs waiting slots]} source
        article (fn [word] (if (re-find #"^[aeiouAEIOU]" (str word)) "an" "a"))
        html (if waiting
               (str "<p class=\"g-empty ui-waiting\">choose "
                    (str/join ", " (map #(str (article (name %)) " " (esc (name %))) waiting)) "</p>")
               (try (body source)
                    (catch #?(:clj Exception :cljs :default) e
                      (str "<span class=\"g-err mono\">query error: " (esc (or (ex-message e) (str e))) "</span>"))))]
    (str "<figure class=\"dl-block ui-view ui-" (name tag) "\" data-view=\"" (name tag) "\" data-source=\"" (esc (name (:name source))) "\""
         " data-q=\"" (esc text) "\" data-in=\"" (attr-json inputs) "\"" (when waiting " data-waiting=\"1\"")
         ;; a source followed: what a port asks again for it as it changes (co.fwoar.moldable.progress)
         (when-let [f (:follow source)] (str " data-follow=\"" (attr-json f) "\""))
         attrs ">"
         (when (or title (seq slots))
           (str "<header class=\"ui-view-head\">"
                (when title (str "<h3 class=\"ui-title\">" (esc title) "</h3>"))
                (apply str
                       (for [[slot v title] slots
                             :let [text (or (not-empty title) (if (value? v) (subs (str v) (count value-mark)) (str v)))]]
                         (str "<span class=\"ui-chip\" data-slot=\"" (esc (name slot)) "\"><span class=\"ui-chip-label\">" (esc (name slot))
                              "</span><span class=\"ui-chip-value\" title=\"" (esc text) "\">" (esc text) "</span>"
                              "<button class=\"ui-clear\" title=\"clear\" data-command=\"" (attr-json ["clear-slot" (name slot)])
                              "\">✕</button></span>")))
                "</header>"))
         "<div class=\"dl-out\">" html "</div>"
         (when (and explorer (not waiting) (:query source))
           (str "<figcaption class=\"mono\"><details><summary>datalog · " (esc (name (:name source))) "</summary>"
                "<pre><code>" (esc (format-query (:query source))) "</code></pre>"
                ;; filled in by the viewer when asked: a model's account of the query
                "<button class=\"dl-explain\" data-command=\"" (attr-json ["explain-view"]) "\">explain</button>"
                "<div class=\"dl-explanation\" hidden></div></details>"
                "<a class=\"dl-open\" href=\"" (esc (views/explorer-href text (map str inputs) explorer))
                "\">open in explorer →</a></figcaption>"))
         "</figure>")))

(declare grant draw)

(defn- first-value
  "The first value a source (a handle) holds, as text — an entity its ref — or
  nil where it has no row, waits, or cannot run."
  [source]
  (when-not (:waiting source)
    (let [row (try (first (:rows ((:records source)))) (catch #?(:clj Exception :cljs :default) _ nil))
          v   (first row)]
      (when (some? v) (str (if (map? v) (:ref v) v))))))

(defn- hand
  "A node's props as its component is handed them: a handle where one names a
  source or a slot, the entity where one names an object."
  [env tag props]
  (let [spec (props-of tag)]
    (into {}
          (for [[k v] props]
            [k (case (:type (spec k))
                 :source (source-handle env v (get (:sources env) v))
                 :slot   (slot-handle (:snapshot env) (:state env) v (get (slot-types (:doc env)) v))
                 ;; an object: a ref, or the one a slot holds
                 :object (if (and (vector? v) (= :state (first v)))
                           (let [held (get (:state env) (second v))]
                             (when (and (string? held) (not (value? held))) held))
                           v)
                 ;; text: as written, or the text a slot holds (a value, its mark dropped)
                 :string (cond
                           (state-ref? v)
                           (let [held (get (:state env) (second v))]
                             (when (some? held) (str (if (value? held) (subs held (count value-mark)) held))))
                           ;; the first value a source holds, as it is drawn
                           (source-ref? v)
                           (first-value (source-handle env (second v) (get (:sources env) (second v))))
                           :else v)
                 ;; a command: an argument written [:state slot] is what the slot holds
                 ;; (so a view's button can act on the object the view presents:
                 ;; [:change [:prop :object] …], the prop given as a slot)
                 :command (if (vector? v)
                            (into [(first v)] (map #(if (state-ref? %) (get (:state env) (second %)) %)) (rest v))
                            v)
                 v)]))))

(def ^:private own-options
  "The options of a drawing that are its own: what else it is given is for its
  capabilities (:given)."
  [:library :state :design? :designing? :cache :doc-key :cap-version :authority :stats :known-tokens :every-view? :versioned])

;; ------------------------------------------- what a drawing read, and its version
;;
;; A drawing is kept, or said by its token to be the one a caller holds, only while
;; it would be drawn the same. The graph, the state and the authority are in its
;; key (`cache-key`); what a capability answered — a page's text, a folder's
;; listing — is known only by asking. So what each node asked is noted with a
;; version of the answer (:versioned: a hash of it), and what was kept is reused only
;; where **asking the same again, of whoever draws now, gives the same versions**: a
;; reader who may not read a text is answered nil for it, and is not given what
;; another read. What cannot be asked again for less than drawing it costs, or
;; answers the same question differently (a search, the models, what is like what),
;; is not versioned, and a drawing that asked it is neither kept nor given a token.

(defn- join-reads
  "Two notes of what was read, as one: {:reads {[capability args] version}
  :unversioned? (something read has no version)}."
  [a b]
  (cond-> {:reads (into (or (:reads a) {}) (:reads b))}
    (or (:unversioned? a) (:unversioned? b)) (assoc :unversioned? true)))

(defn- noting-reads
  "`env` with what its capabilities are given wrapped to note what is asked of them
  (:noted), where whoever draws says how their answers are versioned: `versioned`,
  {:of #{the given functions whose answers are} :version (fn [x] -> text, a strong
  hash of an answer, or of data)}. Each question is asked once in a drawing
  (:answered), so a text read twice is one text throughout. A drawing told a
  :cap-version is versioned by that, and is left as it is."
  [{:keys [given cap-version design?] :as env} {:keys [of version] :as versioned}]
  (if (or (nil? versioned) (some? cap-version) design?)
    env
    (let [noted    (volatile! {})
          held     (volatile! {})
          answered (fn [[k args :as call]]
                     (or (get @held call)
                         (let [v   (apply (get given k) args)
                               out [v (version v)]]
                           (vswap! held assoc call out)
                           out)))
          unknown! (fn [] (vswap! noted assoc :unversioned? true))]
      (assoc env
             :noted     noted
             :answered  answered
             :versioned versioned
             ;; which there are to ask: a drawing given no texts is not one given some
             :askable   (into #{} (keep (fn [[k f]] (when (fn? f) k))) given)
             :given     (into {}
                              (for [[k f] given]
                                [k (cond
                                     (not (fn? f)) f
                                     (contains? of k)
                                     (fn [& args]
                                       (let [call  [k (vec args)]
                                             [v n] (try (answered call)
                                                        (catch #?(:clj Throwable :cljs :default) e
                                                          (unknown!)
                                                          (throw e)))]
                                         (vswap! noted assoc-in [:reads call] n)
                                         v))
                                     :else
                                     (fn [& args] (unknown!) (apply f args)))]))))))

(defn- noting
  "Run `f` -> [what it gave, what it read]: that is also part of what whatever
  `f` is run for has read."
  [env f]
  (if-let [noted (:noted env)]
    (let [outer @noted]
      (vreset! noted {})
      (try (let [v (f)] [v @noted])
           (finally (vreset! noted (join-reads outer @noted)))))
    [(f) nil]))

(defn- note-again!
  "Something kept is used in place of asking: what it read is read by its user too."
  [env reads]
  (when-let [noted (:noted env)] (vswap! noted join-reads reads)))

(defn- once-noted
  "What `cache` (a volatile map of this drawing's) holds under `k`, worked out by
  `f` the first time; what it read is noted for each that asks."
  [env cache k f]
  (if-let [[v reads] (get @cache k)]
    (do (note-again! env reads) v)
    (let [[v reads] (noting env f)]
      (vswap! cache assoc k [v reads])
      v)))

(defn- reads-stand?
  "Does asking again what was read give the same versions? (Where asking fails, no.)"
  [env {:keys [reads unversioned?]}]
  (and (not unversioned?)
       (every? (fn [[[k :as call] n]]
                 (and (contains? (:askable env) k)
                      (= n (try (second ((:answered env) call))
                                (catch #?(:clj Throwable :cljs :default) _ ::failed)))))
               reads)))

(defn- context
  "What a component is given besides its props: its tag, the way to draw a
  child, and each capability it declared it needs."
  [env tag]
  (into {:tag  tag
         :draw #(draw env %)
         ;; what is worked out once in a drawing, however often it is asked for
         :once (fn [k f] (once-noted env (:once env) k f))}
        (for [need (:needs (@registry tag))] [need (grant env need)])))

(defn- provided
  "The data a named node of the layout provides as `relation` -> {:columns :rows
  :live?}: asked of its component once per drawing, with what the component
  would be given to draw. Nothing where there is no such node or relation."
  [env from relation]
  (once-noted
   env (:provided env) [from relation]
   (fn []
     (let [node (named-node (:layout env) from)
           [tag props children] (when node (node-parts node))
           rel  (get-in (@registry tag) [:provides relation])]
       {:columns (vec (:columns rel))
        :live?   (boolean (:live rel))
        :rows    (if rel (vec ((:rows rel) (context env tag) (hand env tag props) children)) [])}))))

(defn- open-tags
  "The opening tags in a piece of HTML, in order -> a lazy seq of {:name :at (the
  index after the tag's name: where its attributes begin) :end (of its `>`)}.
  What a script or a style holds is passed over. Plain string code: it reads the
  same on the JVM and in a browser."
  [html]
  (let [n       (count html)
        letter? (fn [i] (let [c (platform/code-at html i)] (or (<= 97 c 122) (<= 65 c 90))))
        name?   (fn [i] (let [c (platform/code-at html i)] (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (= c 45))))]
    ((fn step [from]
       (lazy-seq
        (when-let [lt (str/index-of html "<" from)]
          (if-not (and (< (inc lt) n) (letter? (inc lt)))
            (step (inc lt))
            (let [at  (loop [i (inc lt)] (if (and (< i n) (name? i)) (recur (inc i)) i))
                  end (loop [i at quoted nil]
                        (if (>= i n)
                          n
                          (let [c (get html i)]
                            (cond quoted                  (recur (inc i) (when-not (= c quoted) quoted))
                                  (or (= c \") (= c \')) (recur (inc i) c)
                                  (= c \>)                i
                                  :else                   (recur (inc i) nil)))))
                  tag (str/lower-case (subs html (inc lt) at))
                  ;; nothing inside a script or a style is an element
                  on  (if (#{"script" "style"} tag)
                        (or (str/index-of html (str "</" tag) end) n)
                        end)]
              (cons {:name tag :at at :end end} (step (min n (inc on)))))))))
     0)))

(defn- attr-span
  "Where an attribute's value is in a tag's attributes (`html` from `at` to `end`)
  -> [start end] of what is between its quotes, or nil. (Looked for in the tag alone: in
  the whole text, an attribute a tag has not is looked for to the end of the document.)"
  [html at end attr]
  (let [tag  (subs html at end)
        open (str " " attr "=\"")]
    (when-let [i (str/index-of tag open)]
      (let [start (+ i (count open))]
        (when-let [close (str/index-of tag "\"" start)]
          [(+ at start) (+ at close)])))))

(defn identified
  "What a component drew, with the node's :id and :class on its main element:
  the first element `main` names — a tag (\"table\") or a class (\".ui-panel\") —
  or, where it names none or there is no such element, the first of all. The id
  takes the place of one the element has; the classes follow its own. Nothing
  drawn, nothing changed."
  [html main {:keys [id class]}]
  (let [id    (when (and (string? id) (seq id)) id)
        class (when (and (string? class) (seq class)) class)]
    (if-not (and (or id class) (string? html))
      html
      (let [tags  (open-tags html)
            cls   (when (and main (str/starts-with? main ".")) (subs main 1))
            is?   (fn [{:keys [name at end]}]
                    (if cls
                      (when-let [[a b] (attr-span html at end "class")]
                        (some #{cls} (str/split (subs html a b) #" ")))
                      (= name main)))
            found (or (when main (first (filter is? tags))) (first tags))]
        (if-not found
          html
          (let [{:keys [at end]} found
                ;; the class first (it is further along, or at the same place after the id)
                [a b]  (attr-span html at end "class")
                html   (cond (not class) html
                             a           (str (subs html 0 b) (when (< a b) " ") (esc class) (subs html b))
                             :else       (let [[_ ib] (attr-span html at end "id")
                                               ;; after an id the element begins with, else first
                                               here   (if (and ib (str/starts-with? (subs html at) " id=\"")) (inc ib) at)]
                                           (str (subs html 0 here) " class=\"" (esc class) "\"" (subs html here))))
                [ia ib] (attr-span html at end "id")]
            (cond (not id) html
                  ia       (str (subs html 0 ia) (esc id) (subs html ib))
                  :else    (str (subs html 0 at) " id=\"" (esc id) "\"" (subs html at)))))))))

(def ^:private void-elements
  "The elements that hold nothing, and so are never closed."
  #{"area" "base" "br" "col" "embed" "hr" "img" "input" "link" "meta" "source" "track" "wbr"})

(defn- top-tags
  "The opening tags of the elements at the top of a piece of HTML — those inside
  no other element of it — as `open-tags` gives them, in order. An element is
  inside the last one opened and not yet closed; a void element, one closed in its
  own tag (`/>`) and a script or a style hold none. Plain string code."
  [html]
  (let [closings (fn [from to]
                   (loop [i from n 0]
                     (let [at (str/index-of html "</" i)]
                       (if (and at (< at to)) (recur (+ at 2) (inc n)) n))))]
    (loop [tags (open-tags html) from 0 depth 0 out []]
      (if-let [{:keys [name at end] :as tag} (first tags)]
        (let [depth (max 0 (- depth (closings from (- at (count name) 1))))
              raw?  (contains? #{"script" "style"} name)
              leaf? (or raw? (contains? void-elements name)
                        (and (> end at) (= \/ (get html (dec end)))))]
          (recur (rest tags)
                 ;; (a script's text is not markup: read on from after its end)
                 (if raw?
                   (if-let [c (str/index-of html (str "</" name) end)] (+ c 2) (count html))
                   end)
                 (if leaf? depth (inc depth))
                 (cond-> out (zero? depth) (conj tag))))
        out))))

(defn- scoped-html
  "What a node drew, saying the views with a table of their own it is the drawing
  of (`scope`: innermost first): `data-scope=\"inner outer\"` on every element at
  the top of it — one, for a component that draws one element; each of them where
  it drew several side by side, so none is left outside the view. A presentation's
  views are read off the elements it is inside. An element that says views already
  (what an inner view drew, put elsewhere) says these after its own, each once.
  Nothing drawn, or no scope, nothing changed."
  [html scope]
  (if-not (and (seq scope) (string? html))
    html
    ;; (from the last to the first: what is put in moves nothing before it)
    (reduce (fn [html {:keys [at end]}]
              (if-let [[a b] (attr-span html at end "data-scope")]
                (let [has  (set (str/split (subs html a b) #" "))
                      more (remove has (map esc scope))]
                  (str (subs html 0 b) (apply str (map #(str " " %) more)) (subs html b)))
                (str (subs html 0 at) " data-scope=\"" (esc (str/join " " scope)) "\"" (subs html at))))
            html
            (reverse (top-tags html)))))

(defn- presented-objects
  "The objects the views `node` is the drawing of present (`record-presents`), as
  data -> [presentation ...], the innermost view's first, each object once; nil
  for none. An object there is no such entity of is no presentation."
  [env node]
  (when-let [ps (seq (record-presents node))]
    (not-empty
     (into [] (comp (keep (fn [{:keys [object type]}]
                            (let [v (if (state-ref? object) (get (:state env) (second object)) object)]
                              (cond
                                (not (string? v)) nil
                                (value? v) {"object" (subs v (count value-mark)) "type" (name type) "value" true}
                                :else (views/presentation (:snapshot env) v)))))
                    (distinct))
           ps))))

(defn- presented-html
  "What a node drew, saying what it is a presentation of as a whole
  (`presented-objects`): `data-presents` on every element at the top of it, a JSON
  list of [object type also value?], the innermost view's first. Its name is not a
  presentation's own (`data-pt`): a region is asked only where nothing inside it
  answers (co.fwoar.moldable.client/presentations-around)."
  [html env node]
  (if-let [ps (when (string? html) (presented-objects env node))]
    (let [said (attr-json (mapv (fn [p] [(get p "object") (get p "type") (vec (get p "also")) (boolean (get p "value"))]) ps))]
      (reduce (fn [html {:keys [at]}]
                (str (subs html 0 at) " data-presents=\"" said "\"" (subs html at)))
              html
              (reverse (top-tags html))))
    html))

(def ^:private gadget-attributes
  "The attributes by which an element names the command it runs (as the browser's
  command loop reads them: co.fwoar.moldable.client/enablement!)."
  ["data-command" "data-value-command" "data-form-command" "data-submit-command" "data-accept-command"])

(defn- attr-names
  "The names of a tag's attributes (`html` from `at` to `end`) -> a set. What is
  between quotes is a value, whatever it says. Plain string code."
  [html at end]
  (loop [i at quoted nil from -1 acc #{}] ; from: where the name being read began, or -1
    (let [c    (when (< i end) (get html i))
          done (fn [] (if (< -1 from i) (conj acc (subs html from i)) acc))]
      (cond
        (nil? c)                         (done)
        quoted                           (recur (inc i) (when-not (= c quoted) quoted) -1 acc)
        (or (= c \") (= c \'))           (recur (inc i) c -1 acc)
        (or (= c \space) (= c \newline) (= c \tab) (= c \/))
        (recur (inc i) nil -1 (done))
        (= c \=)                         (recur (inc i) nil -1 (done))
        :else                            (recur (inc i) nil (if (neg? from) i from) acc)))))

(defn named-command
  "The command a gadget's attribute names — the first of the JSON array it holds,
  as `attr-json` wrote it — or nil."
  [value]
  (let [open "[&quot;"]
    (when (str/starts-with? value open)
      (when-let [close (str/index-of value "&quot;" (count open))]
        (subs value (count open) close)))))

(defn- unescaped
  "An attribute's value as `esc` wrote it, what it did undone."
  [v]
  (-> v (str/replace "&quot;" "\"") (str/replace "&lt;" "<") (str/replace "&gt;" ">") (str/replace "&amp;" "&")))

(defn- written-command
  "The command a gadget's attribute holds, as written ([name arg ...], as
  `attr-json` wrote it), or nil."
  [value]
  (let [c (try (platform/read-json (unescaped value))
               (catch #?(:clj Exception :cljs :default) _ nil))]
    (when (and (vector? c) (string? (first c))) c)))

(defn- gadget-commands
  "The commands the gadgets drawn in `html` name, each as written -> a seq of
  [name arg ...]."
  [html]
  (when (and (string? html) (str/includes? html "-command=\""))
    (for [{:keys [at end]} (open-tags html)
          attr gadget-attributes
          :let [[a b] (attr-span html at end attr)
                c     (when a (written-command (subs html a b)))]
          :when c]
      c)))

(defn gadget-objects
  "The objects a drawing's gadgets give the commands of `table` whose :when asks
  about one (\"about\") -> their keys (`interact/about`, asked of each command as
  written), distinct, in order: what such a command is answered for with the
  drawing (`enabled-commands`'s refs), as the browser asks about what the gadgets
  on the page give. A drawing is HTML, or a pane tree: its islands' HTML and its
  gadgets' commands (\"activate\", \"value-changed\", \"file\"). Nil where no
  command asks about an object."
  [table drawing]
  (let [cmds (get table "commands")]
    (when (some #(and (map? %) (get % "about")) (vals cmds))
      (->> (tree-seq coll? seq drawing)
           (mapcat (fn [x]
                     (cond (string? x) (gadget-commands x)
                           (map? x)    (keep #(let [c (get x %)] (when (and (vector? c) (string? (first c))) c))
                                             ["activate" "value-changed" "file"]))))
           (keep (fn [[n & supplied]]
                   (let [c (get cmds n)]
                     (when (and (map? c) (get c "about"))
                       (interact/about c supplied nil nil)))))
           distinct
           vec))))

(defn drawn-objects
  "The objects a pane, or a piece of HTML, could have something asked of it about
  -> their keys, distinct, in order: what is presented in it (a plain value with
  its mark), and what its gadgets give their commands. What a port asks about once
  a view is made apart from its UI (`applicable`'s refs) — more than is needed, as
  what is no object of a command's is no answer."
  [drawing]
  (->> (tree-seq coll? seq drawing)
       (mapcat (fn [x]
                 (cond
                   (string? x) (mapcat #(filter string? (rest %)) (gadget-commands x))
                   (map? x)
                   (concat (when (and (string? (get x "object")) (contains? x "type"))
                             [(if (get x "value") (str value-mark (get x "object")) (get x "object"))])
                           (mapcat #(let [c (get x %)] (when (and (vector? c) (string? (first c))) (filter string? (rest c))))
                                   ["activate" "value-changed" "file"])))))
       (remove str/blank?)
       distinct
       vec))

(defn disabled-html
  "What a node drew, every gadget in it that names a command of `off` (the names
  of the commands that are not enabled: co.fwoar.moldable.interact/disabled)
  drawn disabled — or, given `off?` (the attribute's value as written -> whether
  its command, as written, may not be run: one whose :when asks about the object
  the gadget gives is answered for that object), each gadget `off?` says, `off`
  then the names worth looking for — — exactly the marks the browser's command loop puts on one
  (co.fwoar.moldable.client/enablement!), so the loop takes them away again when
  the command comes to apply: `data-command-disabled`, `aria-disabled=\"true\"`,
  the class `ui-disabled` and, on a control, `disabled` — and where `off?` says why
  (it answers with the words, `interact/hint`: facts#1c19c138), `data-command-hint`
  and, where it has none, a `title` saying it. An element drawn only for a command's
  sake (`data-when-command`, a toolbar's item) is marked as any gadget is — it is
  hidden only where the session may not run its command at all (`shown-html`). One a
  component drew disabled, or that is marked already, is left as it is. Nothing drawn, or nothing disabled, nothing
  changed."
  ([html off] (disabled-html html off (let [off (set off)] #(contains? off (named-command %)))))
  ([html off off?]
  (if-not (and (seq off) (string? html)
               ;; (most of what is drawn names no disabled command: do not walk it)
               (some #(str/includes? html (str "-command=\"[&quot;" % "&quot;")) off))
    html
    (let [parts (reduce
                 (fn [{:keys [from out] :as acc} {:keys [name at end]}]
                   (let [names (attr-names html at end)]
                     (if-let [why (and (not (names "data-command-disabled"))
                                       (not (names "disabled"))
                                       (some (fn [attr]
                                               (when-let [[a b] (attr-span html at end attr)]
                                                 (off? (subs html a b))))
                                             gadget-attributes))]
                       (let [close (if (and (> end at) (= \/ (get html (dec end)))) (dec end) end)
                             cls   (attr-span html at end "class")
                             marks (str " data-command-disabled=\"\""
                                        (when-not (names "aria-disabled") " aria-disabled=\"true\"")
                                        (when-not cls " class=\"ui-disabled\"")
                                        (when (#{"button" "input" "select" "textarea"} name) " disabled")
                                        ;; what would enable it (facts#1c19c138)
                                        (when (string? why)
                                          (str " data-command-hint=\"" (esc why) "\""
                                               (when-not (names "title") (str " title=\"" (esc why) "\"")))))]
                         {:from close
                          :out  (if cls
                                  (-> out
                                      (conj (subs html from (second cls)))
                                      (conj (if (= (first cls) (second cls)) "ui-disabled" " ui-disabled"))
                                      (conj (subs html (second cls) close))
                                      (conj marks))
                                  (-> out (conj (subs html from close)) (conj marks)))})
                       acc)))
                 {:from 0 :out []}
                 (open-tags html))]
      (apply str (conj (:out parts) (subs html (:from parts))))))))

(defn- bare-attr
  "Where a tag (`html` from `at` to `end`) says the attribute `attr` with no value
  (`hidden`) -> [from to], or nil. What is between quotes is a value, whatever it
  says; an attribute given a value is not it. Plain string code."
  [html at end attr]
  (loop [i at quoted nil from -1] ; from: where the name being read began, or -1
    (let [c    (when (< i end) (get html i))
          hit? (fn [] (and (< -1 from i) (= attr (subs html from i))))]
      (cond
        (nil? c)                         (when (hit?) [from i])
        quoted                           (recur (inc i) (when-not (= c quoted) quoted) -1)
        (or (= c \") (= c \'))           (recur (inc i) c -1)
        (or (= c \space) (= c \newline) (= c \tab) (= c \/))
        (if (hit?) [from i] (recur (inc i) nil -1))
        (= c \=)                         (recur (inc i) nil -1)
        :else                            (recur (inc i) nil (if (neg? from) i from))))))

(defn shown-html
  "What was drawn, every element in it that is there for a command's sake alone
  (`data-when-command`, the command's name: a toolbar's item) hidden or shown as
  `hide?` says of its command — (fn [name]) -> true: it is hidden; false: it is
  shown; nil: it is left as it was drawn — which is what the browser's command
  loop does with one (co.fwoar.moldable.client/enablement!: `hidden` where the
  command is not enabled), so that loop finds nothing to change on arrival.
  Nothing drawn, or nothing of the kind in it, nothing changed. Plain string code."
  [html hide?]
  (if-not (and (string? html) (str/includes? html "data-when-command=\""))
    html
    (let [parts (reduce
                 (fn [{:keys [from out] :as acc} {:keys [at end]}]
                   (let [[a b]  (attr-span html at end "data-when-command")
                         ;; (the name as written, what `esc` did to it undone)
                         hide   (when a (hide? (unescaped (subs html a b))))
                         hidden (when (some? hide) (bare-attr html at end "hidden"))]
                     (cond
                       (or (nil? hide) (= hide (some? hidden))) acc
                       ;; hidden where it was not: said first, as a component says it
                       hide {:from at :out (-> out (conj (subs html from at)) (conj " hidden"))}
                       ;; shown: the attribute, and the space before it, are gone
                       :else {:from (second hidden)
                              :out  (conj out (subs html from (dec (first hidden))))})))
                 {:from 0 :out []}
                 (open-tags html))]
      (apply str (conj (:out parts) (subs html (:from parts)))))))

(defn- disabled-commands
  "What a drawing draws disabled, for a document in a state drawn for a session:
  {:names the commands that may not be run (co.fwoar.moldable.interact/disabled
  over its table, the session's operations — `*operations*` — and its commands'
  :when answered for the state), by name, sorted; :off? (fn [attribute value]):
  whether the command a gadget names, as written, may not be run — asked of
  `interact/enabled?` as the browser's command loop asks it, so one whose :when
  asks about the object the gadget gives is answered for that object (ticket
  61dd39a1); :looks the names `disabled-html` looks for; :reads what of the state
  the answers about objects read}. All but :off? is what a kept drawing is the
  drawing of (`cache-key`)."
  [snapshot doc state library]
  (let [tbl    (table doc (:db snapshot) library)
        off    (interact/disabled {:table tbl :tested {"commands" (enabled-commands snapshot doc state library)}})
        cmds   (into {} (for [[n c] (commands-of doc library) :when (and (map? c) (when-about c))] [(plain n) c]))
        held   (plain state)
        answer (delay (:answer (command-answerer snapshot doc state)))
        answer-for (memoize (fn [n k] ((force answer) (get cmds n) [k])))
        off-set (set off)
        ;; (why one may not be run: what the drawing says on it)
        why    (fn [n] (or (interact/hint {:table tbl} n) true))]
    {:names off
     ;; those the session may not run for want of an operation: what is drawn for a
     ;; command's sake alone is hidden for them, and drawn disabled, saying why, for
     ;; the rest (facts#6caa95e8) — and a toggle that does not apply, whose twin
     ;; stands in its place (co.fwoar.moldable.command-views)
     :withheld (interact/hidden {:table tbl} off-set (command-views/toggles tbl))
     :looks (vec (sort (into off-set (keys cmds))))
     :reads (vec (sort-by str (distinct
                               (for [c (vals cmds)
                                     s (concat (keep #(when (state-ref? %) (second %)) (:inputs (:when c)))
                                               (keep #(let [k (when (vector? %) (nth % 2 nil))] (when (map? k) (:slot k))) (:args c)))]
                                 [s (get state s)]))))
     :off?  (fn [v]
              (let [n (named-command v)]
                (cond (nil? n)           false
                      (contains? off-set n) (why n)
                      (contains? cmds n)
                      (if-let [[_ & supplied] (written-command v)]
                        (let [k (interact/about (get-in tbl ["commands" n]) supplied nil held)]
                          (if (interact/enabled? {:table tbl :state held
                                                  :tested {"commands" (if k {n (answer-for n k)} {})}}
                                                 n supplied nil)
                            false
                            (why n)))
                        false)
                      :else false)))}))

(defn- scoped-pane
  "A node's pane, every presentation in it ({\"object\" \"type\" …}: a cell, an
  item, a value) saying the views with a table of their own it is drawn inside
  (\"views\", innermost first): `scope` after those it already names — a pane has
  no elements to read them off, so the presentation carries them to the port."
  [pane scope]
  (if (empty? scope)
    pane
    (walk/postwalk (fn [x]
                     (if (and (map? x)
                              (or (and (contains? x "object") (contains? x "type"))
                                  ;; an HTML island: its presentations are in its
                                  ;; markup, where no key can be put on them, so the
                                  ;; pane says the views for them all
                                  (and (contains? x "tag") (string? (get x "html")))
                                  ;; a view left pending (`inspect-pane`): what is made
                                  ;; of it later is drawn inside them too (`scoped-view`)
                                  (contains? x "pending")))
                       (assoc x "views" (into (vec (get x "views")) (remove (set (get x "views"))) scope))
                       x))
                   pane)))

(defn scoped-view
  "A view an inspector's pane left pending, made since (`view-drawing`'s :pane),
  put inside the views with a table of their own the inspector is drawn in:
  `entry` is the view as the inspector's pane listed it, whose \"views\" say
  which — so a gesture in it runs what it would have run, had the view been made
  with the inspector."
  [made entry]
  (scoped-pane made (vec (get entry "views"))))

(defn make-output-cache
  "Create a retained CLIM output-record cache for incremental redisplay across
  redraws of UI documents and pane trees."
  []
  (atom {:order [] :buckets {}}))

(defn- diff-map
  "Entries in `after` that differ from or were absent in `before`."
  [before after]
  (when (and (map? after) (seq after))
    (let [changed (persistent!
                   (reduce-kv (fn [acc k v]
                                (if (and before (= v (get before k ::missing)))
                                  acc
                                  (assoc! acc k v)))
                              (transient {})
                              after))]
      (when (seq changed) changed))))

(defn- carry-descendants!
  "Retain cached descendant records under `uid` from `prev-records` in
  `next-records` when `uid` itself is reused on a cache hit."
  [next-records prev-records uid]
  (let [prefix (str uid ".")]
    (doseq [[k v] prev-records
            :when (and (not= k uid)
                       (or (= uid "root") (str/starts-with? k prefix)))]
      (vswap! next-records assoc k v))))

(defn- begin-redisplay
  "Start an incremental redisplay session over `cache` for `[mode doc-key]`."
  [cache mode doc-key stats]
  {:prev-records (get-in @cache [:buckets [mode doc-key]] {})
   :next-records (volatile! {})
   :stats        stats})

(defn- end-redisplay!
  "Commit the output records recorded during a redisplay session into `cache`,
  retaining at most 32 document buckets."
  [cache mode doc-key env]
  (when (and cache (:next-records env))
    (let [bucket  [mode doc-key]
          records @(:next-records env)]
      (swap! cache
             (fn [{:keys [order buckets]}]
               (let [order   (into [] (remove #{bucket}) order)
                     order   (conj order bucket)
                     evict   (when (> (count order) 32) (first order))
                     order   (if evict (subvec order 1) order)
                     buckets (cond-> (assoc buckets bucket records)
                               evict (dissoc evict))]
                 {:order order :buckets buckets}))))))

(defn- cached-eval
  "Evaluate `compute-fn` for expanded `node`, reusing its retained record in
  `env` when `cache-key` matches and replaying recorded side effects
  (`:regions`), and what it read of the capabilities stands (`reads-stand?`).

  `as` says which drawing of the node this is, where a node has more than one in
  a redisplay: its pane (\"#pane\") beside its HTML. A component that makes its
  pane may take a child's pane and draw the same child too (`:standoff` reads the
  text drawn before the document it marks); kept under one name, whichever was
  made last answered for both the next time — a child's HTML where its pane was
  asked for."
  ([env node compute-fn] (cached-eval env node nil compute-fn))
  ([env node as compute-fn]
   (if-not (:next-records env)
     (compute-fn)
     (let [k   (cache-key env node)
           uid (:ui/uid (meta node))
           rid (if as (str uid as) uid)]
       (if-not k
         (do (when-let [s (:stats env)] (swap! s update :uncacheable (fnil inc 0)))
             (compute-fn))
         (let [prev (get (:prev-records env) rid)]
           (if (and prev (= k (:key prev)) (reads-stand? env (:reads prev)))
             (do
               (note-again! env (:reads prev))
               (when-let [s (:stats env)] (swap! s update :hits (fnil inc 0)))
               (when (seq (:regions prev))
                 (vswap! (:regions env) merge (:regions prev)))
               (vswap! (:next-records env) assoc rid prev)
               (carry-descendants! (:next-records env) (:prev-records env) uid)
               (:value prev))
             (let [r0  (when-let [r (:regions env)] @r)
                   [val reads] (noting env compute-fn)
                   dr  (when-let [r (:regions env)] (diff-map r0 @r))]
               (if (:unversioned? reads)
                 (when-let [s (:stats env)] (swap! s update :uncacheable (fnil inc 0)))
                 (do (when-let [s (:stats env)] (swap! s update :misses (fnil inc 0)))
                     (vswap! (:next-records env) assoc rid {:uid uid :key k :value val :regions dr :reads reads})))
               val))))))))

(defn- draw
  "Draw a node. `env` is the framework's own (the graph, the bound sources, the
  state, the library); the component sees none of it — only its props, with
  handles where they name a source or a slot, and a context of `:tag`, `:draw`
  and whatever it declared it needs."
  [env node]
  (cached-eval
   env node
   (fn []
     (let [[tag props children] (node-parts node)
           {:keys [render kind main]} (@registry tag)
           ;; the views with a table of their own this is drawn inside, innermost
           ;; first: what it draws elsewhere (a :region) says them
           env    (cond-> env (seq (record-scope node)) (update :views #(into (vec (record-scope node)) %)))
           html   (-> (identified (render (context env tag) (hand env tag props) children) main props)
                      (scoped-html (record-scope node))
                      (presented-html env node)
                      (disabled-html (some-> (:disabled env) deref :looks) (some-> (:disabled env) deref :off?))
                      ;; and what is there for a command's sake alone is shown or
                      ;; hidden as the command stands — where the session is known:
                      ;; where nobody says what it may do, such an element stays as
                      ;; its component drew it (a gated one hidden) for the command
                      ;; loop to show
                      (cond-> (some? *operations*)
                        (shown-html (let [held (or (some-> (:disabled env) deref :withheld) #{})]
                                      (fn [command] (contains? held command))))))
           ;; an invisible component can still be seen, picked and moved where a UI is designed
           html   (if (and (:design? env) (= :behaviour kind))
                    (str "<span class=\"ui-behaviour-badge mono\">" (esc (name tag)) "</span>" html)
                    html)
           {:ui/keys [path] at-tag :ui/tag} (meta node)]
       ;; for a designer: each node of the document's own layout in a box that says
       ;; which node it is
       (if (and (:design? env) path)
         (str "<div class=\"ui-node\" data-path=\"" (str/join "," path) "\" data-tag=\"" (esc (name at-tag)) "\">" html "</div>")
         html)))))

(defn- instance
  "One more node — an instance of a composite chosen while drawing, as the
  inspector's views are — expanded from the library, its sources bound to the
  state -> {:problems [...]} or {:env :layout}: what to draw it with, and what."
  [{:keys [snapshot state library] :as env} node]
  (let [{:keys [doc problems]} (expand {:ui/layout node} library)
        problems (or (seq problems)
                     (seq (check-node {:sources (:ui/sources doc) :slots state
                                       :commands (commands-of (:doc env) library)}
                                      [] (:ui/layout doc))))]
    (if problems
      {:problems problems}
      {:env    (-> (dissoc env :next-records :prev-records :known-tokens)
                   (assoc :design? false :sources (bind-sources (:db snapshot) (:ui/sources doc) state)
                          :layout (:ui/layout doc) :provided (volatile! {}) :once (volatile! {})))
       :layout (:ui/layout doc)})))

(defn- draw-instance
  "Draw one more node (see `instance`). A node with problems draws as their list."
  [env node]
  (let [{:keys [problems layout] env' :env} (instance env node)]
    (if problems
      (str "<div class=\"ui-problems\"><ul>"
           (apply str (for [{:keys [path message]} problems]
                        (str "<li><code>" (esc (str/join " " (map pr-str path))) "</code> — " (esc message) "</li>")))
           "</ul></div>")
      (draw env' layout))))

(defn problems-html
  "The list of a document's problems, drawn in the UI's place."
  [problems]
  (str "<div class=\"ui-problems\"><p>This UI document has problems:</p><ul>"
       (apply str (for [{:keys [path message]} problems]
                    (str "<li><code>" (esc (str/join " " (map pr-str path))) "</code> — " (esc message) "</li>")))
       "</ul></div>"))

(defn render
  "Draw a document over a graph snapshot ({:db :schema …}; nil when the caller has
  no graph authority) -> {:title :html :problems :state :regions}. opts: :library (the
  composite components available besides the document's own), :state (slot ->
  value, over the document's initial ones), :design? (wrap each node of the
  document's layout in a box carrying its path, for the designer's canvas),
  :cache (retained output-record cache from `make-output-cache`), and what says
  whether a drawing that asked a capability may be kept: :cap-version (one version
  of all they answer: whoever draws holds the answers) or :versioned (how each
  answer is versioned, so that what was kept is reused only while asking again
  answers the same: `noting-reads`). A document
  with problems draws as the list of them, not as a partial UI."
  ([snapshot doc] (render snapshot doc nil))
  ([snapshot doc {:keys [library design? cache doc-key cap-version authority stats versioned] given :state :as opts}]
   (let [state    (state doc given)
         problems (into (check doc library) (as-of-problems doc state snapshot))
         title    (if (string? (:ui/title doc)) (:ui/title doc) "Untitled UI")
         regions  (volatile! {})
         html     (str "<div class=\"ui-root\">"
                     (cond
                       (seq problems)  (problems-html problems)
                       (nil? snapshot) "<p class=\"g-empty\">the graph is not available here</p>"
                       :else (let [{expanded :doc} (expand doc library)
                                   dkey (or doc-key [(hash doc) (platform/identity-token library)])
                                   auth (if (contains? opts :authority) authority g/*granted*)
                                   base {:snapshot snapshot
                                         ;; what whoever draws passed for the capabilities (:text, :search …)
                                         :given    (apply dissoc opts own-options)
                                         :layout   (:ui/layout expanded)
                                         :provided (volatile! {})
                                         :once     (volatile! {})
                                         :regions  regions
                                         :pages    (volatile! {})
                                         :state    state
                                         :design?  design?
                                         :doc      doc
                                         ;; the commands a gadget is drawn disabled for (asked once, when first drawn)
                                         :disabled (delay (disabled-commands snapshot doc state library))
                                         :doc-key  dkey
                                         :cap-version cap-version
                                         :authority auth
                                         :library  (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
                                         :sources  (bind-sources (:db snapshot) (:ui/sources expanded) state)}
                                   base (noting-reads base versioned)
                                   env  (if (and cache (not design?))
                                          (merge base (begin-redisplay cache :html dkey stats))
                                          base)
                                   out  (draw env (:ui/layout expanded))]
                               (when (and cache (not design?))
                                 (end-redisplay! cache :html dkey env))
                               out))
                     "</div>")]
     {:title    title
      :problems problems
      :state    state
      :html     html
      ;; what its :region components drew, by the place each names
      :regions  @regions})))

(defn- split-record-parts
  "Split container HTML rendered with null-delimited sentinel markers
  (`\\u0000MREC:<i>\\u0000`) into alternating HTML fragments and {\"child\" i}
  references, or nil when any child index is absent or duplicated."
  [html n]
  (let [prefix "\u0000MREC:"
        plen   (count prefix)]
    (loop [from 0 seen #{} acc (transient [])]
      (if-let [at (str/index-of html prefix from)]
        (when-let [end (str/index-of html "\u0000" (+ at plen))]
          (let [idx-s (subs html (+ at plen) end)
                idx   (parse-long idx-s)]
            (when (and (integer? idx) (<= 0 idx) (< idx n) (not (contains? seen idx)))
              (let [before (subs html from at)
                    acc    (cond-> acc (pos? (count before)) (conj! before))]
                (recur (inc end) (conj seen idx) (conj! acc {"child" idx}))))))
        (when (= (count seen) n)
          (let [tail (subs html from)]
            (persistent! (cond-> acc (pos? (count tail)) (conj! tail)))))))))

(defn- record-token
  "What names one drawing of a node, for whoever holds it to say so: made of the
  node's cache key and of the versions of what it read (`reads`, what `noting` gave
  of it), so it is the same exactly while the server would reuse it. nil where the
  node cannot be kept, or read what has no version."
  [env node reads]
  (when-not (:unversioned? reads)
    (when-let [k (cache-key env node)]
      (cond-> (str (hash k) ":" (hash (vec (reverse k))))
        (seq (:reads reads))
        (str ":" ((:version (:versioned env)) (vec (sort-by pr-str (:reads reads)))))))))

(defn- draw-record
  "Draw an expanded node into a structured CLIM output-record tree, splitting pure
  container wrappers into \"parts\" + \"children\". Where nothing is kept (no
  cache), an entry matching `known-tokens` is a {\"reuse\" true} stub and its
  subtree is not drawn. Where records are kept they are kept whole: the cache is
  every client's, and a stub says what one client held (ticket:950f4105) — there
  `strip-known` makes the stubs, of what was read from the cache, for the client
  asking."
  [env node]
  (let [[tag props children] (node-parts node)
        {:keys [render kind main]} (@registry tag)
        uid      (:ui/uid (meta node))
        ;; (what it reads is known once it is drawn: where that is noted, so is its token)
        tok      (when-not (:noted env) (record-token env node nil))
        region?  (:region? (:ui/deps (meta node)))
        ;; (a region's replay is what a cache keeps, so without one a region is drawn)
        known?   (and uid tok (not (:next-records env)) (not region?)
                      (= tok (get (:known-tokens env) uid)))
        apply-id (fn [html]
                   (let [h (-> (identified html main props) (scoped-html (record-scope node)) (presented-html env node))
                         h (if (and (:design? env) (= :behaviour kind))
                             (str "<span class=\"ui-behaviour-badge mono\">" (esc (name tag)) "</span>" h)
                             h)
                         {:ui/keys [path] at-tag :ui/tag} (meta node)]
                     (if (and (:design? env) path)
                       (str "<div class=\"ui-node\" data-path=\"" (str/join "," path) "\" data-tag=\"" (esc (name at-tag)) "\">" h "</div>")
                       h)))]
    (if known?
      {"uid" uid "token" tok "reuse" true}
      (let [make (fn []
                   (let [container? (and (= :container kind) (not (#{:region :standoff} tag)) (seq children))
                         parts      (when container?
                                      (let [idx  (volatile! -1)
                                            sctx (assoc (context env tag)
                                                        :draw (fn [_] (str "\u0000MREC:" (vswap! idx inc) "\u0000")))]
                                        (try
                                          (let [skeleton (apply-id (render sctx (hand env tag props) children))]
                                            (when (= (inc @idx) (count children))
                                              (split-record-parts skeleton (count children))))
                                          (catch #?(:clj Exception :cljs :default) _ nil))))]
                     (if parts
                       {"uid"      uid
                        "tag"      (name tag)
                        "kind"     (name kind)
                        "parts"    parts
                        "children" (mapv #(draw-record env %) children)}
                       {"uid"  uid
                        "tag"  (name tag)
                        "kind" (name kind)
                        "html" (draw (dissoc env :next-records :prev-records) node)})))
            [rec reads] (noting env #(cached-eval env node make))
            tok (record-token env node reads)]
        (cond-> rec tok (assoc "token" tok))))))

(defn- strip-known
  "Convert any output records in `rec` whose (uid, token) already match
  `known-tokens` into {\"reuse\" true} stubs: what one client is sent of records
  the cache keeps whole."
  [rec known-tokens]
  (cond
    (or (not (map? rec)) (empty? known-tokens)) rec
    :else
    (let [uid (get rec "uid")
          tok (get rec "token")]
      (if (and uid tok (= tok (get known-tokens uid)))
        {"uid" uid "token" tok "reuse" true}
        (if-let [kids (get rec "children")]
          (assoc rec "children" (mapv #(strip-known % known-tokens) kids))
          rec)))))

(defn render-records
  "Draw a document into an incremental output-record tree over `snapshot`.
  Accepts all `render` options plus `:known-tokens` ({uid token}) for subtrees
  the caller already holds. Returns {:title :problems :state :regions :records}."
  ([snapshot doc] (render-records snapshot doc nil))
  ([snapshot doc {:keys [library design? cache doc-key cap-version authority stats known-tokens versioned] given :state :as opts}]
   (let [state    (state doc given)
         problems (into (check doc library) (as-of-problems doc state snapshot))
         title    (if (string? (:ui/title doc)) (:ui/title doc) "Untitled UI")
         regions  (volatile! {})
         records  (cond
                    (seq problems)  {"uid" "root" "html" (problems-html problems)}
                    (nil? snapshot) {"uid" "root" "html" "<p class=\"g-empty\">the graph is not available here</p>"}
                    :else (let [{expanded :doc} (expand doc library)
                                dkey (or doc-key [(hash doc) (platform/identity-token library)])
                                auth (if (contains? opts :authority) authority g/*granted*)
                                base {:snapshot     snapshot
                                      :given        (apply dissoc opts own-options)
                                      :layout       (:ui/layout expanded)
                                      :provided     (volatile! {})
                                      :once         (volatile! {})
                                      :regions      regions
                                      :pages        (volatile! {})
                                      :state        state
                                      :design?      design?
                                      :doc          doc
                                      ;; the commands a gadget is drawn disabled for (asked once, when first drawn)
                                      :disabled (delay (disabled-commands snapshot doc state library))
                                      :doc-key      dkey
                                      :cap-version  cap-version
                                      :authority    auth
                                      :known-tokens (or known-tokens {})
                                      :library      (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
                                      :sources      (bind-sources (:db snapshot) (:ui/sources expanded) state)}
                                base (noting-reads base versioned)
                                env  (if (and cache (not design?))
                                       (merge base (begin-redisplay cache :records dkey stats))
                                       base)
                                out  (-> (draw-record env (:ui/layout expanded))
                                         (strip-known known-tokens))]
                            (when (and cache (not design?))
                              (end-redisplay! cache :records dkey env))
                            out))]
     {:title    title
      :problems problems
      :state    state
      :regions  @regions
      :records  records})))

(defn record->html
  "Reconstruct the inner HTML string of a UI root from `rec`, resolving
  {\"reuse\" true} stubs via `(prev-html uid token)` when supplied."
  ([rec] (record->html rec nil))
  ([rec prev-html]
   (cond
     (nil? rec) ""
     (get rec "reuse")
     (let [uid (get rec "uid")
           tok (get rec "token")]
       (or (when prev-html (prev-html uid tok))
           (throw (ex-info (str "missing reused record html for " uid) {:uid uid :token tok}))))
     (contains? rec "html") (get rec "html")
     (contains? rec "parts")
     (let [children (get rec "children")]
       (apply str (for [p (get rec "parts")]
                    (if (string? p)
                      p
                      (record->html (nth children (get p "child")) prev-html)))))
     :else "")))

;; ------------------------------------------------------------------ the pane tree
;;
;; What `render` draws as HTML, as data any port can draw (in CLIM's terms: the
;; frame's panes, abstract, before a frame manager chooses a concrete pane for
;; each). It is made by the same expansion, checks, bound sources and state as
;; `render`; only the last step differs. A component that registers `:pane` says
;; what its abstract pane carries; one that does not is an *HTML island*: its
;; pane carries the markup `render` draws for that very node, so every document
;; has a pane tree from the start and a port draws natively what it knows.

(declare pane)

(defn- pane-props
  "A node's props as a port reads them: as written, plain (a source or slot by its
  name; a pane carries what the handle reads)."
  [props]
  (plain (dissoc props :as)))

(defn view-pane
  "What every view's pane carries, as `view-figure` frames it in HTML: the source
  it reads ({\"name\" \"query\" \"inputs\"}), the slots that source reads with what
  each holds, and either \"waiting\" (the slots still empty), \"error\" (the
  query failed) or what `body` (fn [source]) -> map says the view shows."
  [source body]
  (let [{:keys [text inputs waiting slots]} source]
    (cond-> {"source" (cond-> {"name" (name (:name source)) "inputs" (plain inputs)}
                        text (assoc "query" text))
             "slots"  (vec (for [[slot v title] slots]
                             (cond-> {"slot" (name slot) "value" (plain v)}
                               (not-empty title) (assoc "title" title))))}
      waiting       (assoc "waiting" (mapv name waiting))
      ;; a source followed (co.fwoar.moldable.progress): what a port asks again for it
      ;; as it changes, as the HTML's data-follow says it
      (:follow source) (assoc "follow" (:follow source))
      (not waiting) (merge (try (body source)
                                (catch #?(:clj Exception :cljs :default) e
                                  {"error" (or (ex-message e) (str e))}))))))

(defn- realize-pane
  "Realize lazy pane values and strip keyword scratch keys kept only for `:html`."
  [x]
  (cond
    (delay? x)      (let [v @x] (when (some? v) (realize-pane v)))
    (map? x)        (into {}
                          (for [[k v] x
                                :when (not (keyword? k))
                                :let [v' (if (delay? v) @v v)]
                                :when (or (not (delay? v)) (some? v'))]
                            [k (realize-pane v')]))
    (sequential? x) (mapv realize-pane x)
    :else           x))

(defn- pane*
  "A node's pane: {\"tag\" \"kind\" \"path\" (its place in the document's own layout,
  when it has one) \"of\" (the composite it was expanded from) \"props\"}, then what
  \"presents\" where the node is all of what a view drew of an object (the view's
  region is a presentation of it: `presented-objects`), and what its component's
  `:pane` adds — a container's \"children\" and a text
  component's \"text\" are added for it — or, for a component with no `:pane`,
  \"html\": what `draw` draws for this node."
  [env node]
  (cached-eval
   env node "#pane"
   (fn []
     (let [[tag props children] (node-parts node)
           {:keys [kind] make :pane} (@registry tag)
           {:ui/keys [path] at-tag :ui/tag} (meta node)
           base (cond-> {"tag" (name tag) "kind" (name kind)}
                  path                   (assoc "path" (vec path))
                  (and at-tag (not= at-tag tag)) (assoc "of" (name at-tag))
                  (seq props)            (assoc "props" (pane-props props)))]
       (-> (if make
             (merge base
                    (case kind
                      :container {"children" (mapv #(pane env %) children)}
                      :text      {"text" (mapv str children)}
                      {})
                    (realize-pane (make (assoc (context env tag) :pane #(pane env %)) (hand env tag props) children)))
             (assoc base "html" (draw (dissoc env :next-records :prev-records :known-tokens) node)))
           (as-> p (if-let [ps (presented-objects env node)] (assoc p "presents" ps) p))
           (scoped-pane (record-scope node)))))))

(defn- pane
  "A node's pane (`pane*`) — and, where the caller keeps panes (`:known-tokens` in
  `env`), an output record too: it says its \"uid\" and \"token\"."
  [env node]
  (let [[p reads] (noting env #(pane* env node))]
    (if-let [tok (and (:known-tokens env) (map? p) (record-uid node) (record-token env node reads))]
      (assoc p "uid" (record-uid node) "token" tok)
      p)))

(def ^:private never-panes
  "Keys of a pane under which no pane is: what it was written with, and a text's tree."
  #{"props" "doc" "table"})

(defn- strip-known-panes
  "A pane tree with every pane the caller already holds — its (uid, token) in
  `known-tokens` — left out: {\"uid\" \"token\" \"reuse\" true} in its place,
  wherever in the tree it is (a child, a tile's view, an inspector's)."
  [x known-tokens]
  (cond
    (map? x)
    (let [uid (get x "uid")
          tok (get x "token")]
      (if (and uid tok (= tok (get known-tokens uid)))
        {"uid" uid "token" tok "reuse" true}
        (reduce-kv (fn [m k v]
                     (if (and (coll? v) (not (never-panes k)))
                       (assoc m k (strip-known-panes v known-tokens))
                       m))
                   x x)))
    (vector? x) (mapv #(strip-known-panes % known-tokens) x)
    :else x))

(defn- pane-instance
  "The pane of one more node (see `instance`); a node with problems is a pane
  carrying their list: {\"problems\" [{\"path\" \"message\"}]}."
  [env node]
  (let [{:keys [problems layout] env' :env} (instance env node)]
    (if problems
      {"problems" (vec (for [{:keys [path message]} problems]
                         {"path" (mapv pr-str path) "message" message}))}
      (pane env' layout))))

(defn- region-names
  "The names of the regions in a pane tree, in the order they come."
  [p]
  (concat (when (= "region" (get p "tag")) [(get-in p ["props" "name"])])
          (mapcat region-names (get p "children"))))

(defn panes
  "A document as a pane tree over a graph snapshot -> {\"title\" \"root\" (the
  layout's pane) \"state\" \"table\" (the command table, as `table` gives it)
  \"problems\" [{\"path\" \"message\"}] \"regions\" (the names of its :region panes, in
  order: a port puts each in its place)}. Takes what `render` takes; a
  document with problems has no root, and no graph means no root either. The
  HTML island of a pane is exactly what `render` draws for that node, and a port
  drawing every pane as its island draws what `render` draws.

  With `:known-tokens` ({uid token}, or {}: the caller keeps panes) each pane that
  can be kept says its \"uid\" and \"token\" — the same exactly while it would be
  drawn the same — and one the caller says it holds is left out, {\"uid\" \"token\"
  \"reuse\" true} in its place: the caller puts back the pane it has.

  An inspector's views but the one shown are left pending (`inspect-pane`); with
  :every-view? each has its pane. With :designing? the tree is a designer's canvas (a
  picture of the working copy): no view in it offers to be designed."
  ([snapshot doc] (panes snapshot doc nil))
  ([snapshot doc {:keys [library cache doc-key cap-version authority stats known-tokens every-view? designing? versioned] given :state :as opts}]
   (let [state    (state doc given)
         problems (into (check doc library) (as-of-problems doc state snapshot))
         title    (if (string? (:ui/title doc)) (:ui/title doc) "Untitled UI")
         regions  (volatile! {})
         ;; a tree whose panes say their tokens is kept apart from one whose do not
         mode     (if known-tokens :pane-records :pane)
         root     (when (and (empty? problems) snapshot)
                    (let [{expanded :doc} (expand doc library)
                          dkey (or doc-key [(hash doc) (platform/identity-token library)])
                          auth (if (contains? opts :authority) authority g/*granted*)
                          base {:snapshot snapshot
                                :given    (apply dissoc opts own-options)
                                :layout   (:ui/layout expanded)
                                :provided (volatile! {})
                                :once     (volatile! {})
                                :regions  regions
                                :pages    (volatile! {})
                                :state    state
                                :design?  false
                                :known-tokens known-tokens
                                :every-view? every-view?
                                :designing? designing?
                                :doc      doc
                                ;; the commands a gadget is drawn disabled for (asked once, when first drawn)
                                :disabled (delay (disabled-commands snapshot doc state library))
                                :doc-key  dkey
                                :cap-version cap-version
                                :authority auth
                                :library  (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
                                :sources  (bind-sources (:db snapshot) (:ui/sources expanded) state)}
                          base (noting-reads base versioned)
                          env  (if cache
                                 (merge base (begin-redisplay cache mode dkey stats))
                                 base)
                          out  (pane env (:ui/layout expanded))]
                      (when cache
                        (end-redisplay! cache mode dkey env))
                      out))
         tbl      (table (if (seq problems) {} doc) (:db snapshot) library)]
     (cond-> {"title"    title
              "state"    (plain state)
              "table"    tbl
              ;; the commands that say :when, answered for this state — and, for one
              ;; that asks about the object it is given, for the objects its gadgets
              ;; give: what a port begins with (its tested translators it asks about
              ;; once it has drawn)
              "tested"   {"commands" (if (seq problems) {} (enabled-commands snapshot doc state library (gadget-objects tbl root)))}
              "problems" (vec (for [{:keys [path message]} problems]
                                {"path" (mapv pr-str path) "message" message}))
              ;; (named from the whole tree: a region the caller holds is still one)
              "regions"  (vec (region-names root))}
       root (assoc "root" (if (seq known-tokens) (strip-known-panes root known-tokens) root))))))

(defn vocabulary
  "Every component a document may use, as plain data for a designer's palette and
  inspector or a model's prompt: [{:tag :kind :doc :props [{:name :type :doc
  :required}] :provides [{:relation :doc :live}] :composite?} ...], code
  components and then `library`'s composites (with what they :present, :accept
  or :edit)."
  ([] (vocabulary nil))
  ([library]
   (let [props (fn [m] (vec (for [[k p] (sort-by key m)]
                              (assoc (select-keys p [:type :doc :required :default :is :common]) :name k))))]
     (vec (concat
           (for [[tag {:keys [kind doc provides]}] (sort-by key @registry)]
             (cond-> {:tag tag :kind kind :doc doc :props (props (props-of tag))}
               (seq provides) (assoc :provides (vec (for [[r {rdoc :doc :keys [live]}] (sort-by key provides)]
                                                      (cond-> {:relation r :doc rdoc} live (assoc :live true)))))))
           (for [[tag {:keys [doc] ps :props}] (sort-by key library)]
             (cond-> {:tag tag :kind :composite :doc doc :props (props (merge common-props ps)) :composite? true}
               (:presents (library tag)) (assoc :presents (:presents (library tag)))
               (:accepts (library tag)) (assoc :accepts (:accepts (library tag)))
               (:edits (library tag)) (assoc :edits (:edits (library tag))))))))))

;; ------------------------------------------- the capabilities a component may need

(defn- type-chain
  "An object's types (the most specific first) and their supertypes, nearest
  first, ending at the root: the graph's hierarchy and the document's :ui/types,
  walked as the viewer walks them."
  [doc db types]
  (interact/chain-from (types-of-table doc db) root-type types))

(defn views-for
  "The composites that present one of an object's types (`types`, the most
  specific first) or a supertype -> [[tag definition] ...]: by :order, then the
  more specific type first, then by tag."
  [doc library db types]
  (let [chain (type-chain doc db types)]
    (sort-by (fn [[tag d]] [(:order d 50) (count (take-while #(not= % (:presents d)) chain)) (name tag)])
             (for [[tag d] library :when (some #{(:presents d)} chain)] [tag d]))))

(defn- grant
  "The capability for a declared need, made from the framework's environment."
  [env need]
  ((:make (@capabilities need)) env))

(defn page-of
  "What an application's capability made of a ref, once per drawing however many
  components ask: `make` is (fn [ref])."
  [env k ref make]
  (once-noted env (:pages env) [k ref] #(make ref)))

(capability! :opens
  "(fn [address]) -> whether the session can open what an address shows (its route's), or nil where whoever draws does not say — and then every address is offered. It comes from whoever is drawing (`render`'s :opens), under the reader's authority: a reader who may open less than the whole application (a share link's) is offered only what it can open, and told nothing of the rest."
  (fn [env] (:opens (:given env))))

(capability! :place
  "(fn [name html]) puts a drawing in a named place of whatever shows the UI (`render`'s :regions): the :region component's."
  ;; (what is put elsewhere is no longer inside the elements of the views it was
  ;; drawn in, so it says them itself: their own translators apply there too)
  (fn [env] (fn [name html] (vswap! (:regions env) assoc name (scoped-html html (:views env))) nil)))

(capability! :commands
  "(fn []) -> the commands of the table the document being drawn runs on, as the table has them ({name {\"doc\" \"toolbar\" \"label\" …}}): its own, its views' and those every UI inherits — what a bar of them is made of. A frame's are also those of the tables it defines (:ui/tables): what is shown in its panes inherits them, so its bar holds them, each shown as the shown document's answers say."
  (fn [{:keys [doc library]}]
    (fn [] (plain (table-commands (if (map? (:ui/tables doc))
                                    (inheriting doc doc (vec (sort (keys (:ui/tables doc)))))
                                    doc)
                                  library)))))

(defn- applies?
  "Whether a view that says :when it applies does, to `x` (an entity's id, or a
  plain value): its query with `x` bound, true if it finds anything. Written
  `{:query q :rules name}`, the query takes a rule set an application registered
  (g/rules!) before the object — `:in $ % ?x` — as a source's `[:rules name]` does."
  [db d x]
  (or (nil? (:when d))
      (try (let [w (:when d)
                 r (if (and (map? w) (contains? w :query))
                     (if (:rules w)
                       (g/run-query db (pr-str (:query w)) (g/rule-set (:rules w)) x)
                       (g/run-query db (pr-str (:query w)) x))
                     (g/run-query db (pr-str w) x))]
             (some? (if (coll? r) (first (flatten (seq r))) r)))
           (catch #?(:clj Exception :cljs :default) _ false))))

(capability! :inspect
  "(fn [ref]) or (fn [ref type]) -> what there is to show of an object: {:type (its presentation type, nil when there is no such object) :present (it, drawn as a presentation) :presentation (it as data, for a port) :views [{:tag :title :doc :draw (fn [] -> HTML) :pane (fn [] -> its pane)} ...] :problem (nil, or what is wrong as data: {\"kind\" \"missing\" \"ref\" \"message\"})} — the views that present its type, each drawable, and no way to draw anything else. A plain value (a marked string, \"=egg\") is inspected as a presentation of `type` — the value root where none is given — through the views that present that type: :value? is true of it."
  (fn [{:keys [snapshot doc library design? designing? every-view?] :as env}]
    (let [db       (:db snapshot)
          design?  (or design? designing?)
          new-view (fn [type]
                     ;; a name no component has yet, for a new view of this type
                     ;; (not while designing: the canvas is not where one leaves to design another)
                     (when (and type (not design?))
                       (first (remove #(or (contains? library %) (@registry %))
                                      (cons (keyword (str (name type) "-view"))
                                            (map #(keyword (str (name type) "-view-" %)) (iterate inc 2)))))))
          views    (fn [ref types x]
                     (vec (for [[tag d] (views-for doc library db types)
                                :when (applies? db d x)]
                            {:tag tag :title (or (:title d) (name tag)) :doc (:doc d)
                             :draw (fn [] (draw-instance env [tag {:object ref}]))
                             :pane (fn [] (pane-instance env [tag {:object ref}]))})))]
      (fn inspect
        ([ref] (inspect ref nil))
        ([ref as]
         (if (value? ref)
           (let [type (if (keyword? as) as value-root)
                 v    (slot-value ref)
                 text (subs ref (count value-mark))]
             {:type    type
              :value?  true
              :every-view? every-view?
              :present (views/value-presentation type text (esc text))
              :presentation {"object" text "type" (name type) "value" true "text" v}
              :designable? (not design?)
              :new-view (new-view type)
              :views   (views ref [type] v)})
           (let [eid  (g/entid db ref)
                 type (when eid (keyword (views/presentation-type db (g/describe db eid))))]
             (cond-> {:type    type
                      :every-view? every-view?
                      :present (when eid (views/present snapshot eid))
                      :presentation (when eid (views/presentation snapshot eid))
                      :designable? (not design?)
                      :new-view (new-view type)
                      :views   (if type
                                 (views ref (cons type (map keyword (g/extra-types db (g/type-lattice db) eid))) eid)
                                 [])}
               (nil? eid) (assoc :problem {"kind" "missing" "ref" (str ref)
                                           "message" (str "nothing called " ref)})))))))))

;; ------------------------------------------------------------------ Markdown
;;
;; Text is drawn as Markdown by co.fwoar.markdown (GitHub's dialect), unless the
;; application has a dialect of its own: it registers :markdown and :page again
;; (links between its objects, marks in the text), and the component is the same.

(defn- slug
  "A heading's text as an id: its letters and digits, lower-cased, joined by hyphens."
  [text]
  (let [s (str/lower-case (str text))
        s (apply str (map (fn [c] (if (re-matches #"[\p{L}\p{N}]" (str c)) c \-)) s))]
    (-> s (str/replace #"-+" "-") (str/replace #"^-|-$" ""))))

(defn- markdown-page*
  [text]
  (let [parsed (gfm/parse (str text))
        used   (volatile! {})
        found  (volatile! [])
        ;; each heading given its id in its attributes, in document order (so two
        ;; headings that read alike are told apart)
        give   (fn give [n]
                 (cond
                   (not (vector? n)) n
                   (= :h (first n))
                   (let [t    (md/text-of n)
                         base (let [s (slug t)] (if (= "" s) "section" s))
                         k    (get (vswap! used update base (fnil inc 0)) base)
                         id   (if (= 1 k) base (str base "-" k))]
                     (vswap! found conj {:level (:level (second n)) :id id :text t})
                     (assoc-in n [1 :id] id))
                   :else (into [(first n) (second n)] (map give) (drop 2 n))))
        tree   (give parsed)
        id-of  (fn [[_ attrs]] (:id attrs))]
    {:tree       tree
     :id-of      id-of
     :headings   @found
     :marks      []
     :mark-texts []
     :kind       nil
     :text       (str/trim (md/text-of tree))
     :source     (str text)}))

(defn markdown-page
  "A Markdown text read and drawn -> {:html :doc (the tree as data, for a port that
  draws it natively: co.fwoar.moldable.markdown-data) :headings [{:level :id :text} ...]
  :marks [] :mark-texts [] :kind nil :text :source}: what the :page capability
  gives of an object's text. A heading's id is its slug, numbered where an
  earlier heading has it."
  [text]
  (let [{:keys [tree id-of] :as p} (markdown-page* text)]
    (-> (dissoc p :tree :id-of)
        (assoc :html (gfm/html tree {:heading-id id-of
                                     :attributes (markdown-presentations/attributes)})
               :doc  (markdown-data/data tree {:presentation (partial markdown-presentations/presentation {})})))))

(capability! :markdown
  "(fn [text]) -> a piece of Markdown drawn (HTML): for a component that holds text and not an object."
  (fn [_env] (fn [text] (gfm/html (gfm/parse (str text)) {:attributes (markdown-presentations/attributes)}))))

(capability! :markdown-doc
  "(fn [text]) -> a piece of Markdown as the tree a native port draws (as :page's :doc): for a component that holds text and not an object."
  (fn [_env] (fn [text] (markdown-data/data (gfm/parse (str text))
                                            {:presentation (partial markdown-presentations/presentation {})}))))

(capability! :page
  "(fn [ref]) -> the Markdown document an object's ref names, read and drawn: {:html :doc (the parsed tree as data, for a native port; absent where the document is not Markdown) :headings [{:level :id :text} ...] :marks [id ...] :mark-texts [{:id :kind :text} ...] (what is marked in it, where the application's dialect has marks) :kind :text (as a reader would read it out) :source (its Markdown)}, or nil when its text is not at hand. The text comes from whoever is drawing (`render`'s :text, (fn [ref]) -> text): read under the reader's authority."
  ;; read once per drawing, however many components show the object
  (fn [env]
    (fn [ref]
      (page-of env :page ref
               (fn [ref] (when-let [text (when-let [text-of (:text (:given env))] (text-of ref))]
                           (let [{:keys [tree id-of] :as p} (markdown-page* text)]
                             (-> (dissoc p :tree :id-of)
                                 (assoc :html (delay (gfm/html tree {:heading-id id-of
                                                                     :attributes (markdown-presentations/attributes)}))
                                        :doc  (delay (markdown-data/data tree {:presentation (partial markdown-presentations/presentation {})})))))))))))

;; --------------------------------------------------------- the first components

(def view-props
  "The props every view component publishes."
  {:source {:type :source :required true :doc "the data source (a key of :ui/sources) to draw"}
   :title  {:type :string :doc "a caption above the view"}})

(def ^:private no-results "<p class=\"g-empty\">no results</p>")

(register! :stack
  {:kind :container
   :doc "children one under another. With :fill it is as tall as the window has room for: its rows share that height, and what is in them scrolls in its own box — for a screen of long lists"
   :props {:fill {:type :value :doc "true: fit the window's height (below where the stack starts); the rows in it share the height (a row's :grow is its share) and their views scroll inside themselves"}}
   :render (fn [{:keys [draw]} {:keys [fill]} children]
             (str "<div class=\"ui-stack" (when fill " ui-fill") "\">" (apply str (map draw children)) "</div>"))
   :pane (fn [_ {:keys [fill]} _] (cond-> {} fill (assoc "fill" true)))})

(register! :measure
  {:kind :container
   :doc "its children no wider than a width the document gives (a page's measure: the lines of its text); narrower where its box is. What is in it fills it"
   :props {:width {:type :length :required true :doc "the widest it is: a length, \"56rem\" (rem em ch px %)"}
           :object {:type :object :doc "the object what is in it is a drawing of (a page, of its article): its whole area is then a presentation of it"}}
   :presents :entity
   ;; the width is a class, its rule in the stylesheet made from the documents (`stylesheet`)
   :render (fn [{:keys [draw]} {:keys [width]} children]
             (str "<div class=\"ui-measure" (when-let [c (measure-class width)] (str " " c)) "\">"
                  (apply str (map draw children)) "</div>"))
   ;; a port is given the length taken apart: how much, and in what unit
   :pane (fn [_ {:keys [width]} _]
           (if-let [[amount unit] (length-parts width)]
             {"width" width "amount" amount "unit" unit}
             {}))})

(def row-distributions
  "Where a row's children stand when they do not share its width (:distribute)."
  #{"start" "center" "end" "between"})

(defn- length-pane
  "A length as a port is given it, taken apart: how much, and in what unit."
  [length]
  (when-let [[amount unit] (length-parts length)]
    {"length" length "amount" amount "unit" unit}))

(defn row-layout
  "How a row lays its `n` children out, from its props: what every port reads.
  A row's children stand side by side, each as wide as what it holds, with no
  room kept for any of them. A row is told otherwise in terms a stack of views
  has in every toolkit, none of them a stylesheet's:

    :ratio      the children share the row's width in these proportions (one
                per child; those it does not name have 1)
    :distribute where children that do not share the width stand in it:
                \"start\" (the default), \"center\", \"end\", or \"between\"
                (the first and last at the ends, the room between them equal)
    :align      how children of unequal height sit: \"top\", \"center\",
                \"bottom\", \"stretch\"
    :gap        the room between two children (a length)
    :min        the least width a child may have: children a line has no
                room for at that width go onto the next line, and those on a
                line share it (equally where no :ratio says how)

  -> {:shares [n ...] or nil, :distribute, :align, :gap, :min}."
  [{:keys [ratio align distribute gap min]} n]
  (let [min (when (length-parts min) min)]
    {:shares     (when (or (seq ratio) min) (vec (take n (concat ratio (repeat 1)))))
     :distribute (if (row-distributions distribute) distribute "start")
     :align      (if (#{"stretch" "center" "bottom"} align) align "top")
     :gap        (when (length-parts gap) gap)
     :min        min}))

(register! :row
  {:kind :container :doc "children side by side, each as wide as what it holds; :ratio shares the width out, :min says how narrow one may be before the row wraps"
   :props {:ratio {:type :numbers :doc "the children share the row's width in these proportions, one per child, e.g. [1 2]; absent, each child is as wide as what it holds"}
           :distribute {:type :string
                        :doc "where children that do not share the width stand in the row: \"start\" (the default), \"center\", \"end\" or \"between\" (first and last at the ends)"}
           :align {:type :string
                   :doc "how children of unequal height sit: \"top\" (the default), \"stretch\" (all as tall as the tallest), \"center\" or \"bottom\""}
           :gap   {:type :length :doc "the room between two children: a length, \"0.5rem\" (the default is 1.2rem)"}
           :min   {:type :length :doc "the least width a child may have, e.g. \"13rem\": children a line has no room for at that width wrap onto the next, and those on a line share it (equally, or by :ratio)"}
           :grow  {:type :number :doc "in a stack that fills the window: this row's share of the height beside the other rows' (1 if absent)"}}
   :render (fn [{:keys [draw]} {:keys [grow] :as props} children]
             (let [n (count children)
                   {:keys [shares distribute align gap min]} (row-layout props n)
                   ;; (lengths checked: nothing else is written into a style)
                   style (seq (remove nil?
                                      [(when (number? grow) (str "--ui-share: " grow))
                                       (when gap (str "--ui-gap: " gap))
                                       ;; what each child asks for at the least
                                       (when min (str "--ui-need: " min))]))]
               (str "<div class=\"ui-row"
                    (when shares " ui-shared")
                    (when min " ui-breaks")
                    (when (not= "top" align) (str " ui-align-" align))
                    (when (not= "start" distribute) (str " ui-distribute-" distribute))
                    "\""
                    (when style (str " style=\"" (str/join "; " style) "\"")) ">"
                    (apply str (map-indexed (fn [i child]
                                              (str "<div class=\"ui-cell\""
                                                   (when shares (str " style=\"--ui-grow: " (nth shares i) "\""))
                                                   ">" (draw child) "</div>"))
                                            children))
                    "</div>")))
   :pane (fn [_ {:keys [grow] :as props} children]
           (let [{:keys [shares distribute align gap min]} (row-layout props (count children))]
             (cond-> {"align" align "distribute" distribute}
               shares         (assoc "ratio" shares)
               gap            (assoc "gap" (length-pane gap))
               min            (assoc "min" (length-pane min))
               (number? grow) (assoc "grow" grow))))})

(register! :section
  {:kind :container :doc "a titled group of children"
   :props {:title {:type :string :required true :doc "the section's heading"}}
   :render (fn [{:keys [draw]} {:keys [title]} children]
             (str "<section class=\"ui-section\"><h2>" (esc title) "</h2>" (apply str (map draw children)) "</section>"))
   :pane (fn [_ {:keys [title]} _] {"title" (str title)})})

(defn source-strings
  "What a text component reads from a source: the values in its first column, in
  order and each once — an entity the query binds (an entity id) as its title, any
  other value as itself: a string is its own text even where it names an entity (a
  ref asked for is the ref). None while the source waits, and none where its query
  cannot run."
  [source]
  (when (and source (not (:waiting source)))
    (try (if-let [f (:strings source)]
           (f)
           (let [titles (into {} (for [{:keys [eid ref title]} (entities source) :when eid]
                                   [eid (or title ref)]))]
             (vec (distinct (for [v (first-values source)]
                              (str (if (integer? v) (get titles v v) v)))))))
         (catch #?(:clj Exception :cljs :default) _ nil))))

(defn- strings-with
  "A text component's strings: those written in the layout, then its source's."
  [strings source]
  (into (mapv str strings) (source-strings source)))

(def ^:private text-source
  {:type :source :doc "a source whose first column gives the text, after any written: an entity the query binds as its title, a value (a ref asked for) as itself"})

(register! :heading
  {:kind :text :doc "a heading: its text written, or read from a source"
   :props {:level  {:type :number :doc "2 (default), 3 or 4"}
           :source text-source}
   :prepare (fn [_ {:keys [level source]} strings]
              (cond-> {"level" (min 4 (max 2 (long (or level 2))))}
                source (assoc "text" (strings-with strings source))))
   :html (fn [{:strs [level] t "text"} _ _ strings]
           (let [h (str "h" level)]
             (str "<" h ">" (esc (str/join " " (or t strings))) "</" h ">")))})

(register! :text
  {:kind :text :doc "a paragraph of plain text per string: written, or one per value of a source"
   :props {:source text-source}
   :prepare (fn [_ {:keys [source]} strings]
              (cond-> {} source (assoc "text" (strings-with strings source))))
   :html (fn [{t "text"} _ _ strings]
           (apply str (map #(str "<p>" (esc %) "</p>") (or t strings))))})

(register! :label
  {:kind :text :doc "a short text, set small beside what it names: written, or read from a source"
   :props {:source text-source}
   :prepare (fn [_ {:keys [source]} strings]
              (cond-> {} source (assoc "text" (strings-with strings source))))
   :html (fn [{t "text"} _ _ strings]
           (str "<span class=\"ui-label\">" (esc (str/join " " (or t strings))) "</span>"))})

(defn behaviour-mark
  "What an invisible component draws: an element no reader sees, naming the
  behaviour asked for; the script that provides it looks for the mark in the UI."
  ([behaviour] (behaviour-mark behaviour nil))
  ([behaviour attrs]
   (str "<span class=\"ui-behaviour\" data-behaviour=\"" (esc behaviour) "\""
        (apply str (for [[k v] (sort-by key attrs) :when (some? v)] (str " data-" (name k) "=\"" (esc (str v)) "\"")))
        " hidden></span>")))

(register! :region
  {:kind :container
   :doc "its children, drawn for a named place in whatever shows the UI: the viewer's shell has an article, a rail and a margin, and a page's view fills each (shown alone, a UI's regions follow one another)"
   :props {:name {:type :string :required true :doc "the place: a :place of the frame by that name — in the viewer's shell \"article\", \"toc\", \"ann-index\", \"margin-notes\" or \"backlinks\""}}
   :needs #{:place}
   :render (fn [{:keys [draw place]} {:keys [name]} children]
             (let [html (apply str (map draw children))]
               (place (str name) html)
               (str "<div class=\"ui-region\" data-region=\"" (esc (str name)) "\">" html "</div>")))
   ;; its name is in its props; the pane tree lists the regions (`panes`)
   :pane (fn [_ _ _] {})})

(defn rows-of
  "A source's rows, for a component that lays them out itself — none while the
  source waits, and none where its query cannot run (a page the graph has no
  node for is given to it as a bare ref)."
  [source]
  (when-not (:waiting source)
    (try (:rows ((:records source)))
         (catch #?(:clj Exception :cljs :default) _ nil))))

(defn command-attr [command] (str " data-command=\"" (attr-json command) "\""))

(register! :router
  {:kind :behaviour
   :doc "invisible: the viewer's routes — which address runs which command — as a table read both ways: an address that changes runs its command, and a command of the table run by anything else puts its address in the address bar. Rows are [pattern command extra]: a pattern is text with {name} (caught up to the next slash) and {name*} (the rest of the path); extra fixes arguments ({:page \"index\"}) and may say :history \"replace\". It provides, live, what is being shown as :current — a row keyed by the page's ref and one keyed \"route:<part>\" — which a catalog or a row of links follows to mark its own entry"
   :props {:routes {:type :value :required true :is "routes"
                    :doc "the route table: [[pattern command extra] ...], the first that fits an address taken"}}
   :provides {:current {:doc "what is being shown (made in the browser as the address changes)" :columns ["key" "kind" "path"] :live true
                        :rows (fn [_ _ _] [])}}
   ;; a port's core reads the routes from the frame itself; the pane says the name
   ;; its live data goes by, for whatever follows it there
   :pane (fn [_ {:keys [as]} _] (cond-> {} as (assoc "live" (live-name as :current))))
   :render (fn [_ {:keys [routes as]} _]
             (behaviour-mark "router" {:live (when as (live-name as :current))
                                       :routes (g/print-form (vec routes))}))})

(defn- observed-ids
  "The ids a :scroll-observer watches: its source's column \"id\" (the first
  column where none is called that), none while the source waits."
  [source]
  (let [{:keys [columns rows]} (when-not (:waiting source)
                                 ((:records source)))
        at (or (first
                (keep-indexed (fn [i c]
                                (when (= "id" c)
                                  i))
                              columns))
               0)]
    (keep #(nth % at nil) rows)))

(register!
 :scroll-observer
 {:kind :behaviour
  :doc "invisible: watches the page scroll past the elements a source's rows name (the column \"id\") and provides, live, the one being read — the last to have passed the top — as :reading, for a heading index to follow"
  :props {:source {:type :source
                   :required true
                   :doc "what to watch: rows with an \"id\" column — a Markdown block's :sections"}}
  :provides {:reading {:doc "the id being read (made in the browser as the page scrolls)"
                       :columns ["id"] :live true
                       :rows (fn [_ _ _] [])}}
  ;; the ids watched, in order, and the name the one being read goes by: a port
  ;; watches its own scroll and says which is being read under that name
  :pane (fn [_ {:keys [source as]} _]
          (cond-> {"ids" (mapv str (observed-ids source))}
            as (assoc "live" (live-name as :reading))))
  :render (fn [_ {:keys [source as]} _]
            ;; the ids, one after another (an id holds no space)
            (behaviour-mark "scroll-observer"
                            {:live (when as
                                     (live-name as :reading))
                             :ids  (str/join " " (observed-ids source))}))})

(defn- markdown-text
  "The Markdown a :markdown block draws where it is given no object: its :text, then
  each value its source reads, as blocks of their own."
  [text source]
  (str/join "\n\n" (cond->> (source-strings source) (some? text) (cons (str text)))))

(defn- nothing-read?
  "Has a :markdown block's source been read, and holds nothing?"
  [source]
  (boolean (and source (not (:waiting source)) (empty? (source-strings source)))))

(register! :markdown
  {:kind :control :doc "Markdown, drawn: the text an object's ref names (a page), or a piece of text given as it is or read from a source"
   :props {:object {:type :object :doc "the object whose text it is: a ref, or [:state slot] for the one a slot holds"}
           :text   {:type :string :doc "a piece of Markdown to draw as it is (where there is no :object)"}
           :source {:type :source :doc "a source whose first column is Markdown to draw, each value a block of its own, after any :text (where there is no :object); with no :text, a source that holds nothing says so"}
           :plain  {:type :value :doc "true for the drawing alone, with no element of the component's own around it: for a region that is itself the page's article"}}
   :needs #{:page :markdown :markdown-doc}
   ;; a Markdown block is a data source: what it says of itself, as rows
   :provides
   {:headings {:doc "its headings, in order" :columns ["level" "id" "text"]
               :rows (fn [{:keys [page]} {:keys [object]} _]
                       (for [{:keys [level id text]} (:headings (when object (page object)))] [level id text]))}
    :sections {:doc "the headings a table of contents lists: the second and third level" :columns ["level" "id" "text"]
               :rows (fn [{:keys [page]} {:keys [object]} _]
                       (for [{:keys [level id text]} (:headings (when object (page object))) :when (#{2 3} level)]
                         [level id text]))}
    :notes    {:doc "what is marked in it, in the order the marks open (where the application's Markdown has marks): the mark's id, its kind, the text it marks"
               :columns ["id" "kind" "text"]
               :rows (fn [{:keys [page]} {:keys [object]} _]
                       (for [{:keys [id kind text]} (:mark-texts (when object (page object)))]
                         [id (or kind "annotation") text]))}}
   :render (fn [{:keys [page markdown]} {:keys [object text plain source]} _]
             (cond
               (and (nil? object) (nil? text) (nothing-read? source)) no-results
               (and (nil? object) (or (some? text) source))
               (let [html (markdown (markdown-text text source))] (if plain html (str "<div class=\"ui-markdown\">" html "</div>")))
               (nil? object) "<p class=\"g-empty\">no page chosen</p>"
               :else (if-let [{:keys [html]} (page object)]
                       (let [html (if (delay? html) @html html)]
                         (if plain
                           html
                           (str "<div class=\"ui-markdown\" data-ref=\"" (esc object) "\">" html "</div>")))
                       ;; its text is not at hand: whoever is drawing fetches it and draws again
                       (str "<div class=\"ui-markdown ui-waiting\" data-ref=\"" (esc object) "\"></div>"))))
   ;; a native port draws the document itself, from its tree as data; what is not a
   ;; Markdown document (a piece of text, a plain file) is its drawing, an island
   :pane (fn [{:keys [page markdown-doc]} {:keys [object text source]} _]
           (cond
             (and (nil? object) (nil? text) (nothing-read? source)) {"empty" "no results"}
             (and (nil? object) (or (some? text) source)) {"doc" (markdown-doc (markdown-text text source))}
             (nil? object)                    {"empty" "no page chosen"}
             :else (let [{:keys [doc html]} (page object)
                         doc (if (delay? doc) @doc doc)]
                     (if doc
                       {"object" object "doc" doc}
                       (if-let [html (if (delay? html) @html html)]
                         {"object" object "html" (str "<div class=\"ui-markdown\">" html "</div>")}
                         {"object" object "waiting" true})))))})

;; A query written and run. A component starts no query of its own: this one is
;; handed the ability to run the text it is given (:query), under the limits any
;; query has, and draws what comes back.

(defn query-inputs
  "The inputs a query was given, as the address carries them — text that reads as
  a vector (\"[42 \\\"egg\\\"]\": an entity by its id, a value as itself) -> the
  vector; [] for none, or for text that is not one."
  [text]
  (let [text (when (some? text) (str (if (value? text) (subs text (count value-mark)) text)))
        v    (when-not (str/blank? text)
               (try (edn/read-string {:readers {}} text)
                    (catch #?(:clj Exception :cljs :default) _ nil)))]
    (if (vector? v) v [])))

(capability! :query
  "(fn [text view]) or (fn [text view inputs]) -> a query a person wrote, run over the graph (given `inputs`, a vector, where it takes any) and drawn in a view (\"table\" \"graph\" \"timeline\" \"tree\"): {:html :status :rows}."
  (fn [env]
    (fn query
      ([text view] (query text view []))
      ([text view inputs]
      ;; a query that cannot be read or run is said so, where its answer would be
      (try (views/render (:snapshot env) (str text) (vec inputs) (or view "table") {})
           (catch #?(:clj Exception :cljs :default) e
             {:html (str "<span class=\"g-err mono\">query error: " (esc (or (ex-message e) (str e))) "</span>")}))))))

(declare tree-nodes) ; a tree's nodes (below)

;; gadgets: the state shown and set through controls

(defn gadget
  "A gadget as a port is told it, after CLIM: its class and its callbacks, each a
  command, as the browser's markup names them —

    \"push-button\"   \"activate\" runs as it is              (data-command)
                    with \"form\": sends {field value} JSON  (data-form-command)
                    with \"submit\": sends one field's text  (data-submit-command)
                    with \"primary\": the action its group is for (ui-primary),
                    drawn as the platform draws a principal action
    \"text-field\", \"text-area\", \"option-pane\"
                    \"value-changed\" runs with the new value last (data-value-command),
                    marked as a plain value (\"=…\") where \"plain\" says so
                    (data-value-plain), as the browser's command loop marks it

    \"outline\"       a tree to choose a row of: \"rows\" nested ({\"id\" \"title\" \"detail\"
                    \"symbol\" \"children\"}), \"value\" the id of the one chosen;
                    \"value-changed\" runs with the id last. A row that can be dragged
                    says what is held (\"drag\"); while something is, \"drops\" are the
                    places it can be let go ({\"parent\" a row's id, \"index\" among its
                    children or none: onto it, \"command\" what letting go there runs).
                    A row may have a command of its own (\"activate\": double-clicked,
                    or Return on it) and be shown \"closed\" at first

  or, instead of a callback, \"live\": the name it provides what it holds under (a
  `live-name`), kept by the port while the gadget is shown and read when a command is
  issued — a view that :accepts a command, in a sheet (the browser's data-live)

  with what it shows (\"label\", \"value\", \"options\" …). A port draws each class once
  with its own control and runs the callbacks through the one command loop: no pane
  of it knows its command but by this."
  [class & {:as more}]
  (into {"class" class} (for [[k v] more :when (some? v)] [(name k) v])))

(defn form
  "A form as a port is told it, as the browser's data-form-command sends one: its
  fields — gadgets that hold what they are given (\"live\"), each named for the
  form — and the button that sends them, its command with {field value} last (as
  JSON, a plain value: \"=…\"); a check box's value is true or false. `id` names the
  form (the fields' live names are \"form:<id>/<field>\"), `fields` are [field class
  & {:keys [label value options placeholder lines]}] — class \"text-field\",
  \"text-area\", \"option-pane\" or \"toggle-button\" -> {\"fields\" [gadget ...]
  \"send\" gadget}."
  [id command label fields]
  (let [live (fn [field] (str "form:" id "/" field))
        made (vec (for [[field class & {:as more}] fields]
                    (into (gadget class :live (live field) :field field)
                          (for [[k v] more :when (some? v)] [(name k) v]))))]
    {"fields" made
     "send"   (gadget "push-button" :label label :activate (plain command)
                      :form (vec (for [g made]
                                   (cond-> {"field" (get g "field") "live" (get g "live")
                                            "value" (get g "value" (if (= "toggle-button" (get g "class")) false ""))}
                                     (= "toggle-button" (get g "class")) (assoc "toggle" true)))))}))

(defn submit-form
  "A single-field form whose button sends the field's text itself (not a {field
  value} map) as the command's last argument, a plain value (\"=…\") — as the
  browser's `data-submit-command` sends it. `id` names the form (the field's
  live name is \"form:<id>/text\"); `opts` are the text-area's (:label :placeholder
  :lines :value) -> {\"fields\" [gadget] \"send\" gadget}."
  [id command button-label & {:keys [label placeholder lines value]}]
  (let [live-id (str "form:" id "/text")]
    {"fields" [(gadget "text-area"
                       :live live-id
                       :field "text"
                       :label label
                       :placeholder placeholder
                       :lines (or lines 3)
                       :value (or value ""))]
     "send"   (gadget "push-button"
                      :label button-label
                      :activate (plain command)
                      :submit live-id)}))

(defn options-html
  "A datalist's options, for what a field completes to ([{\"value\" \"text\"}
  ...]): each its value, labelled with what it is called where that differs."
  [options]
  (apply str (for [{opt-val "value" text "text"} options]
               (str "<option value=\"" (esc (str opt-val)) "\""
                    (when (and (some? text) (not= (str text) (str opt-val)))
                      (str " label=\"" (esc (str text)) "\""))
                    "></option>"))))

(defn gadget-html
  "Draw a `gadget` map as HTML for its class."
  ([g] (gadget-html g nil))
  ([{:strs [class label value placeholder lines options none live plain remember strict complete decides holds]
     activate "activate" value-changed "value-changed" :as g}
    {:keys [button-class]}]
   (case class
     "push-button"
     (let [accept (get g "accept")
           attr (cond (get g "submit") "data-submit-command"
                      (get g "form")   "data-form-command"
                      accept           "data-accept-command"
                      :else            "data-command")]
       (str "<button class=\"" (esc (or button-class "ui-button")) (when (get g "primary") " ui-primary") "\" " attr "=\"" (attr-json activate) "\""
            ;; (a view that accepts the command holds its arguments: where, by name)
            (when accept
              (str " data-accept-args=\""
                   (attr-json (into (sorted-map) (for [{:strs [arg live]} accept :when live] [arg live]))) "\""))
            ;; (and which of them are cleared once it is done: its acceptors and fields)
            (when-let [clears (and accept (seq (get g "clears")))]
              (str " data-accept-clears=\"" (attr-json (vec clears)) "\""))
            ">" (esc label) "</button>"))

     ("text-field" "text-area")
     (let [area?  (= "text-area" class)
           live-a (when live (str " data-live=\"" (esc live) "\""))
           cmd-a  (when value-changed
                    (str " data-value-command=\"" (attr-json value-changed) "\""
                         (when plain " data-value-plain=\"1\"")
                         " spellcheck=\"false\" autocomplete=\"off\""))
           hint   (when placeholder (str " placeholder=\"" (esc placeholder) "\""))]
       (if area?
         (str "<textarea"
              (when value-changed " class=\"mono\"")
              " rows=\"" (long (or lines 3)) "\""
              (or cmd-a live-a)
              hint ">" (esc (str value)) "</textarea>")
         ;; a field that completes: what it may hold is offered as it is typed (the
         ;; browser's own completion, a datalist), and where it is strict nothing
         ;; else is accepted (`co.fwoar.moldable.interact/resolve-option`). One whose
         ;; source holds more than is sent with it (\"complete\": the query to ask)
         ;; comes with the first of them and is a gadget typed into: its command asks
         ;; the store for those that fit, and the datalist is drawn again
         ;; A field that accepts only what it offers and names a command (a :menu
         ;; of more than a menu is sent with) runs it with the choice, not with what
         ;; was typed: the one listener settles it first (data-choice-command).
         (let [choice?  (boolean (and strict value-changed (seq options)))
               list-key (when (seq options)
                          (cond live    (str live)
                                choice? (str/join "-" (map #(if (map? %) (get % "value") %) value-changed))))
               list-id  (when list-key (str "ui-options-" (str/replace list-key #"[^A-Za-z0-9_-]" "-")))
               search   (when (and list-id complete (or choice? (not value-changed))) complete)
               options  (if search (take interact/completion-limit options) options)]
           (str "<input type=\"text\""
                live-a
                (cond value-changed     (str " value=\"" (esc (str value)) "\"")
                      (seq (str value)) (str " value=\"" (esc (str value)) "\""))
                (when list-id (str " list=\"" (esc list-id) "\""))
                (when (and strict (or live choice?)) " data-strict=\"1\"")
                ;; what it holds decides what a sheet asks beside it: changed, its
                ;; command has the sheet made again
                (when (and live decides (not value-changed))
                  (str " data-decides=\"1\" data-value-command=\"" (attr-json ["sheet-follow"]) "\""))
                (when search
                  (str " data-typing-command=\"" (attr-json ["complete-field"]) "\""
                       " data-complete-q=\"" (esc (str (get search "q"))) "\""
                       " data-complete-in=\"" (attr-json (get search "in")) "\""))
                (cond choice? (str " data-choice-command=\"" (attr-json value-changed) "\"" hint
                                   " spellcheck=\"false\" autocomplete=\"off\"")
                      cmd-a   (str cmd-a hint)
                      :else   (str hint " spellcheck=\"false\" autocomplete=\"off\""))
                " />"
                (when list-id
                  (str "<datalist id=\"" (esc list-id) "\">" (options-html options) "</datalist>"))))))

     "option-pane"
     (str "<select"
          (when live (str " data-live=\"" (esc live) "\""))
          (when remember (str " data-remember=\"" (esc remember) "\""))
          (when value-changed (str " data-value-command=\"" (attr-json value-changed) "\""))
          ;; (it shows what is held: once its command has run, done or not, it is on
          ;; what it is drawn with, not on what was chosen — a port whose menu is
          ;; drawn from its value has nothing to do for it)
          (when holds " data-holds=\"1\"")
          ">"
          (when (some? none) (str "<option value=\"" (esc none) "\">—</option>"))
          (apply str (for [{opt-val "value" text "text"} options]
                       (str "<option value=\"" (esc (str opt-val)) "\""
                            ;; a menu that holds its choice begins on its first option
                            ;; unless told another
                            (when (and (= opt-val value)
                                       (or value-changed (not= opt-val (get (first options) "value"))))
                              " selected")
                            ">" (esc (str text)) "</option>")))
          "</select>"))))

(defn form-html
  "Draw a `form` or `submit-form` map as HTML."
  ([form-data] (form-html form-data nil))
  ([{:strs [title fields send]} {:keys [class hidden? show-title? note-class]}]
   (if (get send "submit")
     (let [{:strs [label placeholder lines value]} (first fields)]
       (str "<div class=\"" (esc (or class "ui-form")) "\"" (when hidden? " hidden") ">"
            (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
            "<textarea rows=\"" (long (or lines 3)) "\""
            (when placeholder (str " placeholder=\"" (esc placeholder) "\""))
            ">" (esc (str value)) "</textarea>"
            (gadget-html send)
            (when note-class (str "<span class=\"" (esc note-class) "\"></span>"))
            "</div>"))
     (str "<div class=\"" (esc (or class "ui-form ui-edit-form")) "\"" (when hidden? " hidden") ">"
          (when (and show-title? (seq title))
            (str "<h3 class=\"ui-title\">" (esc title) "</h3>"))
          (apply str
                 (for [{:strs [class field label placeholder lines options value html-placeholder]} fields]
                   (case class
                     "toggle-button"
                     (str "<label class=\"ui-check\"><input type=\"checkbox\" data-field=\"" (esc field) "\""
                          (when value " checked") "> " (esc label) "</label>")
                     "option-pane"
                     (str "<label class=\"ui-input\"><span class=\"ui-label\">" (esc label) "</span>"
                          "<select data-field=\"" (esc field) "\">"
                          (apply str (for [{opt-val "value" text "text"} options]
                                       (str "<option value=\"" (esc opt-val) "\">" (esc text) "</option>")))
                          "</select></label>")
                     "text-area"
                     (str "<label class=\"ui-input ui-declare-text\"><span class=\"ui-label\">" (esc label) "</span>"
                          "<textarea data-field=\"" (esc field) "\" rows=\"" (long (or lines 8)) "\" spellcheck=\"false\""
                          (when-let [ph (or html-placeholder placeholder)]
                            (str " placeholder=\"" ph "\""))
                          ">" (esc (str value)) "</textarea></label>")
                     (str "<label class=\"ui-input\"><span class=\"ui-label\">" (esc label) "</span>"
                          "<input type=\"text\" data-field=\"" (esc field) "\""
                          (when placeholder (str " placeholder=\"" (esc placeholder) "\""))
                          (when-not (#{"doc" "value"} field) " spellcheck=\"false\"")
                          " autocomplete=\"off\"></label>"))))
          (gadget-html send)
          "</div>"))))

(capability! :query-data
  "(fn [text view]) -> a query a person wrote, run over the graph, as a port draws it in a view (\"table\" \"graph\" \"timeline\" \"tree\"): a view's pane ({\"tag\"} and what that view carries: a table's \"columns\" and \"rows\", a tree's \"nodes\", a graph's or a timeline's layout), or {\"error\"}."
  (fn [env]
    (fn query-data
      ([text view] (query-data text view []))
      ([text view inputs]
       (let [view (if (#{"graph" "timeline" "tree"} view) view "table")
             inputs (vec inputs)]
         (try (let [snap (:snapshot env) text (str text)]
                (assoc (case view
                         ("graph" "timeline") (views/view-data snap text inputs view {})
                         "tree"  {"nodes" (tree-nodes (:rows (views/data-cells snap text inputs nil)))}
                         (let [{:keys [columns rows]} (views/data-cells snap text inputs nil)]
                           {"columns" columns "rows" rows}))
                       "tag" view))
              (catch #?(:clj Exception :cljs :default) e
                {"tag" view "error" (str "query error: " (or (ex-message e) (str e)))})))))))

(capability! :query-presets
  "(fn []) -> the application's example queries, offered where a query is written: [{\"name\" \"q\" (its text) \"inputs\" (a vector, or absent) \"view\" (\"table\" \"graph\" \"timeline\" \"tree\", or absent)} ...], or nil where it has none."
  (fn [env] (fn [] (when-let [f (:query-presets (:given env))] (not-empty (vec (f)))))))

(def ^:private query-placeholder "[:find ?e ?a ?v\n :where [?e ?a ?v]]")

(defn- held-text [slot]
  (let [v (:value slot)] (when (string? v) (if (str/starts-with? v value-mark) (subs v 1) v))))

(defn- query-plan
  "What a :query component shows -> {:held (the query to run, nil for none) :text
  (what its box holds) :ins :view :presets :chosen (the example chosen, by name)}.
  An example query chosen (its slot, `preset`) is the query, its inputs and its view
  — each until the slot of its own holds another; where neither the query's slot
  nor the example's holds anything, the first example is the one shown."
  [{:keys [query-presets]} {:keys [slot view inputs views preset]}]
  (let [presets (when (and preset query-presets) (query-presets))
        held    (not-empty (str (held-text slot)))
        named   (not-empty (str (held-text preset)))
        base    (when presets
                  (or (some #(when (= named (get % "name")) %) presets)
                      (when-not (or held named) (first presets))))
        q       (or held (not-empty (str (get base "q"))))
        given   (query-inputs (:value inputs))
        ins     (cond (seq given) given
                      base        (vec (get base "inputs"))
                      :else       [])
        shown   (or (some #{(held-text views)} views/views)
                    (some #{(get base "view")} views/views)
                    view)]
    {:held q :text (or q query-placeholder) :ins ins :view shown :presets presets
     :chosen (or (get base "name")
                 ;; (a query run that is an example's, as it was: the menu says which)
                 (some #(when (and held (= held (get % "q"))) (get % "name")) presets))
     :run (when-not (str/blank? (str (or (held-text views) (get base "view")))) shown)}))

(defn- query-gadgets
  "The gadgets a :query component offers beside its box: the example queries (a
  menu: one chosen is run, with its inputs and its view) and the views its answer
  may be drawn in (a tab each)."
  [{:keys [slot inputs views preset]} {:keys [presets chosen view ins run]}]
  ;; (a slot it is not given is named as the query's: emptying that twice is the same,
  ;; and Run puts the text in it last)
  (let [slot-of (fn [s] (name (:name (or s slot))))]
    (cond-> {"run" ["query-run" (slot-of slot) (slot-of preset) (slot-of inputs) (slot-of views)
                    (if (and inputs (seq ins)) (str value-mark (g/print-form ins)) "")
                    (if (and views run) (str value-mark run) "")]}
      (seq presets)
      (assoc "presets" (gadget "option-pane" :label "preset queries" :none "" :value (or chosen "")
                               :options (vec (for [{n "name"} presets] {"value" n "text" n}))
                               :value-changed ["query-preset" (slot-of preset) (slot-of slot) (slot-of inputs) (slot-of views)]))
      views
      (assoc "views" (vec (for [v views/views]
                            (assoc (gadget "push-button" :label v
                                           :activate ["set-slot" (slot-of views) (str value-mark v)])
                                   "active" (= v (or view "table")))))))))

(register! :query
  {:kind :control
   :doc "a query written and run: a box for a Datalog query, and what the graph answers. Given the slots for them, it offers the views the answer may be drawn in, and the application's example queries (:query-presets)"
   :props {:slot {:type :slot :required true :doc "the slot that holds the query's text"}
           :view {:type :string :doc "how the answer is drawn: table (the default), graph, timeline, tree"}
           :views {:type :slot :doc "the slot that holds how the answer is drawn, in place of :view: given, the four ways are offered as tabs above the answer"}
           :preset {:type :slot :doc "the slot that holds the name of the example query chosen: given, the application's examples are offered in a menu — the one chosen fills the box, and is run with its inputs and its view; where nothing is chosen or written, the first is. It is a query to start from: run from the box, edited or not, the query, its inputs and its view are held in their own slots and the example no longer"}
           :inputs {:type :slot :doc "the slot that holds what the query is given as its inputs (after $), written as a vector: [42 \"egg\"] — an entity by its id, a value as itself (text that is no vector is one input, as it is). A view's \"open in explorer\" fills it with what the view's query was given"}}
   :needs #{:query :query-data :query-presets}
   ;; for a port: the box (what it is given is the slot's), and the answer as a view's pane
   :pane (fn [{:keys [query-data] :as caps} {:keys [inputs] :as props} _]
           (let [{:keys [held text ins view] :as plan} (query-plan caps props)]
             (cond-> (let [{:strs [run] :as gadgets} (query-gadgets props plan)]
                       (merge {"gadget" (assoc (gadget "text-area" :value text
                                                       :value-changed run :plain true :code true :label "Run")
                                               "lines" 6)}
                              (dissoc gadgets "run")))
               (seq ins) (assoc "inputs" (g/print-form ins))
               (and (seq ins) inputs) (assoc "clear-inputs" (gadget "push-button" :label "clear"
                                                                     :activate ["clear-slot" (name (:name inputs))]))
               held (assoc "answer" (query-data held view ins)))))
   :render (fn [{:keys [query] :as caps} {:keys [inputs] :as props} _]
             (let [{:keys [held text ins view] :as plan} (query-plan caps props)
                   {:strs [presets views run]} (query-gadgets props plan)
                   {:keys [html status rows]} (when held (query held view ins))]
               (str "<div class=\"ui-query ui-part\">"
                    (when presets
                      (str "<div class=\"ui-query-presets\">" (gadget-html presets) "</div>"))
                    "<div class=\"ui-form\">"
                    "<textarea class=\"ui-query-text mono\" spellcheck=\"false\" rows=\"6\">" (esc text) "</textarea>"
                    "<button class=\"ui-button\" data-submit-command=\"" (attr-json run) "\">Run</button>"
                    "</div>"
                    ;; what the query is given: said, with a ✕ that runs it with nothing
                    (when (and (seq ins) inputs)
                      (str "<p class=\"ui-query-in\"><span class=\"ui-chip\" data-slot=\"" (esc (name (:name inputs))) "\">"
                           "<span class=\"ui-chip-label\">given</span><span class=\"ui-chip-value mono\">" (esc (g/print-form ins)) "</span>"
                           "<button class=\"ui-clear\" title=\"clear\" data-command=\"" (attr-json ["clear-slot" (name (:name inputs))])
                           "\">✕</button></span></p>"))
                    (when views
                      (str "<div class=\"ui-tabs ui-query-views\" role=\"tablist\">"
                           (apply str (for [{:strs [label active] :as b} views]
                                        (str "<button role=\"tab\"" (when active " class=\"active\"")
                                             " aria-selected=\"" (if active "true" "false") "\""
                                             " data-command=\"" (attr-json (get b "activate")) "\">" (esc label) "</button>")))
                           "</div>"))
                    (when html
                      (str (when (or (and views rows) (seq (str status)))
                             (str "<p class=\"ui-import-what mono\">"
                                  (when (and views rows) (str rows " row" (when (not= 1 rows) "s")))
                                  (esc status) "</p>"))
                           ;; (what it was drawn of: a table is sorted again, by the store, from it)
                           "<div class=\"ui-query-out\" data-q=\"" (esc held) "\" data-in=\"" (attr-json ins) "\" data-view=\"" (esc (or view "table")) "\">"
                           html "</div>"))
                    "</div>")))})

;; The graph edited: its attributes, and what it says of one object. What there
;; is to show is the application's to give (:schema, :facts) and a change is a
;; command (schema-set, schema-remove, fact-assert, fact-retract) whose effect
;; the application's store carries out — here by writing files the graph is
;; built from, so every change is kept as what was said.

(capability! :schema
  "(fn []) -> the graph's attributes: {\"attributes\" [{\"ident\" \"kind\" (value|ref) \"many\" \"unique\" \"layer\" \"doc\" \"own\" (it can be taken away here)} ...] \"editable\" (attributes can be added and changed here)}, or nil where the application does not say."
  (fn [env] (fn [] (when-let [f (:schema (:given env))] (f)))))

(capability! :facts
  "(fn [ref]) -> what the graph says of an object: {\"ref\" \"exists\" \"facts\" [{\"attr\" \"value\" (as text) \"json\" (the value as it is retracted) \"fixed\" (it follows from others: not retracted here)} ...] \"attributes\" [ident ...] (what can be asserted) \"editable\" (facts can be asserted and retracted here)}, or nil where the application does not say."
  (fn [env] (fn [ref] (when-let [f (:facts (:given env))] (f ref)))))

(def ^:private declare-placeholder-html
  (str "one a line: a name; name -> type where it is a link to another object; * after the name where there are several; — and what it says&#10;"
       "&#10;start&#10;program — what is played&#10;venue -> venue&#10;composer* -> composer&#10;"
       "&#10;…or paste an example of one: a JSON object, or the lines of a calendar event (NAME:value)"))

(register! :schema
  {:kind :control
   :doc "the graph's attributes, to add to, change and take from"
   :props {}
   :needs #{:schema}
   :prepare (fn [{:keys [schema]} _ _]
              (let [{:strs [editable] attrs "attributes" :as found} (schema)]
                (if (nil? found)
                  {"empty" "the schema is not shown here"}
                  (cond-> {"columns" ["attribute" "holds" "how many" "names its object" "layer" "what it says"]
                           "rows" (vec (for [{:strs [ident kind many unique layer doc own]} attrs]
                                         (cond-> {"cells" [ident (if (= "ref" kind) "an object" "a value") (if many "many" "one")
                                                           (if unique "yes" "") (str layer) (str doc)]}
                                           (and own editable)
                                           (assoc "remove" (gadget "push-button" :label "take it away"
                                                                   :activate ["schema-remove" ident])))))}
                    editable
                    (assoc "forms"
                           [(assoc (form "schema-set" ["schema-set"] "Add or change"
                                         [["ident" "text-field" :label "attribute" :placeholder ":person/born" :code true]
                                          ["kind" "option-pane" :label "holds" :value "value"
                                           :options [{"value" "value" "text" "a value"} {"value" "ref" "text" "an object"}]]
                                          ["many" "toggle-button" :label "many values"]
                                          ["unique" "toggle-button" :label "names its object (no two share a value)"]
                                          ["doc" "text-field" :label "what it says"]])
                                   "title" "An attribute")
                            (assoc (form "schema-declare" ["schema-declare"] "Declare them"
                                         [["type" "text-field" :label "each is a" :placeholder "concert" :code true]
                                          ["text" "text-area" :label "its attributes" :lines 8 :code true
                                           :placeholder "one a line: a name; name -> type where it is a link to another object; * after the name where there are several; — and what it says"]])
                                   "title" "A whole kind of object at once")])))))
   :html (fn [{:strs [empty columns rows forms]} _ _ _]
           (str "<div class=\"ui-schema ui-part\">"
                (if empty
                  (str "<p class=\"g-empty\">" (esc empty) "</p>")
                  (str "<table class=\"ui-edit-table\"><thead><tr>"
                       (apply str (for [c columns] (str "<th>" (esc c) "</th>")))
                       "<th></th></tr></thead><tbody>"
                       (apply str
                              (for [{:strs [cells remove]} rows]
                                (str "<tr>"
                                     (apply str (map-indexed (fn [i cell]
                                                               (str "<td" (when (#{0 4} i) " class=\"mono\"") ">" (esc cell) "</td>"))
                                                             cells))
                                     "<td>"
                                     (when remove
                                       (str "<button class=\"ui-clear\" title=\"" (esc (get remove "label")) "\" data-command=\""
                                            (attr-json (get remove "activate")) "\">✕</button>"))
                                     "</td></tr>")))
                       "</tbody></table>"
                       (when (seq forms)
                         (let [[set-form declare-form] forms
                               declare-form (when declare-form
                                              (-> declare-form
                                                  (assoc-in ["fields" 1 "lines"] 10)
                                                  (assoc-in ["fields" 1 "html-placeholder"] declare-placeholder-html)))]
                           (str (form-html set-form)
                                (when declare-form
                                  (form-html declare-form {:class "ui-form ui-edit-form ui-declare-form"
                                                           :show-title? true})))))))
                "</div>"))})

(register! :facts-of
  {:kind :control
   :doc "what the graph says of an object — the one its slot holds, or the one it is given — to assert more and retract"
   :props {:slot   {:type :slot :doc "the slot that holds the object: its ref (one clicked) or its id as typed"}
           :object {:type :object :doc "the object itself (in a view of an object): a ref, or [:state slot]"}}
   :needs #{:facts}
   :prepare (fn [{:keys [facts]} {:keys [slot object]} _]
              (let [held (or (when (string? object) object)
                             (let [v (:value slot)] (when (string? v) (if (str/starts-with? v value-mark) (subs v 1) v))))
                    {:strs [ref exists attributes editable] rows "facts" :as found} (when (seq held) (facts held))]
                (cond
                  (not (seq held)) {}
                  (nil? found) {"empty" "facts are not shown here"}
                  :else
                  (cond-> {"ref" ref "exists" (boolean exists)
                           "columns" ["attribute" "value"]
                           "rows" (vec (for [{:strs [attr value json fixed]} rows]
                                         (cond-> {"cells" [attr (str value)]}
                                           (and editable (not fixed))
                                           (assoc "remove" (gadget "push-button" :label "retract"
                                                                   :activate ["fact-retract" ref attr json])))))}
                    editable
                    (assoc "forms"
                           [(assoc (form (str "fact-assert:" ref) ["fact-assert" ref] "Assert"
                                         [["attr" "option-pane" :label "attribute" :value (first attributes)
                                           :options (mapv (fn [a] {"value" a "text" a}) attributes)]
                                          ["value" "text-field" :label "value"]
                                          ["as" "option-pane" :label "read as" :value "auto"
                                           :options [{"value" "auto" "text" "what the attribute holds"} {"value" "string" "text" "text"}
                                                     {"value" "long" "text" "a whole number"} {"value" "double" "text" "a number"}
                                                     {"value" "bool" "text" "true or false"}]]])
                                   "title" "Assert a fact")])))))
   :html (fn [{:strs [empty ref exists columns rows forms]} _ _ _]
           (str "<div class=\"ui-facts ui-part\">"
                (cond
                  empty (str "<p class=\"g-empty\">" (esc empty) "</p>")
                  (nil? ref) ""
                  :else
                  (str "<p class=\"ui-import-what mono\">" (esc ref) (when-not exists " · nothing is said of it yet") "</p>"
                       (when (seq rows)
                         (str "<table class=\"ui-edit-table\"><thead><tr>"
                              (apply str (for [c columns] (str "<th>" (esc c) "</th>")))
                              "<th></th></tr></thead><tbody>"
                              (apply str
                                     (for [{:strs [cells remove]} rows]
                                       (str "<tr><td class=\"mono\">" (esc (first cells)) "</td><td>" (esc (second cells)) "</td><td>"
                                            (when remove
                                              (str "<button class=\"ui-clear\" title=\"" (esc (get remove "label")) "\" data-command=\""
                                                   (attr-json (get remove "activate")) "\">✕</button>"))
                                            "</td></tr>")))
                              "</tbody></table>"))
                       (apply str (map form-html forms))))
                "</div>"))})

;; The past. What an object was said to be, when, and what said it, is the application's to
;; give (:history) — only a store that keeps its history can; a graph of the present alone
;; says so. The component shows a value with where it came from.

(capability! :history
  "(fn [x]) -> what the graph has said over time of an object (x its ref) or of one fact (x a reference to it, in the application's form): {\"of\" what x names \"rows\" [{\"attr\" \"value\" (as text) \"from\" (what asserted it, and when) \"until\" (what retracted it, or nil while it holds) \"reference\" (the fact's name for good, or nil)} ...]}, {\"empty\" why} where there is nothing to show (no history is kept here), or nil where the application does not say."
  (fn [env] (fn [x] (when-let [f (:history (:given env))] (f x)))))

(register! :history-of
  {:kind :control
   :doc "what the graph has said over time of an object, or of one fact: each value, what asserted it and what retracted it, and the name it is cited by for good"
   :props {:slot   {:type :slot :doc "the slot that holds the object (its ref) or a reference to a fact"}
           :object {:type :object :doc "the object itself (in a view of an object): a ref, or [:state slot]"}}
   :needs #{:history}
   :prepare (fn [{:keys [history]} {:keys [slot object]} _]
              (let [held (or (when (string? object) object)
                             (let [v (:value slot)] (when (string? v) (if (str/starts-with? v value-mark) (subs v 1) v))))
                    found (when (seq held) (history held))]
                (cond
                  (not (seq held)) {}
                  (nil? found) {"empty" "history is not shown here"}
                  (get found "empty") {"empty" (str (get found "empty"))}
                  :else {"of" (str (get found "of"))
                         "columns" ["attribute" "value" "asserted" "retracted" "cited as"]
                         "rows" (vec (for [{:strs [attr value from until reference]} (get found "rows")]
                                       {"cells" [(str attr) (str value) (str from) (str (or until "")) (str (or reference ""))]
                                        "holds" (nil? until)}))})))
   :html (fn [{:strs [empty of columns rows]} _ _ _]
           (str "<div class=\"ui-history ui-part\">"
                (cond
                  empty (str "<p class=\"g-empty\">" (esc empty) "</p>")
                  (nil? of) ""
                  :else
                  (str "<p class=\"ui-import-what mono\">" (esc of) (when (empty? rows) " · nothing was said of it") "</p>"
                       (when (seq rows)
                         (str "<table class=\"ui-edit-table\"><thead><tr>"
                              (apply str (for [c columns] (str "<th>" (esc c) "</th>")))
                              "</tr></thead><tbody>"
                              (apply str
                                     (for [{:strs [cells holds]} rows]
                                       (str "<tr" (when-not holds " class=\"ui-history-retracted\"") ">"
                                            (apply str (map-indexed (fn [i c] (str "<td" (when (#{0 4} i) " class=\"mono\"") ">" (esc c) "</td>")) cells))
                                            "</tr>")))
                              "</tbody></table>"))))
                "</div>"))})

;; Importing data. The file is the application's to keep and read (the :import
;; capability: co.fwoar.moldable.import on the server); the component draws the
;; gadget that takes a file and, for the file its slot holds, the mapping to
;; correct. What is typed in it is read when its button is pressed (a form: the
;; fields of the box the button is in, as the last argument of its command).

(capability! :import
  "(fn [file]) -> what there is to map of a file kept for importing: {\"file\" \"count\" (its rows) \"columns\" [name ...] \"sample\" {column text} \"suggest\" {\"type\" \"id\" \"title\" \"columns\" [{\"column\" \"attr\" \"as\" \"use\"} ...]}}, or nil where there is no such file (or nothing here reads files)."
  ;; (where the application imports nothing this way it says so: {"unsupported" true})
  (fn [env] (fn [file] (if-let [f (:import (:given env))] (f file) {"unsupported" true}))))

(register! :import
  {:kind :control
   :doc "import data: takes a file — CSV, JSON, or a kind a plugin reads — and, for the file its slot holds, shows the mapping of its columns to attributes — a value, or a link to a thing of a type of its own; one or several — to correct and import. The mapping is the schema: what it names is declared with it"
   :props {:slot {:type :slot :required true :doc "the slot that holds the file being mapped (its name, as it was kept)"}}
   :needs #{:import}
   ;; what it draws, as gadgets: the one that takes a file (class \"file-chooser\":
   ;; the file is given to the store to keep, and its command run with the name it
   ;; was kept under last), and for a file held the mapping as a form — what each
   ;; row is and is named and called by (\"head\"), then a row of fields for each
   ;; column (\"columns\"), sent by one button (\"send\")
   :prepare (fn [{:keys [import]} {:keys [slot]} _]
              (let [slot-name (name (:name slot))
                    held (let [v (:value slot)] (when (string? v) (if (str/starts-with? v value-mark) (subs v 1) v)))
                    answer (import (or held ""))
                    unsupported? (get answer "unsupported")
                    {:strs [file count columns sample suggest] :as found} (when (and (seq held) (not unsupported?)) answer)
                    options (fn [& pairs] (vec (for [[value text] pairs] {"value" value "text" text})))]
                (if unsupported?
                  {"unsupported" true}
                  (cond->
                   {"slot" slot-name
                    "choose" (gadget "file-chooser"
                                     :label (if found "Another file…" "Choose a file: CSV, JSON, or a kind a plugin reads…")
                                     :file ["set-slot" slot-name])}
                    (and (seq held) (not found)) (assoc "missing" held)
                    found
                    (merge
                     (let [mapped (get suggest "columns")
                           {:strs [fields send]}
                           (form "import" ["import-data" file] "Import"
                                 (into [["type" "text-field" :label "each row is a" :value (get suggest "type") :code true]
                                        ["id" "option-pane" :label "named by" :value (get suggest "id")
                                         :options (conj (apply options (for [c columns] [c c])) {"value" "#" "text" "(its row number)"})]
                                        ["title" "option-pane" :label "called by" :value (get suggest "title")
                                         :options (into (options ["" "(nothing)"]) (apply options (for [c columns] [c c])))]]
                                       (mapcat (fn [{:strs [column attr as use of many]}]
                                                 [[(str "use:" column) "toggle-button" :label "keep" :value (boolean use)]
                                                  [(str "attr:" column) "text-field" :label "attribute" :value attr :code true]
                                                  [(str "as:" column) "option-pane" :label "read as" :value as
                                                   :options (conj (apply options (for [k ["string" "long" "double" "bool" "date" "datetime"]] [k k]))
                                                                  ;; not a value but a thing: an object of the type beside it, named by the cell
                                                                  {"value" "ref" "text" "a link"})]
                                                  [(str "of:" column) "text-field" :label "a link to a" :value (or of "") :code true]
                                                  [(str "many:" column) "toggle-button" :label "several" :value (boolean many)]])
                                               mapped)))]
                       {"file" file "count" count
                        "head" (subvec fields 0 3)
                        "columns" (vec (map (fn [{:strs [column]} gadgets]
                                              {"column" column "sample" (get sample column "") "fields" (vec gadgets)})
                                            mapped (partition 5 (subvec fields 3))))
                        "send" send}))))))
   :html (fn [{:strs [unsupported choose missing file count head columns send]} _ _ _]
           (let [option (fn [chosen {:strs [value text]}]
                          (str "<option value=\"" (esc value) "\"" (when (= value chosen) " selected") ">" (esc text) "</option>"))
                 select (fn [{:strs [field value options]}]
                          (str "<select data-field=\"" (esc field) "\">" (apply str (map #(option value %) options)) "</select>"))
                 check  (fn [{:strs [field value]} more]
                          (str "<input type=\"checkbox\" data-field=\"" (esc field) "\"" (when value " checked") more ">"))]
             ;; (ui-part: drawn again when the slot changes — a file chosen)
             (if unsupported
               "<p class=\"g-empty\">data is not imported this way here</p>"
               (str "<div class=\"ui-import ui-part\">"
                    "<label class=\"ui-import-file\"><span>" (get choose "label") "</span>"
                    "<input type=\"file\" data-file-command=\""
                    (attr-json (get choose "file")) "\"></label>"
                    (cond
                      file
                      (let [[type id title] head]
                        (str "<div class=\"ui-form ui-import-form\">"
                             "<p class=\"ui-import-what mono\">" (esc file) " · " count " row" (when (not= 1 count) "s") "</p>"
                             "<label class=\"ui-input\"><span class=\"ui-label\">each row is a</span>"
                             "<input type=\"text\" data-field=\"type\" value=\"" (esc (get type "value")) "\" spellcheck=\"false\" autocomplete=\"off\"></label>"
                             "<label class=\"ui-input\"><span class=\"ui-label\">named by</span>" (select id) "</label>"
                             "<label class=\"ui-input\"><span class=\"ui-label\">called by</span>" (select title) "</label>"
                             "<table class=\"ui-import-columns\"><thead><tr><th>keep</th><th>column</th><th>for example</th><th>attribute</th><th>read as</th><th>a link to a</th><th>several</th></tr></thead><tbody>"
                             (apply str
                                    (for [{:strs [column sample] [use attr as of many] "fields"} columns]
                                      (str "<tr><td>" (check use "") "</td>"
                                           "<td>" (esc column) "</td>"
                                           "<td class=\"mono\">" (esc sample) "</td>"
                                           "<td><input type=\"text\" data-field=\"" (esc (get attr "field")) "\" value=\"" (esc (get attr "value")) "\" spellcheck=\"false\" autocomplete=\"off\"></td>"
                                           "<td>" (select as) "</td>"
                                           "<td><input type=\"text\" class=\"ui-import-of\" data-field=\"" (esc (get of "field")) "\" value=\"" (esc (get of "value")) "\" spellcheck=\"false\" autocomplete=\"off\" title=\"the type of thing a link names (used when it is read as a link)\"></td>"
                                           "<td>" (check many " title=\"the cell holds several values\"") "</td></tr>")))
                             "</tbody></table>"
                             "<button class=\"ui-button\" data-form-command=\"" (attr-json (get send "activate")) "\">Import</button>"
                             "</div>"))
                      missing (str "<p class=\"g-empty\">" (esc missing) " is not here to import</p>"))
                    "</div>"))))})

(declare element)

(register! :links
  {:kind :control
   :doc "a row of links between screens (a navigation), as the viewer's top links are: each [label address key]. With :follows — a live source keyed as the links are, the :router's :current — the link to what is being shown is marked: of the links the source names, the one its rows name first (the most particular). Only the links to what the session can open are there (:opens): a reader who may open less — a share link's — is not told of the rest"
   :props {:items   {:type :value :required true :doc "the links: [[label address key] ...]; a key is what the followed source calls it (\"route:index\")"}
           :follows {:type :source :doc "a live source of what is being shown: the :router's :current"}}
   :needs #{:opens}
   ;; its items are in its props: a port draws each as a link it follows — those of
   ;; them the session can open, where whoever draws says (\"items\")
   :prepare (fn [{:keys [opens]} {:keys [follows items]} _]
              (cond-> {}
                (:live follows) (assoc "follows" (:live follows))
                opens (assoc "items" (vec (filter (fn [[_ address]] (opens address)) items)))))
   :html (fn [{:strs [follows] :as data} _ {:keys [items]} _]
           ;; the row of links is the follower, each link a row of it: of the links the
           ;; followed source names, only the most particular is marked
           (element "nav" (when follows {"data-follows" follows}) false
            (apply str (for [[label address k] (get data "items" items)]
                        (str "<a href=\"" (esc address) "\""
                             (when k (str " data-key=\"" (esc k) "\"")) ">" (esc label) "</a>")))))})

;; The toolbar. What is in a bar is not written in the document that places it:
;; it is the commands of the table in force that name a toolbar group
;; (co.fwoar.moldable.toolbar/rows — the declaration a native port makes its
;; platform's toolbar of). The table in force is the shown document's over the
;; frame's, and which document is shown changes in the browser: so the rows are
;; a live relation, which the invisible :commands component asks the command
;; loop for and the :toolbar follows. Where the UI is drawn they are the drawn
;; document's own — the frame's, for a frame — so the bar reads right before any
;; script runs.

(register! :commands
  {:kind :behaviour
   :doc "invisible: the commands in force — the shown document's over the frame's — as data. It provides, live, :toolbar: those that name a toolbar group (:toolbar, with :label or :short-label, :symbol, :order), in the order a bar has them, kept current by the command loop as what is shown changes; where the UI is drawn, the document's own. A :toolbar follows it"
   :props {}
   :needs #{:commands}
   :provides {:toolbar {:doc "the commands that take a place in a toolbar (kept current in the browser as the table in force changes)"
                        :columns toolbar/columns :live true
                        :rows (fn [{:keys [commands]} _ _] (toolbar/rows {"commands" (commands)}))}}
   ;; the name its live data goes by: a port's core says the rows, of the table in force
   :pane (fn [_ {:keys [as]} _] (cond-> {} as (assoc "live" (live-name as :toolbar))))
   :render (fn [_ {:keys [as]} _]
             (behaviour-mark "commands" {:live (when as (live-name as :toolbar))}))})

(register! :toolbar
  {:kind :control
   :doc "a bar of the commands in force: one button for each command that names a toolbar group (:toolbar), by group then :order, the frame's own group (\"primary\": the palette's) last — nothing in it is written here. Each is there only where its command is enabled. Given the :commands component's :toolbar as its :source, it follows the table in force: a UI document's commands that name a group are in the bar while that document is shown. A native port draws none: its platform's toolbar is made of the same commands"
   :props {:source  {:type :source :required true :doc "the commands that take a place in a toolbar: a :commands component's :toolbar"}
           :without {:type :value :doc "groups left out: [\"group\" ...] — those the frame has another control for"}
           :only    {:type :value :doc "the groups it holds, where the bar is in several parts: [\"group\" ...] (default: every group)"}
           :idle    {:type :string :doc "\"disabled\": an item whose command does not apply keeps its place, drawn disabled (default: it is not there)"}
           :label   {:type :string :doc "what the bar is called, for a reader who cannot see it (default: Commands)"}}
   ;; a port's toolbar is its platform's, made of the table's :toolbar commands:
   ;; the pane says only what it follows and that it is drawn from those rows (the
   ;; kind, as data-rows says it in a browser), nothing to draw in its place
   :pane (fn [_ {:keys [source]} _]
           (cond-> {} (:live source) (assoc "follows" (:live source) "rows" "toolbar")))
   :render (fn [_ {:keys [source without only idle label]} _]
             (let [groups (fn [gs] (str/join " " (map str gs)))]
               (str "<div class=\"ui-toolbar\" role=\"toolbar\" aria-label=\"" (esc (or label "Commands")) "\""
                    (when (:live source)
                      (str " data-follows=\"" (esc (:live source)) "\" data-rows=\"toolbar\""))
                    (when (seq without) (str " data-without=\"" (esc (groups without)) "\""))
                    (when (seq only) (str " data-only=\"" (esc (groups only)) "\""))
                    (when (= "disabled" idle) " data-idle=\"disabled\"")
                    ">"
                    (toolbar/follower-html (rows-of source)
                                           {"without" (groups without) "only" (groups only) "idle" idle})
                    "</div>")))})

;; ------------------------------------------------------------- a frame's parts
;;
;; What shows a UI — an application's frame, the document `shell` — is made of
;; parts named for what they are, not for the element a browser draws them as: a
;; sidebar, the main column, a rail beside what is read, and the places a shown
;; UI's regions fill. Each may hold a command table of the frame's (`:table`, one of its
;; :ui/tables): whatever is displayed in it inherits that table (facts#55bd55fe). A port lays its window out by them (a sidebar is its
;; sidebar, a rail its inspector); the browser draws the elements below.

(def ^:private pane-table-prop
  {:type :value :doc "the command table, of the frame's :ui/tables, that whatever is displayed in this pane inherits (facts#55bd55fe): a keyword"})

(defn- element
  "An element: its id first, if it has one, then its other attributes (name ->
  value; nil left out) in the order of their names, then `hidden`."
  [tag attrs hidden? inner]
  (str "<" tag
       (when-let [id (get attrs "id")] (str " id=\"" (esc (str id)) "\""))
       (apply str (for [[k v] (sort-by key (dissoc attrs "id")) :when (some? v)] (str " " k "=\"" (esc (str v)) "\"")))
       (when hidden? " hidden") ">" inner "</" tag ">"))

(register! :sidebar
  {:kind :container
   :doc "a frame's sidebar: what is beside the main column whatever is being shown — a title, a search, the links between screens, a catalog. A port draws it as its own sidebar (a window's source list, a phone's first column)"
   :props {:table pane-table-prop}
   :render (fn [{:keys [draw]} {:keys [table]} children] (element "aside" {"data-table" (some-> table name)} false (apply str (map draw children))))
   :pane (fn [_ _ _] {})})

(register! :main
  {:kind :container
   :doc "a frame's main column: where what is being shown goes — the places a shown UI's regions fill, and what stays around them"
   :props {:table pane-table-prop}
   :render (fn [{:keys [draw]} {:keys [table]} children] (element "main" {"data-table" (some-> table name)} false (apply str (map draw children))))
   :pane (fn [_ _ _] {})})

(register! :rail
  {:kind :container
   :doc "what is complementary to the main column's content, beside it where there is room: the places for what is about the thing shown (its contents, its notes). A port draws it as the window's inspector, when something is placed in it"
   :props {:label {:type :string :doc "what it is called, for a reader who cannot see where it is"}
           :table pane-table-prop}
   :render (fn [{:keys [draw]} {:keys [label table]} children]
             (element "div" {"aria-label" label "role" "complementary" "data-table" (some-> table name)} false (apply str (map draw children))))
   :pane (fn [_ _ _] {})})

(def ^:private place-roles
  "What a place may be for -> the element a browser draws it as."
  {"article" "article" "navigation" "nav" "section" "section" "header" "header" "footer" "footer"
   "main" "main" "data" "script"})

(register! :place
  {:kind :control
   :doc "an empty place in a frame, by name: where the region of that name of whatever UI is shown is put (a :region {:name …}), or what a script writes in. Its name is its id"
   :props {:name   {:type :string :required true :doc "the place: the name of the region put in it"}
           :role   {:type :string :doc "what it is for: \"article\" (what is read), \"navigation\" (links within what is shown), \"section\", \"header\", \"footer\", \"main\" (a frame with no other main column), or \"data\" (not drawn: what the shown UI's commands run on, as JSON) — a plain box if absent"}
           :label  {:type :string :doc "what it is called, for a reader who cannot see where it is"}
           :hidden {:type :value :doc "true: it is not shown until something is put in it"}
           :table  pane-table-prop}
   :render (fn [_ {:keys [name role label hidden table]} _]
             (let [tag (get place-roles (str role) "div")]
               (element tag {"id" name "aria-label" label "data-table" (some-> table clojure.core/name)
                             ;; a script holds data, never code
                             "type" (when (= tag "script") "application/json")}
                        hidden "")))
   ;; its name, role and hiddenness are in its props: a port puts the region of its
   ;; name in it, and draws no data
   :pane (fn [_ _ _] {})})


;; ------------------------------------------------------ more ways to lay out
;;
;; With :stack, :row, :section and :measure, the containers a document is laid out
;; with: a panel beside views, tiles, tabs, what folds away. And two plain things
;; to put in them: a rule and a link.

(register! :panel
  {:kind :container
   :doc "its children framed as a view is — a heading of the same height, then a body that scrolls — so anything set beside a view begins and ends with it"
   :props {:title {:type :string :required true :doc "the panel's heading"}}
   :render (fn [{:keys [draw]} {:keys [title]} children]
             (str "<section class=\"ui-panel\"><header class=\"ui-view-head\"><h3 class=\"ui-title\">" (esc title) "</h3></header>"
                  "<div class=\"ui-panel-body\">" (apply str (map draw children)) "</div></section>"))
   :pane (fn [_ {:keys [title]} _] {"title" (str title)})})

;; Items by their views. A component that shows several objects (a list, tiles)
;; may be told a view to show each by: a composite that :presents the item's
;; type — a brief card where a link would say too little. It names views, never
;; types: an item is shown by the first of them that is one of its own views
;; (as the :inspect capability finds them: by type, and :when), so one list
;; shows a wine by a wine's view and a review by a review's; an item none of them
;; presents is its link, as it is with no view named.

(defn- view-names
  "A :view prop as the names it gives: one (\"wine-brief-view\") or several."
  [v]
  (cond (nil? v)        nil
        (sequential? v) (not-empty (mapv #(if (keyword? %) (name %) (str %)) v))
        (keyword? v)    [(name v)]
        (str/blank? (str v)) nil
        :else           [(str v)]))

(defn- item-view
  "Of an object's views, the first of `names` it has; with `names` [\"*\"], the
  first it has at all (the most specific). nil where it has none of them. A
  plain value (marked: \"=egg\") is asked about as a presentation of `type`,
  and its views are the ones that present that type."
  ([ctx names ref] (item-view ctx names ref nil))
  ([{:keys [inspect once]} names ref type]
   (when (and (seq names) (string? ref) (or type (not (value? ref))))
     (once [::item-view names ref type]
           (fn []
             (let [views (:views (if type (inspect ref type) (inspect ref)))]
               (if (= names ["*"])
                 (first views)
                 (first (keep (fn [n] (first (filter #(= (name (:tag %)) n) views))) names)))))))))

(defn- value-ref
  "A plain value of a result (as `records` and `data-cells` carry it) as a slot
  or an address names it: marked (\"=egg\", \"=1815\"). nil for what is no
  single value."
  [v]
  (when (and (some? v) (not (coll? v)))
    (str value-mark (if (keyword? v) (str v) v))))

(defn- type-key
  "A presentation type as written in a prop (:year) or carried in a cell
  (\"year\") -> the keyword, or nil."
  [type]
  (cond (keyword? type) type
        (and (string? type) (not (str/blank? type))) (keyword type)))

(defn- row-refs
  "The ref of the entity in the first column of each row of a source's result (nil
  where the row has none there), in the order `cells` gives the rows. Given a
  presentation type (`presents`, what the first column's plain values are), a
  row that begins with a plain value has that value's, marked (\"=egg\")."
  ([source] (row-refs source nil))
  ([source presents]
   (mapv (fn [r] (let [x (first r)]
                   (cond (map? x) (:ref x)
                         presents (value-ref x))))
         (:rows ((:records source))))))

(def ^:private item-view-prop
  {:type :value :is "views"
   :doc "a view to show each item by, in place of its link: the name of a component that presents the item's type (\"wine-brief-view\"), or several ([\"wine-brief-view\" \"review-brief\"]) where the items are of more than one kind — each item is shown by the first that is a view of it, and one none of them presents is its link. Where the component says what its plain values present (:presents), a value is shown the same way, by a view that presents that type"})

(def ^:private tile-sizes "How wide a tile is at least, by name." #{"small" "medium" "large"})

(register! :tiles
  {:kind :container
   :doc "children as tiles of one width, as many to a line as the box has room for, the rest on the lines after: cards, counts, anything of which there are several alike. Given a :source, a tile for each object in its first column, before any children"
   :needs #{:inspect}
   :props {:size   {:type :string :doc "the least a tile is wide: \"small\", \"medium\" (the default) or \"large\""}
           :source {:type :source :doc "the objects to make tiles of: one for each row of its result, the entity in the first column"}
           :presents {:type :type
                      :doc "with a :source, the presentation type of each row's first value when it is not an entity (an ingredient, a year): the value is then a presentation, and its tile a view that presents that type"}
           :view   {:type :value :is "views"
                    :doc "with a :source, the view each object's tile is: the name of a component that presents its type, or several where the objects are of more than one kind (each is shown by the first that is a view of it). With none named, the first view its type has; an object with no such view is its link. Where the tiles say what their plain values present (:presents), a value's tile is found the same way, among the views that present that type"}}
   :render (fn [{:keys [draw] :as ctx} {:keys [size source presents view]} children]
             (let [tile  #(str "<div class=\"ui-tile\">" % "</div>")
                   names (or (view-names view) ["*"])
                   type  (type-key presents)
                   items (when source
                           (if (:waiting source)
                             ""
                             (try (let [{:keys [rows]} (cells source (when type [type]))]
                                    (apply str (map (fn [[head] ref]
                                                      (tile (if-let [found (item-view ctx names ref (when (value? ref) type))] ((:draw found)) head)))
                                                    rows (row-refs source type))))
                                  (catch #?(:clj Exception :cljs :default) e
                                    (tile (str "<span class=\"g-err mono\">query error: " (esc (or (ex-message e) (str e))) "</span>"))))))]
               (str "<div class=\"ui-tiles ui-tiles-" (if (tile-sizes size) size "medium") "\""
                    (when source (str " data-source=\"" (esc (name (:name source))) "\"")) ">"
                    items
                    (apply str (map #(tile (draw %)) children)) "</div>")))
   :pane (fn [ctx {:keys [size source presents view]} _]
           (let [names (or (view-names view) ["*"])
                 type  (type-key presents)]
             (cond-> {"size" (if (tile-sizes size) size "medium")}
               (and source (not (:waiting source)))
               (merge (try (let [{:keys [rows]} (data-cells source (when type [type]))]
                             {"items" (vec (map (fn [[head] ref]
                                                  (let [found (item-view ctx names ref (when (value? ref) type))]
                                                    (cond-> {"item" head} found (assoc "view" (name (:tag found)) "pane" ((:pane found))))))
                                                rows (row-refs source type)))})
                           (catch #?(:clj Exception :cljs :default) e
                             {"problem" (or (ex-message e) (str e))}))))))})

(defn- tab-shown
  "Which of a :tabs' children is shown: the one whose title its slot holds, else the first."
  [titles slot]
  (let [held (str (slot-value (:value slot)))
        at   (first (keep-indexed (fn [i t] (when (= t held) i)) titles))]
    (or at 0)))

(register! :tabs
  {:kind :container
   :doc "its children one at a time, a tab for each: the one whose tab was chosen is shown, the first to begin with. Which is shown is in a slot, so it is in the address and comes back with it"
   :props {:titles {:type :value :required true :doc "what each child's tab is called, in order: [\"Works\" \"Circle\"]"}
           :slot   {:type :slot :required true :doc "the slot that holds the title of the one shown"}}
   :render (fn [{:keys [draw]} {:keys [titles slot]} children]
             (let [titles (mapv str (when (sequential? titles) titles))
                   shown  (tab-shown titles slot)]
               (str "<div class=\"ui-tabbed\" data-slot=\"" (esc (name (:name slot))) "\"><div class=\"ui-tabs\" role=\"tablist\">"
                    (apply str (map-indexed
                                (fn [i title]
                                  (str "<button role=\"tab\"" (when (= i shown) " class=\"active\"")
                                       " aria-selected=\"" (if (= i shown) "true" "false") "\""
                                       (command-attr ["set-slot" (name (:name slot)) (str value-mark title)]) ">" (esc title) "</button>"))
                                titles))
                    "</div><div class=\"ui-tab-body\" role=\"tabpanel\">"
                    (when-let [child (nth (vec children) shown nil)] (draw child))
                    "</div></div>")))
   ;; every child's pane is carried; a port shows the one chosen and runs a tab's command
   :pane (fn [_ {:keys [titles slot]} _]
           (let [titles (mapv str (when (sequential? titles) titles))]
             {"slot"  (name (:name slot))
              "shown" (tab-shown titles slot)
              "tabs"  (vec (for [title titles]
                             (gadget "push-button" :label title
                                     :activate ["set-slot" (name (:name slot)) (str value-mark title)])))}))})

(defn- summary-line
  "A :details's summary: what is written, and where it has a :source the first
  value of that — how many there are — after it, in brackets."
  [summary source]
  (let [n (first (source-strings source))]
    (str summary (when (seq (str n)) (str " (" n ")")))))

(register! :details
  {:kind :container
   :doc "its children folded away under a line that says what they are, opened by whoever wants them: what is secondary, or long"
   :props {:summary {:type :string :required true :doc "the line that is always shown"}
           :source  {:type :source :doc "a source whose first value follows the summary, in brackets: how many are folded away (a count)"}
           :open    {:type :value :doc "true: open to begin with"}
           :slot    {:type :slot :doc "a slot that opens it to begin with where it holds anything: an address can ask for it open (?health=1)"}}
   :render (fn [{:keys [draw]} {:keys [summary source open slot]} children]
             (str "<details class=\"ui-details\"" (when (or open (some? (:value slot))) " open") "><summary>" (esc (summary-line summary source)) "</summary>"
                  "<div class=\"ui-details-body\">" (apply str (map draw children)) "</div></details>"))
   :pane (fn [_ {:keys [summary source open slot]} _] {"summary" (summary-line summary source) "open" (boolean (or open (some? (:value slot))))})})

(register! :divider
  {:kind :control
   :doc "a rule between what is above it and what is below"
   :props {}
   :prepare (fn [_ _ _] {})
   :html (fn [_ _ _ _] "<hr class=\"ui-divider\">")})

(register! :link
  {:kind :control
   :doc "a link to an address of the application (a screen, a page), followed through its routes: one written, or one for each row of a source"
   :props {:to     {:type :string :doc "the address: \"/ui/browse\""}
           :label  {:type :string :doc "what it says (the address, if absent)"}
           :source {:type :source :doc "in place of :to, a source whose rows give the links: each an address, then what it says (an entity as its title); nothing is drawn where it has no row"}}
   ;; (one link is \"address\" and \"label\"; a source's further rows are in \"links\")
   :prepare (fn [_ {:keys [to label source]} _]
              (let [text  (fn [x] (if (map? x) (or (:title x) (:ref x)) x))
                    links (if source
                            (vec (for [[address said] (rows-of source)
                                       :let [address (str (text address))]
                                       :when (seq address)]
                                   {"address" address "label" (str (or label (text said) address))}))
                            [{"address" (str to) "label" (str (or label to))}])]
                (cond-> {"address" (get (first links) "address" "") "label" (get (first links) "label" "")}
                  (next links) (assoc "links" links))))
   :html (fn [{:strs [address label links]} _ _ _]
           (str/join ", "
                     (for [{:strs [address label]} (or links (when (seq address) [{"address" address "label" label}]))]
                       (str "<a class=\"ui-link\" href=\"" (esc address) "\">" (esc label) "</a>"))))})

;; ------------------------------------------------- sheets, and accepting values
;;
;; A sheet is a surface over the UI: a :dialog shows any components in one. A
;; command that lacks an argument which is a value — not something on the screen to
;; point at — is given it in a sheet: the fields of a view that :accepts the
;; command, or, where there is none, a field for each such argument. The view says
;; which of its sources holds each argument (:args), and those sources are
;; components' data — a :field's text, a :menu's choice — read in the browser when
;; the sheet is accepted.

(register! :dialog
  {:kind :container
   :doc "a sheet over the UI showing its children — any components, a whole view — while a slot holds something; its ✕ (or Esc) empties the slot"
   :props {:slot  {:type :slot :required true :doc "the slot that opens it: shown while it holds a value"}
           :title {:type :string :doc "what the sheet is headed"}}
   :render (fn [{:keys [draw]} {:keys [slot title]} children]
             (let [v     (:value slot)
                   open? (not (or (nil? v) (= "" v) (false? v)))]
               (str "<dialog class=\"ui-sheet\" data-sheet=\"" (esc (name (:name slot))) "\"" (when open? " data-open=\"1\"") ">"
                    "<header class=\"ui-sheet-head\"><span class=\"ui-sheet-title\">" (esc (str title)) "</span>"
                    "<button class=\"ui-sheet-close\" aria-label=\"close\"" (command-attr ["clear-slot" (name (:name slot))]) ">✕</button></header>"
                    "<div class=\"ui-sheet-body\">" (apply str (map draw children)) "</div>"
                    ;; where what a click would do is said while the sheet is open: its place
                    ;; is kept, so nothing moves when it is written
                    "<div class=\"ui-pointer-doc mono\" aria-live=\"off\"></div>"
                    "</dialog>")))
   :pane (fn [_ {:keys [slot title]} _]
           (let [slot-name (name (:name slot))
                 v         (:value slot)
                 open?     (not (or (nil? v) (= "" v) (false? v)))]
             (cond-> {"slot" slot-name
                      "open" open?
                      "close" (gadget "push-button" :label "close" :activate ["clear-slot" slot-name])}
               title (assoc "title" title))))})


(declare ^:private option-value)

(register! :field
  {:kind :control
   :doc "a text field whose text stays in the browser: it provides what is typed in it (:value) to whatever reads it when a command is issued — an argument of a view that :accepts a command. (An :input, by contrast, puts what is typed in a slot, and the UI is drawn again.)"
   :props {:label       {:type :string :doc "a label before it"}
           :placeholder {:type :string :doc "what to show while it is empty"}
           :value       {:type :string :doc "what it holds to begin with"}
           :initial     {:type :source :doc "in place of :value: a source whose first value it holds to begin with"}
           :lines       {:type :number :doc "lines of text it shows: more than one, a text area (for prose, a note)"}
           :code        {:type :value  :doc "true when what is typed is code, a query, a ref or Markdown source rather than prose"}
           :source      {:type :source :doc "what it completes to as it is typed: a source's rows — the first column the value (an entity gives its ref), the second what it is called (an entity's title if absent). Of a long result (more than fifty) the field comes with the first and asks for those that fit as it is typed"}
           :strict      {:type :value  :doc "true when only one of the :source's values is accepted: what is typed must be one of them, or what exactly one of them is called (then that one is what it holds)"}
           :decides     {:type :value  :doc "true, in a sheet, when what it holds decides how another of the sheet's values is asked for (the attribute that value is of): when it changes the sheet is made again from what its fields hold (the command sheet-follow)"}}
   :provides {:value {:doc "what is typed in it (read in the browser)" :columns ["value"] :live true
                      :rows (fn [_ {:keys [value initial]} _]
                              (let [value (or value (some-> initial rows-of ffirst option-value))]
                                (if (seq value) [[value]] [])))}}
   ;; a field holding its text, provided under its live name
   :prepare (fn [_ {:keys [label placeholder value initial as lines code source strict decides]} _]
              (let [area? (and (number? lines) (> lines 1))
                    value (or value (some-> initial rows-of ffirst option-value))
                    ;; in the order of what they are called: found as they are read
                    options (when (and source (not area?)) (views/row-options (rows-of source)))
                    ;; more than a field is sent with: it says what to ask for the
                    ;; rest (a query's result; a component's data is all there is)
                    complete (when (and as (:text source) (> (count options) interact/completion-limit))
                               {"q" (:text source) "in" (vec (:inputs source)) "total" (count options)})]
                (cond-> {"gadget" (cond-> (gadget (if area? "text-area" "text-field")
                                                  :value (str (or value ""))
                                                  :placeholder placeholder
                                                  :code (when code true)
                                                  :options (not-empty options)
                                                  :strict (when (and strict (seq options)) true)
                                                  :complete complete
                                                  :decides (when (and decides as (not area?)) true)
                                                  :live (when as (live-name as :value)))
                                    area? (assoc "lines" (long lines)))}
                  label (assoc "label" label))))
   :html (fn [{:strs [label gadget]} _ _ _]
           (str "<label class=\"ui-input ui-field\">"
                (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                (gadget-html gadget)
                "</label>"))})

(defn- read-rows
  "Rows as written (EDN: a vector of vectors) -> the rows, or [] where the text
  is not that."
  [text]
  (let [v (try (edn/read-string {:readers {}} (str text)) (catch #?(:clj Exception :cljs :default) _ nil))]
    (if (and (sequential? v) (every? sequential? v)) (mapv vec v) [])))

(defn grid-value
  "A grid's rows as they stand, as written (EDN: a vector of rows) — what the
  :grid component provides, made of what its cells hold. `columns` are the
  gadget's ([{\"name\" \"edn\"} ...]) and `rows` each row's cells as text: a cell
  of a column of data is what its text reads as (the text itself where it does not
  read), any other its text; a row's empty cells at its end are left out, and a
  row with nothing in it is no row. (What the browser's script makes of the page:
  co.fwoar.moldable.grid.)"
  [columns rows]
  (let [cell (fn [i text]
               (let [text (str text)]
                 (if (and (get (nth columns i nil) "edn") (seq (str/trim text)))
                   (try (edn/read-string {:readers {}} text)
                        (catch #?(:clj Exception :cljs :default) _ text))
                   text)))]
    (g/print-form
     (vec (for [row rows
                :let [kept (loop [cells (vec (map-indexed cell row))]
                             (if (and (seq cells) (let [c (peek cells)] (or (nil? c) (= "" c))))
                               (recur (pop cells))
                               cells))]
                :when (seq kept)]
            kept)))))

(register! :grid
  {:kind :control
   :doc "rows to edit: a table with a box in every cell, a ✕ to take a row out and a button to add one. Its rows stay in the browser: it provides them as written (:value, EDN: a vector of rows) to whatever reads it — a view that :edits a kind of value. A column is a name, or [name :edn] for one whose cells hold data and not text; a row's empty cells at its end are left out"
   :props {:columns {:type :value :required true :doc "the columns: [name ...], a column whose cells are data as [name :edn]"}
           :rows    {:type :string :doc "the rows to begin with, as written: [[cell ...] ...]"}}
   :provides {:value {:doc "the rows as they now stand, as written (read in the browser)" :columns ["value"] :live true
                      :rows (fn [_ {:keys [rows]} _] (if (seq rows) [[rows]] []))}}
   ;; a gadget of a class of its own: its columns, each row's cells as the text in
   ;; their boxes, and the rows as written — what it holds, under its live name,
   ;; until a cell is changed (a port then makes them again: `grid-value`)
   :prepare (fn [_ {:keys [columns rows as]} _]
              (let [cols (vec (for [c columns]
                                (if (sequential? c)
                                  (cond-> {"name" (str (first c))} (= :edn (second c)) (assoc "edn" true))
                                  {"name" (str c)})))
                    rows (read-rows rows)]
                {"gadget" (gadget "grid"
                                  :columns cols
                                  :rows (vec (for [r rows]
                                               (vec (map-indexed (fn [i {:strs [edn]}]
                                                                   (let [v (nth r i nil)]
                                                                     (cond (nil? v) "" edn (g/print-form v) :else (str v))))
                                                                 cols))))
                                  :value (g/print-form rows)
                                  :live (when as (live-name as :value)))}))
   :html (fn [{{:strs [columns rows value live]} "gadget"} _ _ _]
           (let [cell (fn [{:strs [edn]} text]
                        (str "<td><input type=\"text\" spellcheck=\"false\" autocomplete=\"off\"" (when edn " data-edn")
                             " value=\"" (esc text) "\" /></td>"))
                 row  (fn [r] (str "<tr>" (apply str (map-indexed (fn [i c] (cell c (nth r i ""))) columns))
                                   "<td><button type=\"button\" class=\"ui-grid-remove\" data-grid-remove title=\"take this row out\">✕</button></td></tr>"))]
             (str "<div class=\"ui-grid\">"
                  ;; the rows as written: what the script keeps up to date and a reader takes
                  "<input type=\"hidden\" class=\"ui-grid-value\"" (when live (str " data-live=\"" (esc live) "\""))
                  " value=\"" (esc value) "\" />"
                  "<table><thead><tr>" (apply str (for [c columns] (str "<th>" (esc (get c "name")) "</th>"))) "<th></th></tr></thead>"
                  "<tbody>" (apply str (map row rows)) "</tbody></table>"
                  ;; a row to copy when one is added
                  "<template>" (row []) "</template>"
                  "<button type=\"button\" class=\"ui-button ui-grid-add\" data-grid-add>+ row</button></div>")))})

;; What a value edited in place is changed from, as its command is given it: a
;; plain value, tagged as one (text that begins with a mark is still text) — and
;; where nothing is held, the empty text, which is an argument the command has
;; (nothing at all would be one it lacks, and be asked for in a sheet).
(defn- held-value [v] {"value" (str (or v ""))})

(register! :edit
  {:kind :container
   :doc "a value edited in place, through the view that edits its kind: [:edit {:is \"routes\" :value [:state :routes] :command [:set-slot :routes]}] shows the value in the view that :edits a \"routes\" (a plain :field where no view edits the kind, or none is said), and when what that view holds changes it runs the command with the new value last, as written (a plain value). It takes no children: the view is put in it when the document is expanded — or one, a node named with :as, which is then its view, drawn with no wrapper — the command and the live name are put on the element that holds the value: [:edit {:command [:design-set-prop \"title\"]} [:property-field {:as :title :name \"title\"}]]"
   :props {:is      {:type :string :doc "the kind of value it is: what the view that :edits it is found by (as a property's :is, a command argument's kind)"}
           :value   {:type :string :doc "the value as it stands, as written — or [:state slot] for what a slot holds"}
           :current {:type :source :doc "in place of :value: a source whose first value is what is held now (an attribute of an object, read by a query). The view shows it as it is drawn, and the command is given it before the new value — what a change is from: [:edit {:is \"text\" :current :held :command [:change [:prop :object] \":task/detail\"]}] runs [:change object attribute held new]"}
           :command {:type :command :required true :doc "the command run when the value changes, the new value its last argument — after the :current value, where that is given: [:set-slot :routes]"}
           :label   {:type :string :doc "a label before it"}
           :live    {:type :string :doc "the live name the edited value is read under: the framework's own, set when the document is expanded (name the node with :as to choose it: \"<as>/value\")"}
           :bare    {:type :value :doc "the framework's own, set when the document is expanded for an :edit written with its view: no wrapper is drawn, and what it would say is said by the element that holds the value"}}
   ;; a wrapper that names the live value and the command: the one listener issues
   ;; the command when the element holding that value changes. Written with its view
   ;; (:bare), there is no wrapper: the element holding the value under the live name
   ;; carries both, so what is drawn is the view's own markup and nothing around it.
   :render (fn [{:keys [draw]} {:keys [command label live current bare]} children]
             (let [says  (str (when live (str " data-edit-live=\"" (esc live) "\""))
                              (when (vector? command)
                                (str " data-edit-command=\"" (attr-json (plain (cond-> command current (conj (held-value (first-value current)))))) "\"")))
                   label (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                   inner (apply str (map draw children))
                   held  (when live (str " data-live=\"" (esc live) "\""))
                   at    (when (and bare held) (str/index-of inner held))]
               (if at
                 (str label (subs inner 0 at) says (subs inner at))
                 (str "<div class=\"ui-edit\"" says ">" label inner "</div>"))))
   ;; for a port: the name its child holds the value under (\"edits\"), the command
   ;; a new value runs (\"changed\") and the value as drawn (to tell a new one by)
   :pane (fn [_ {:keys [command label live value current]} _]
           (let [value (if current (first-value current) value)]
             (cond-> {}
               live              (assoc "edits" live)
               (vector? command) (assoc "changed" (plain (cond-> command current (conj (held-value value)))))
               (string? value)   (assoc "value" value)
               label             (assoc "label" label))))})

(register! :acceptor
  {:kind :container
   :doc "a value of a kind asked for, through the view that edits that kind: [:acceptor {:type \"files\" :as :chosen}] shows the view that :edits a \"files\", holding nothing yet and running no command, and offers what is chosen in it under its name, as any component's data is read ({:from :chosen :relation :value}: an argument of a view that :accepts a command). Where an :edit changes a value that stands, this asks for a new one. Only a kind some view edits can be asked for: there is no plain field in its place. It takes no children: the view is put in it when the document is expanded"
   :props {:type  {:type :string :required true :is "accepted-kind" :doc "the kind of value asked for: what the view that :edits it is found by — one that some view edits"}
           :label {:type :string :doc "a label before it"}
           :live  {:type :string :doc "the live name what is chosen is read under: the framework's own, set when the document is expanded (name the node with :as to choose it)"}}
   :render (fn [{:keys [draw]} {:keys [label live]} children]
             (str "<div class=\"ui-acceptor\"" (when live (str " data-acceptor-live=\"" (esc live) "\"")) ">"
                  (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                  (apply str (map draw children))
                  "</div>"))
   ;; for a port: the name its child holds what is chosen under (\"accepts\")
   :pane (fn [_ {:keys [label live type]} _]
           (cond-> {}
             live         (assoc "accepts" live)
             (string? type) (assoc "kind" type)
             label        (assoc "label" label)))})

(defn- option-value
  "What a row's first column is as an option's value: an entity its ref, anything
  else as it is written."
  [v]
  (str (if (map? v) (:ref v) v)))

(defn- long-menu?
  "Is a menu's source more than a menu is sent with (`interact/completion-limit`)?
  A query's result only: a component's data is all there is, and is not asked for."
  [source rows]
  (boolean (and (:text source) (> (count rows) interact/completion-limit))))

(defn- menu-choice
  "What a menu begins on: the first value of `initial` (a source) where it is among
  `source`'s, else the first row's — of a long source (`long-menu?`: no menu, a
  field that is searched), nothing."
  [source initial]
  (let [rows   (rows-of source)
        values (map (comp option-value first) rows)
        want   (some-> initial rows-of ffirst option-value)]
    (or (some #{want} values) (when-not (long-menu? source rows) (first values)))))

(defn- long-menu
  "The gadget of a menu over more than a menu is sent with: a field that
  completes among the source's rows and accepts nothing else — sent the first
  fifty, the rest asked of the store as it is typed (as a :field with a :source
  that is :strict; `value-changed`, the command a choice runs, for a menu that acts)."
  [source rows {:keys [value live value-changed]}]
  (let [options (views/row-options rows)]
    (gadget "text-field"
            :value (str (or value ""))
            :options options
            :strict true
            :complete {"q" (:text source) "in" (vec (:inputs source)) "total" (count options)}
            :value-changed value-changed
            :live live)))

(register! :menu
  {:kind :view
   :doc "a menu of a source's rows — the first column the value (an entity gives its ref), the second what is shown (an entity's title if absent). Over a query that finds more than fifty it is no menu but a field that completes among them and accepts nothing else: sent the first fifty, the rest found as it is typed (and it begins empty unless :initial or :current says otherwise). Given a :command, choosing runs it (with :current, a menu that changes what an object holds: [:menu {:source :statuses :current :status :command [:change [:prop :object] \":task/status\"]}]). Otherwise it is one whose choice stays in the browser: it provides the value chosen (:value) to whatever reads it when a command is issued. It begins on what :initial says, else the first row; and where it says :remember, on what was chosen here the last time"
   :props {:source   {:type :source :required true :doc "what to choose among: value, label"}
           :label    {:type :string :doc "a label before it"}
           :command  {:type :command :doc "a command run when one is chosen, the choice its last argument — after the :current value, where that is given: [:change [:prop :object] \":task/status\"] becomes [:change object attribute current chosen]"}
           :current  {:type :source :doc "with :command: a source whose first value is what is held now — the menu begins on it, and the command is given it before the choice (what a change is from)"}
           :initial  {:type :source :doc "what is chosen to begin with: this source's first value, where it is one of the options (else the first row)"}
           :remember {:type :string :doc "a name the port keeps the last choice accepted here under, to begin with it the next time (where it is still one of the options)"}}
   :provides {:value {:doc "the value chosen (read in the browser)" :columns ["value"] :live true
                      :rows (fn [_ {:keys [source initial]} _] (if-let [v (menu-choice source initial)] [[v]] []))}}
   ;; a menu holding its choice, provided under its live name
   :prepare (fn [_ {:keys [source label as initial remember command current]} _]
              (cond-> (view-pane source
                                 (fn [source]
                                   (let [rows    (rows-of source)
                                         long?   (long-menu? source rows)
                                         options (vec (for [[value shown] (when-not long? rows)]
                                                        {"value" (option-value value)
                                                         "text"  (str (cond (map? shown)  (or (:title shown) (:ref shown))
                                                                            (some? shown) shown
                                                                            (map? value)  (or (:title value) (:ref value))
                                                                            :else         value))}))]
                                     {"gadget" (cond
                                                 ;; a menu that acts: it shows what is held now, and
                                                 ;; another choice runs the command with both
                                                 command
                                                 (let [now  (when current (some-> (rows-of current) ffirst option-value))
                                                       held (when (some #(= now (option-value (first %))) rows) now)
                                                       run  (plain (cond-> command current (conj now)))]
                                                   (if long?
                                                     (long-menu source rows {:value held :value-changed run})
                                                     (gadget "option-pane"
                                                             :value-changed run
                                                             :options options
                                                             :none (when-not held "")
                                                             :value held)))
                                                 ;; more than a menu is sent with: a field searched as it is typed
                                                 long?
                                                 (long-menu source rows {:value (menu-choice source initial)
                                                                    :live (when as (live-name as :value))})
                                                 :else
                                                 (gadget "option-pane"
                                                         :options options
                                                         :value (menu-choice source initial)
                                                         :remember remember
                                                         :live (when as (live-name as :value))))})))
                label (assoc "label" label)))
   :html (fn [{:strs [label] g "gadget"} _ {:keys [as]} _]
           (str "<label class=\"ui-input " (if (= "text-field" (get g "class")) "ui-field" "ui-select") "\">"
                (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                (gadget-html (or g (gadget "option-pane" :options [] :live (when as (live-name as :value)))))
                "</label>"))})

(defn editing
  "The composite that edits a kind of value (it :edits that kind) -> [tag
  definition], or nil. A property that says what kind of value it holds (:is) is
  edited by it wherever properties are edited."
  [library kind]
  (first (filter (fn [[_ d]] (= (str kind) (:edits d))) (sort-by key library))))

(defn edit-view
  "A view that :edits a kind of value, made ready to be shown: it is given the
  value as it stands, as written (its :value prop). -> {:title :doc (a document
  to draw) :value (the live source the edited value is read from)}. Given a
  name (`as`), the instance is called that and its value is read under it.
  `given` is what else is known where the value is asked for ({prop value}: a
  command's other arguments, by name — the object, the attribute the value is
  of): the view is given each it has a prop for, so it can edit by more than the
  value alone."
  ([tag d value] (edit-view tag d value nil))
  ([tag d value as] (edit-view tag d value as nil))
  ([tag d value as given]
   (let [{:keys [from relation]} (get (:sources d) (:value d))]
     {:title (or (:title d) (name tag))
      :doc   {:ui/title  (or (:title d) (name tag))
              :ui/layout [tag (cond-> (into {} (for [[k v] given
                                                     :let [k (keyword (name k))]
                                                     :when (and (some? v) (not (#{:value :as} k))
                                                                (contains? (:props d) k))]
                                                 [k v]))
                                (and (contains? (:props d) :value) (some? value)) (assoc :value value)
                                as (assoc :as as))]}
      :value (live-name (or as from) relation)})))

(defn attribute-kinds
  "What a value of an attribute is, read from the attribute as the graph has it
  (the schema's attributes are entities: :attr/ident …) -> {:ident keyword
  :kinds [kind ...] :values? (whether the schema lists the values it may hold)},
  or nil where the graph has no such attribute. The kinds are what a view that
  :edits a value of it is looked for by, the most particular first: what the
  attribute is for (its :attr/role — \"text\", \"title\" …), \"choice\" where
  its values are listed (:attr/values), then what it holds (:attr/kind: \"ref\"
  or \"value\"). `attribute` is its name as written (\":task/status\") or a
  keyword. Nothing here knows an attribute by name."
  [db attribute]
  (let [text  (str/trim (str (if (keyword? attribute) (subs (str attribute) 1) attribute)))
        text  (if (str/starts-with? text ":") (subs text 1) text)
        ident (when (seq text) (keyword text))
        of    (fn [a] (try (vec (sort (map (comp str first)
                                           (g/run-query db (pr-str [:find '?v :where ['?s :attr/ident ident] ['?s a '?v]])))))
                           (catch #?(:clj Exception :cljs :default) _ nil)))]
    (when (and db ident)
      (let [kind (of :attr/kind) role (of :attr/role) values (of :attr/values)]
        (when (or (seq kind) (seq role) (seq values))
          {:ident   ident
           :values? (boolean (seq values))
           :kinds   (vec (distinct (concat role (when (seq values) ["choice"]) kind)))})))))

(defn- held-now
  "What the object `ref` names holds of an attribute (`attr`: what
  `attribute-kinds` gave), as text — another object as its ref — or nil where
  there is no such object, it holds nothing, or it holds more than one value."
  [db ref attr]
  (when (and db (seq (str ref)))
    (let [rows (try (g/run-query db (pr-str [:find '?v :in '$ '?e :where ['?e (:ident attr) '?v]]) (str ref))
                    (catch #?(:clj Exception :cljs :default) _ nil))
          v    (when (= 1 (count rows)) (ffirst rows))]
      (cond (nil? v) nil
            (and (number? v) (some #{"ref"} (:kinds attr))) (:ref (g/describe db v))
            :else (not-empty (str v))))))

(defn- drawn-natively?
  "Is a view made only of components a native port draws (none an HTML island)?
  A port's sheet reads an argument from a gadget it keeps: a view it cannot draw
  as panes would hold nothing to read."
  [library d]
  (letfn [(ok? [node depth]
            (or (not (and (vector? node) (keyword? (first node))))
                (let [[tag _ kids] (node-parts node)]
                  (and (if-let [inner (get library tag)]
                         (and (< depth max-depth) (ok? (:layout inner) (inc depth)))
                         (not= :island (:kind (@registry tag))))
                       (every? #(ok? % depth) kids)))))]
    (ok? (:layout d) 0)))

(defn accepting
  "The composite that gathers a command's arguments (it :accepts the command) ->
  [tag definition], or nil. `ui`: the document the command is run in, where the
  port says — a view that accepts that document's own command (`:accepts
  {:command <name> :ui <document>}`) comes before one that accepts the name
  alone, and is found for no other document. Of two, the first by tag. A view
  with a button of its own for the command (`issues-own?`) is drawn where it
  stands, and is never a sheet's."
  ([library command] (accepting library command nil))
  ([library command ui]
   (when (seq (some-> command name))
     (let [command (keyword (name command))
           ui      (some-> ui name not-empty keyword)
           views   (for [[tag d] (sort-by key library)
                         :let [a (accepted-command d)]
                         :when (and (= command (:command a)) (not (issues-own? d)))]
                     [tag d (:ui a)])
           found   (or (when ui (first (filter (fn [[_ _ of]] (= ui of)) views)))
                       (first (filter (fn [[_ _ of]] (nil? of)) views)))]
       (when found (vec (take 2 found)))))))

(defn accepting-type
  "The composite that accepts an argument of a presentation type (it `:accepts
  {:type <type>}`) -> [tag definition], or nil: the one for `type` itself, else
  for the nearest of its supertypes that has one (`supers`: a type's declared
  supertypes; `root` where the chain ends); of two for one type, the first by tag."
  [library supers root type]
  (let [by-type (reduce (fn [m [tag d]] (if-let [t (accepted-type d)] (update m t #(or % [tag d])) m))
                        {} (sort-by key library))]
    (when (seq by-type)
      (some by-type (interact/chain-from supers root [(keyword (name type))])))))

(defn accept-view
  "A view that :accepts a command, made ready to be shown in a sheet: `supplied`
  is the arguments the command already has ({argument value}), which the view is
  given as its props where it has props of those names. -> {:title :doc (a
  document to draw) :args {argument-name live-name}} — the live source to read
  each argument the view supplies from, once the sheet is accepted. (A view that
  asks for a value through the view that :edits its kind holds an instance of
  it, named with :as, and reads its argument from a source :from that name.)"
  [tag d supplied]
  {:title (or (:title d) (name tag))
   :doc   {:ui/title  (or (:title d) (name tag))
           :ui/layout [tag (into {} (for [[k v] supplied :when (and (contains? (:props d) k) (some? v))] [k v]))]}
   :args  (into {} (for [[arg src] (:args d)
                         :let [{:keys [from relation]} (get (:sources d) src)]
                         :when (and from relation)]
                     [(name arg) (live-name from relation)]))})

(defn signature-view
  "Where no view :accepts a command, the sheet its signature makes: a field for
  each argument (`specs`: [[name type] ...], as the command table has them) —
  for a value (type \"any\", or a type under the value root) a plain field; for
  an object the view that accepts its type (`accepting-type`, in the `:library`
  `opts` gives: a composite that `:accepts {:type <type>}` — the argument's, or
  the nearest supertype's that has one), else a field that completes among the
  objects of that type and accepts nothing else. A view that accepts a type is
  given, where it has props of those names, `:label` (the argument's name),
  `:type` (the argument's own type, which may be a subtype of the one it
  accepts) and `:value` (the object the command already has); its instance is
  named for the argument, so two arguments of one type are read from two live
  sources. -> what `accept-view` gives: {:title :doc :args}. `supplied` is
  {argument value} as the command has them; `title` what the command is called.

  A value that says its kind ([name \"any\" kind]) is asked for through the view
  that :edits that kind, found in the same library: the view stands in the sheet
  in the field's place, given the value as it stands, and the argument is read
  from the view's own live source. (`:native?`: only an editing view a native
  port can draw; an HTML island would leave it nothing to read.) The view is
  also given, where it has props of those names, the command's other arguments
  as it has them.

  A value of the attribute another argument names ([name \"any\" {\"of\"
  argument}], as the `change` command's new value is) says no kind of its own:
  what it is is read from that attribute as the graph has it
  (`attribute-kinds`), and it is asked for through the first view that edits one
  of those kinds; where there is none and the schema lists the attribute's
  values, in a menu of them; else in a plain field — as it is while the command
  does not yet say which attribute."
  ([db doc specs supplied title] (signature-view db doc specs supplied title nil))
  ([db doc specs supplied title {:keys [library native?]}]
   (let [table (types-of-table doc db)
         value-type? (fn [type] (or (= "any" (str type))
                                    (boolean (some #{value-root}
                                                   (interact/chain-from table root-type [(keyword (str type))])))))
         ;; the arguments another's spec names ({:of attribute :on object}): what
         ;; they hold decides how that other is asked for
         deciding (set (for [[_ _ kind] specs :when (map? kind) k ["of" "on" :of :on]
                             :let [other (get kind k)] :when other]
                         (name other)))
         fields (vec (map-indexed
                      (fn [i [arg type kind]]
                        (let [node (keyword (str "arg-" i))
                              held (not-empty (str (get supplied (str arg))))
                              value? (= "any" (str type))
                              ;; a value of the attribute another argument names ({:of
                              ;; argument}): what it is is read from that attribute
                              of    (when (and value? (map? kind)) (some-> (or (get kind "of") (get kind :of)) name))
                              on    (when of (some-> (or (get kind "on") (get kind :on)) name))
                              attr  (when of (attribute-kinds db (get supplied of)))
                              kinds (cond (string? kind) [kind] attr (:kinds attr))
                              ;; what the command has for it, else what the object the
                              ;; command names (:on) holds of that attribute now
                              held  (or held (when (and attr on) (held-now db (get supplied on) attr)))
                              ;; what else the command has: an editing view is given
                              ;; each it has a prop for
                              others (into {} (for [[k v] supplied
                                                    :when (and (not= (str k) (str arg)) (seq (str v)))]
                                                [(keyword (str k)) (str v)]))
                              ;; the view that edits a value of this kind, named for the argument
                              editor (when value?
                                       (some (fn [k]
                                               (when-let [[tag d] (editing library k)]
                                                 (when (or (not native?) (drawn-natively? library d))
                                                   (edit-view tag d held node others))))
                                             kinds))
                              [tag d] (when-not (value-type? type)
                                        (accepting-type library table root-type (str type)))
                              {:keys [from relation]} (when d (get (:sources d) (:value d)))]
                          (cond
                            editor
                            {:arg (str arg) :live (:value editor)
                             :node [:stack [:label (str arg)] (:ui/layout (:doc editor))]}

                            ;; no view edits it, and the attribute's schema lists the
                            ;; values it may hold: a menu of them, beginning on what
                            ;; the command already has
                            (:values? attr)
                            (let [options (keyword (str "arg-" i "-options"))
                                  had     (keyword (str "arg-" i "-held"))]
                              {:arg (str arg) :live (live-name node :value)
                               :sources (cond-> {options {:query [:find '?v :where
                                                                  ['?s :attr/ident (:ident attr)]
                                                                  ['?s :attr/values '?v]]}}
                                          held (assoc had {:query [:find '?v :in '$ '?v] :inputs [held]}))
                               :node [:menu (cond-> {:as node :label (str arg) :source options}
                                              held (assoc :initial had))]})

                            ;; a view accepts the type: it is the argument's field
                            (and d from relation)
                            {:arg  (str arg)
                             :live (live-name (instance-name node from) relation)
                             :node [tag (into {:as node}
                                              (for [[k v] {:label (str arg) :type (str type) :value held}
                                                    :when (and (some? v) (contains? (:props d) k))]
                                                [k v]))]}

                            (value-type? type)
                            {:arg (str arg) :live (live-name node :value)
                             :node [:field (cond-> {:as node :label (str arg)}
                                             held (assoc :value held)
                                             (deciding (str arg)) (assoc :decides true))]}

                            :else
                            (let [options (keyword (str "arg-" i "-options"))]
                              {:arg (str arg) :live (live-name node :value)
                               :sources {options {:query [:find '?e :where ['?e :entity/isa (str type)]]}}
                               :node [:field (cond-> {:as node :label (str arg) :source options :strict true}
                                               held (assoc :value held)
                                               (deciding (str arg)) (assoc :decides true))]}))))
                      specs))]
     {:title title
      :doc   {:ui/title   title
              :ui/sources (into {} (mapcat :sources fields))
              :ui/layout  (into [:stack] (map :node fields))}
      :args  (into {} (for [{:keys [arg live]} fields] [arg live]))})))

(defn accept-panes
  "The view that :accepts `command`, as a pane tree for a sheet (what a native port
  draws where the browser draws `accept-view`'s HTML) -> the tree (`panes`) with
  \"title\" and \"args\" ({argument live-name}: where each argument the view supplies
  is read once the sheet is accepted), or nil when no view accepts it. `supplied`
  is {argument value} as the command has them (tagged `{\"value\" text}`, or a
  marked string `\"=…\"`) and the view is given what it says. `opts` are `panes`' (:state),
  and :specs — the command's arguments ([[name type] ...]) with :doc, what it is
  called: given them, a command no view accepts is asked for in the sheet its
  signature makes (`signature-view`) and the answer is never nil; :types — the
  types of the document the command is run in ({:ui/types …}), which an argument's
  accepting view is found through; and :ui — that document's name, by which a
  view that accepts its own command is found (`accepting`)."
  [snapshot library command supplied opts]
  (let [{:keys [specs types ui] cmd-doc :doc} opts
        opts (dissoc opts :specs :doc :types :ui)]
    (when-let [{:keys [title doc args]}
               (if-let [[tag d] (accepting library command ui)]
                 (accept-view tag d (into {} (for [[k v] supplied] [(keyword k) (interact/plain-value v)])))
                 (when (seq specs)
                   (signature-view (:db snapshot) types specs
                                   (into {} (for [[k v] supplied] [(str k) (interact/plain-value v)]))
                                   (or cmd-doc (str command))
                                   {:library library :native? true})))]
      ;; (a sheet's document has no name to ask for a pending view by)
      (assoc (panes snapshot doc (assoc opts :library library :every-view? true))
             "title" title
             "args" args))))

(defn edited-natively?
  "Does a view edit a `kind` of value that a native port draws (`edit-panes`)?"
  [library kind]
  (boolean (when-let [[_ d] (editing library kind)] (drawn-natively? library d))))

(defn edit-panes
  "The view that :edits a `kind` of value, as a pane tree (what a native port
  draws where the browser draws `edit-view`'s HTML) -> the tree (`panes`) with
  \"title\" and \"value\" (the live name the edited value is read under), or nil
  when no view edits that kind — or the one that does is an HTML island a port
  cannot read a value from. `value` is the value as it stands, as written; `opts`
  are `panes`'."
  [snapshot library kind value opts]
  (when-let [[tag d] (editing library kind)]
    (when (drawn-natively? library d)
      (let [{:keys [title doc] live :value} (edit-view tag d value)]
        (assoc (panes snapshot doc (assoc opts :library library :every-view? true))
               "title" title
               "value" live)))))

(defn rows-source
  "A source handle over rows at hand, for drawing a component outside a
  document (`draw-component`)."
  [source-name columns rows]
  {:name source-name :text "" :inputs []
   :records (fn [] {:columns columns :rows rows})
   :strings (fn [] (mapv str (vec (distinct (remove #(or (nil? %) (coll? %)) (map first rows))))))})

(defn draw-component
  "Draw one code component by itself: `props` as it would be handed them (a
  source as a handle: `rows-source`) and `ctx` the capabilities it needs. For a
  script that adds to a drawn UI one more of what a component draws — a note
  just filed — by the component's own code."
  [tag props ctx]
  ((:render (@registry tag)) (assoc ctx :tag tag) props nil))

(def view-rows
  "How many rows a table whose cells are views draws at a time: a view is a
  drawing with queries of its own, where a link is a word."
  100)

(defn- column-views
  "A table's :views prop as the names it gives each column: [names-or-nil ...],
  or nil where no column names a view."
  [views]
  (when (sequential? views)
    (let [per (mapv view-names views)]
      (when (some some? per) per))))

(defn- table-order
  "How a table stands, read from what its :sort slot holds — \"<column>\",
  \"<column> desc\", \"<column> asc <rows>\" (a plain value: marked) -> {:sort
  :desc :limit}, each only where the text says it."
  [slot]
  (let [held (:value slot)
        text (when (string? held) (if (value? held) (subs held (count value-mark)) held))
        [col dir rows] (when text (remove str/blank? (str/split text #" ")))
        number (fn [x] (when (and x (re-matches #"\d+" x))
                         (parse-long x)))]
    (cond-> {}
      (number col)          (assoc :sort (number col))
      (#{"asc" "desc"} dir) (assoc :desc (= "desc" dir))
      (number rows)         (assoc :limit (number rows)))))

(defn- order-value
  "What the :sort slot is given for a table sorted by `col`, `desc` or not, with
  `rows` of it shown (nil: the first of them)."
  [col desc rows]
  (str value-mark col " " (if desc "desc" "asc") (when rows (str " " rows))))

(defn- chosen-of
  "What a table's :chosen slot holds, as a test of what a row names -> (fn [cell])
  as `co.fwoar.moldable.views` asks it ({:ref} an entity, {:value} a plain
  value), or nil where it holds nothing (or the table has no such slot)."
  [slot]
  (let [held (:value slot)]
    (when (and (string? held) (seq held))
      (fn [{:keys [ref value]}]
        (if (some? ref) (= ref held) (= (value-ref value) held))))))

(defn- chosen-rows
  "Which of a table pane's rows hold what its :chosen slot does -> [index ...]: a
  cell that is that entity's presentation, or that plain value's."
  [slot rows]
  (if-let [chosen? (chosen-of slot)]
    (vec (keep-indexed (fn [i row]
                         (when (some (fn [cell]
                                       (when (map? cell)
                                         (let [object (get cell "object")]
                                           (cond (get cell "value") (chosen? {:value object})
                                                 (some? object)     (chosen? {:ref object})))))
                                     row)
                           i))
                       rows))
    []))

(register! :table
  {:kind :view :doc "the result as a sortable table" :main "table"
   :needs #{:inspect}
   :props (assoc view-props
                 :presents {:type :types
                            :doc "a presentation type per column, for plain values: [:course nil] makes the first column's values clickable as courses"}
                 :columns  {:type :value
                            :doc "what each column is headed, one per column: [\"type\" \"objects\"]; a column with none (nil) is headed by its variable's name"}
                 :views    {:type :value
                            :doc "a view per column to show its objects by, in place of their links: [nil \"wine-brief-view\"] — the name of a component that presents the object's type, or several ([\"wine-brief-view\" \"review-brief\"]) where a column holds more than one kind; nil leaves the column as it is. An object none of a column's views presents is its link. A column of plain values that says their type (:presents) is shown the same way, by a view that presents that type. A table with views is drawn through the document, so it is sorted and shown further only where it is given a :sort slot: without one it shows its first hundred rows and no more"}
                 :sort     {:type :slot
                            :doc "with :views, the slot that holds how the table is sorted and how far it is shown (\"1 desc\", \"1 desc 200\"): a column's heading and the line under a long table are then commands that put that there, and the order is in the address"}
                 :chosen   {:type :slot
                            :doc "the slot that holds what is chosen from the table: the row that holds it is marked, as a platform marks a list's selection. A table in a :list-detail's collection is given the slot of the first inspector of its detail, unless it names one"})
   :render (fn [ctx {:keys [source title presents columns views sort chosen]} _]
             (let [types (when presents (mapv #(when % (name %)) presents))
                   heads (when (sequential? columns) (mapv #(when % (str %)) columns))
                   per   (column-views views)
                   slot  (when sort (name (:name sort)))]
               (view-figure ctx source {:title title :explorer "table"
                                        :attrs (str (when types (str " data-types=\"" (attr-json types) "\""))
                                                    (when heads (str " data-headings=\"" (attr-json heads) "\"")))}
                            (fn [source]
                              (let [opts (cond-> {:types types :headings heads :chosen (chosen-of chosen)}
                                           ;; cells that are views: the document draws the table each time,
                                           ;; so how it is sorted is the document's state and not the browser's
                                           per (merge {:limit view-rows}
                                                      (table-order sort)
                                                      {:cell  (fn [i ref]
                                                                (when-let [found (item-view ctx (nth per i nil) ref)]
                                                                  ((:draw found))))
                                                       ;; a plain value in a column that says its type: a view of that type
                                                       :value-cell (fn [i v type]
                                                                     (when-let [found (item-view ctx (nth per i nil) (value-ref v) (type-key type))]
                                                                       ((:draw found))))
                                                       :order (fn [{:keys [col desc shown total]}]
                                                                {:head (fn [i]
                                                                         (when slot
                                                                           (command-attr ["set-slot" slot (order-value i (and (= i col) (not desc)) nil)])))
                                                                 :more (when (> total shown)
                                                                         (str "<p class=\"g-more mono\">showing " shown " of " total " rows"
                                                                              (when slot
                                                                                (str " <button class=\"ui-button\""
                                                                                     (command-attr ["set-slot" slot (order-value col desc (+ shown view-rows))])
                                                                                     ">more</button>"))
                                                                              "</p>"))})}))
                                    {:keys [html rows]} (render-view source "table" opts)]
                                (if (zero? rows) no-results html))))))
   :pane (fn [ctx {:keys [source title presents columns views sort chosen]} _]
           (let [types (when presents (mapv #(when % (name %)) presents))
                 per   (column-views views)
                 ;; a table with views is the document's to draw: the pane carries the
                 ;; rows the drawing shows, in its order, and says how it stands — a
                 ;; port sorts nothing itself. Held in a slot, how it stands can be
                 ;; changed: the gadgets that do (its headings, "more") come with it
                 slot  (when (and per sort) (name (:name sort)))]
             (cond-> (view-pane source (fn [source]
                                         (let [{:keys [rows order] cols :headings}
                                               (if per
                                                 (data-cells source types (merge {:limit view-rows} (table-order sort)))
                                                 (data-cells source types))
                                               {:keys [col desc shown total]} order]
                                          (cond->
                                           {"columns" (vec (map-indexed (fn [i c] (if-let [h (when (sequential? columns) (nth columns i nil))]
                                                                                    (str h) c))
                                                                        cols))
                                            ;; a cell shown by a view is its presentation still (what a port
                                            ;; sorts by and points at), with the view's pane beside it
                                            "rows" (if-not per
                                                     rows
                                                     (mapv (fn [row]
                                                             (vec (map-indexed
                                                                   (fn [i cell]
                                                                     (let [value (and (map? cell) (get cell "value"))
                                                                           ref   (when (map? cell)
                                                                                   (if value (value-ref (get cell "object")) (get cell "object")))
                                                                           found (item-view ctx (nth per i nil) ref
                                                                                            (when value (type-key (get cell "type"))))]
                                                                       (cond-> cell
                                                                         found (assoc "view" (name (:tag found)) "pane" ((:pane found))))))
                                                                   row)))
                                                           rows))}
                                            ;; which rows hold what is chosen from it (indexes into "rows"):
                                            ;; a port marks them as its platform marks a list's selection
                                            chosen
                                            (assoc "chosen" (chosen-rows chosen rows))
                                            ;; (a component's own data answers no order: it is as it was)
                                            (and per order)
                                            (assoc "order" (cond-> {"column" col "desc" desc "shown" shown "total" total}
                                                             ;; a heading: sorted by its column (the other way if it is already)
                                                             slot
                                                             (assoc "heads" (vec (for [i (range (count cols))]
                                                                                   (gadget "push-button"
                                                                                           :activate ["set-slot" slot (order-value i (and (= i col) (not desc)) nil)]))))
                                                             (and slot (> total shown))
                                                             (assoc "more" (gadget "push-button" :label "more"
                                                                                   :activate ["set-slot" slot (order-value col desc (+ shown view-rows))]))))))))
               title (assoc "title" title))))})

(defn warnings
  "What a layout says that is well formed and likely not meant -> [{:path
  :message :warning true} ...]. They are no problems: the document is drawn all
  the same, and only a check lists them. `layout` is a document's or a
  composite's, as written (composites are not expanded: each is asked about by
  itself); `path` is where it is.

  - a `:table` with `:views` and no `:sort` slot: it cannot be sorted and shows
    only its first rows."
  [layout path]
  (letfn [(walk [node path]
            (when (and (vector? node) (keyword? (first node)))
              (let [[tag props children] (node-parts node)
                    path (conj path tag)]
                (concat
                 (when (and (= :table tag) (column-views (:views props)) (nil? (:sort props)))
                   [{:path (conj path :views) :warning true
                     :message (str "a table with :views and no :sort slot cannot be sorted and shows only its first "
                                   view-rows " rows: give it :sort, a slot of :ui/state")}])
                 (apply concat (map-indexed (fn [i c] (walk c (conj path i))) children))))))]
    (vec (walk layout path))))

(defn- render-as
  "A view drawn by `co.fwoar.moldable.views` as `view` (a timeline, a tree): its
  :render."
  [view]
  (fn [ctx {:keys [source title]} _]
    (view-figure ctx source {:title title :explorer view}
                 (fn [source]
                   (let [{:keys [html rows]} (render-view source view {})]
                     ;; an empty result says so, not a bare header or axis
                     (if (zero? rows) no-results html))))))

(register! :timeline
  {:kind :view :doc "the result on a time axis: rows of [entity year] or [entity start end]" :props view-props
   :render (render-as "timeline")
   ;; drawn by a port too: its bars as data
   :pane (fn [_ {:keys [source title]} _]
           (cond-> (view-pane source (fn [source] (view-data source "timeline" {})))
             title (assoc "title" title)))})

(defn- node-key
  "What a tree's node is told from another by, from its cell (as `data-cells`
  gives it): an entity's id; a plain value in a column that says its type, the
  type and the value (so one value met in two rows is one node); nil for what is
  no node — a value in a column that says no type."
  [cell]
  (when (map? cell)
    (or (get cell "eid")
        (when (get cell "value") [(str (get cell "type")) (str (get cell "object"))]))))

(defn tree-nodes
  "Rows of [child parent] (cells as `data-cells` gives them: an entity as its
  presentation; a plain value in a column given a type as a presentation of that
  type) as the tree the browser draws -> [{\"item\" presentation \"children\"
  [...]} ...]: the roots are the parents no row makes a child, each level in the
  order of its titles (a value's text), entities before values of the same name; an
  entity or value met again on its way down is a leaf marked \"cycle\" (as is
  anything deeper than twelve levels). A row with a value in a column that says no
  type is left out, as it always was."
  [rows]
  (let [pairs (keep (fn [[c p]] (when (and (node-key c) (node-key p)) [c p])) rows)
        item  (into {} (for [[c p] pairs, x [c p]] [(node-key x) x]))
        kids  (reduce (fn [m [c p]] (update m (node-key p) (fnil conj #{}) (node-key c))) {} pairs)
        child? (set (map (comp node-key first) pairs))
        called #(let [x (item %)] (str/lower-case (str (if (vector? %) (get x "text") (get x "title")))))
        by-title (fn [es] (sort-by (juxt called #(if (vector? %) 1 0) identity) es))
        node  (fn node [e above]
                (if (or (contains? above e) (> (count above) 12))
                  {"item" (item e) "cycle" true}
                  (let [ch (by-title (get kids e))]
                    (cond-> {"item" (item e)}
                      (seq ch) (assoc "children" (mapv #(node % (conj above e)) ch))))))]
    (mapv #(node % #{}) (by-title (remove child? (keys kids))))))

(defn- tree-views
  "A tree's nodes (as `tree-nodes` gives them), each with the view of `names` its
  object has — a plain value's among the views that present its type: `with-view`
  is given the node and the view found (nil where it has none, or the node is one
  met again) and answers the node as it is to be."
  [ctx names nodes with-view]
  (mapv (fn [node]
          (let [item  (get node "item")
                found (when-not (get node "cycle")
                        (if (get item "value")
                          (item-view ctx names (value-ref (get item "object")) (type-key (get item "type")))
                          (item-view ctx names (get item "object"))))]
            (cond-> (with-view node found)
              (get node "children") (assoc "children" (tree-views ctx names (get node "children") with-view)))))
        nodes))

(defn- tree-html
  "A tree of nodes that each carry what is drawn for them (\"html\"), as nested lists."
  [nodes]
  (apply str (for [{:strs [html cycle children]} nodes]
               (str "<li>" html
                    (when cycle " <span class=\"g-nil\">(cycle)</span>")
                    (when (seq children) (str "<ul>" (tree-html children) "</ul>"))
                    "</li>"))))

(defn- column-types
  "A tree's :presents as the type of each of its two columns (child, parent), or
  nil where it says none."
  [presents]
  (when (and (sequential? presents) (some keyword? presents))
    (vec (take 2 (concat (map #(when (keyword? %) %) presents) (repeat nil))))))

(register! :tree
  {:kind :view :doc "the result as a nested tree: rows of [child parent]"
   :needs #{:inspect}
   :props (assoc view-props
                 :presents {:type :types
                            :doc "the presentation type of the plain values in each column, child then parent ([:year :decade]; nil for a column of objects): a value in such a column is a node — a presentation of that type, the same value one node wherever it is met — where without it only objects are nodes"}
                 :view item-view-prop)
   :render (fn [ctx {:keys [source title presents view] :as props} kids]
             (let [names (view-names view)
                   types (column-types presents)]
               (if (or names types)
                 ;; each node by a view of its object: the nodes a port is given, drawn
                 (view-figure ctx source {:title title :explorer "tree"}
                              (fn [source]
                                (let [data  (:rows (data-cells source types))
                                      links (into {} (for [[drawn data] (map vector (:rows (cells source types)) data)
                                                           [h d] (map vector (take 2 drawn) (take 2 data))
                                                           :when (node-key d)]
                                                       [(node-key d) h]))
                                      nodes (tree-views ctx names (tree-nodes data)
                                                        (fn [node found]
                                                          (assoc node "html" (if found
                                                                               ((:draw found))
                                                                               (links (node-key (get node "item")))))))]
                                  (if (empty? nodes)
                                    no-results
                                    (str "<ul class=\"g-tree" (when names " ui-tree-views") "\">" (tree-html nodes) "</ul>")))))
                 ((render-as "tree") ctx props kids))))
   ;; drawn by a port too: its nodes as data, each with its view's pane where one is named
   :pane (fn [ctx {:keys [source title presents view]} _]
           (let [names (view-names view)
                 types (column-types presents)]
             (cond-> (view-pane source
                                (fn [source]
                                  (let [nodes (tree-nodes (:rows (data-cells source types)))]
                                    {"nodes" (if names
                                               (tree-views ctx names nodes
                                                           (fn [node found]
                                                             (cond-> node
                                                               found (assoc "view" (name (:tag found)) "pane" ((:pane found))))))
                                               nodes)})))
               title (assoc "title" title))))})

(register! :graph
  {:kind :view
   :doc "the result as a force-directed graph: rows of [entity entity], an edge each, or [entity label entity] with a string between them as the edge's label. A column is a node only if it holds entities (?e bound in a pattern's entity position) or node refs — not names or other strings. A node needs no title column: it is labelled by what the entity is called (a page's title, a type's name, an attribute's ident)"
   :props (assoc view-props :height {:type :number :doc "height in pixels (default 380)"})
   :render (fn [ctx {:keys [source title height]} _]
             (let [height (long (or height 380))]
               (view-figure ctx source {:title title :explorer "graph" :attrs (str " data-height=\"" height "\"")}
                            (fn [source]
                              (let [{:keys [html rows]} (render-view source "graph" {:height height})]
                                (if (zero? rows) no-results html))))))
   ;; drawn by a port too: its nodes laid out as the browser's, and its edges, as data
   :pane (fn [_ {:keys [source title height]} _]
           (cond-> (view-pane source (fn [source] (view-data source "graph" {:height (long (or height 380))})))
             title (assoc "title" title)))})

(defn- list-shown
  "How many rows a list shows: what its :shown slot holds (a count, a plain value:
  \"=200\"), else its :limit, else a hundred (`view-rows`)."
  [shown limit]
  (let [held (:value shown)
        text (when (string? held) (if (value? held) (subs held (count value-mark)) held))
        n    (when (and text (re-matches #"\d+" text)) (parse-long text))]
    (or n (when (and (number? limit) (pos? limit)) (long limit)) view-rows)))

(defn- list-more
  "Of a list's rows, those it shows and how it stands -> {:rows :shown :total :more}:
  :more the command that shows `step` more (where the list has a :shown slot and
  rows it does not show), else nil."
  [rows shown limit]
  (let [n     (list-shown shown limit)
        total (count rows)
        step  (if (and (number? limit) (pos? limit)) (long limit) view-rows)]
    {:rows  (vec (take n rows))
     :shown (min n total)
     :total total
     :more  (when (and shown (> total n))
              ["set-slot" (name (:name shown)) (str value-mark (+ n step))])}))

(register! :list
  {:kind :view :doc "one item per row: the first column, with any further columns as a note. A long list shows its first rows (a hundred, or :limit) and says how many there are; given a :shown slot, a gadget shows more — the rest are never shipped until asked for"
   :needs #{:inspect}
   :props (assoc view-props
                 :presents {:type :type
                            :doc "the presentation type of each row's first value when it is not an entity (an ingredient, a year), which makes it clickable"}
                 :view item-view-prop
                 :limit {:type :number :doc "how many rows it shows at first, and how many more each time it is asked (default 100)"}
                 :shown {:type :slot :doc "the slot that holds how many rows it shows: the line under a long list then has a gadget that shows more (the count is the document's state, so it is in the address)"})
   :render (fn [ctx {:keys [source title presents view limit shown]} _]
             (let [names (view-names view)]
               (view-figure ctx source {:title title :explorer "table"}
                            (fn [source]
                              (let [{all :rows} (cells source (when presents [presents]))
                                    refs (if names (row-refs source (type-key presents)) (repeat nil))
                                    {:keys [rows total more] n :shown} (list-more all shown limit)]
                                (if (empty? rows)
                                  no-results
                                  (str "<ul class=\"ui-list" (when names " ui-list-views") "\">"
                                       (apply str (map (fn [[head & more] ref]
                                                         (let [found (item-view ctx names ref (when (value? ref) (type-key presents)))]
                                                           (str "<li>" (if found ((:draw found)) head)
                                                                (when (seq more)
                                                                  (str " <span class=\"ui-note\">" (str/join " · " more) "</span>"))
                                                                "</li>")))
                                                       rows refs))
                                       "</ul>"
                                       (when (> total n)
                                         (str "<p class=\"g-more mono\">showing " n " of " total " rows"
                                              (when more (str " <button class=\"ui-button\"" (command-attr more) ">more</button>"))
                                              "</p>")))))))))
   :pane (fn [ctx {:keys [source title presents view limit shown]} _]
           (let [names (view-names view)]
             (cond-> (view-pane source (fn [source]
                                         (let [{all :rows} (data-cells source (when presents [presents]))
                                               refs (if names (row-refs source (type-key presents)) (repeat nil))
                                               {:keys [rows total more] n :shown} (list-more all shown limit)]
                                           (cond-> {"items" (vec (map (fn [[head & more] ref]
                                                                        (let [found (item-view ctx names ref (when (value? ref) (type-key presents)))]
                                                                          (cond-> {"item" head}
                                                                            (seq more) (assoc "note" (vec more))
                                                                            found      (assoc "view" (name (:tag found)) "pane" ((:pane found))))))
                                                                      rows refs))}
                                             ;; how far it is shown, as a table's order says it, and the gadget for more
                                             (> total n) (assoc "order" (cond-> {"shown" n "total" total}
                                                                          more (assoc "more" (gadget "push-button" :label "more" :activate more))))))))
               title (assoc "title" title))))})

(register! :stat
  {:kind :view :doc "one big number or value: the first column of the first row"
   :props (assoc view-props :label {:type :string :doc "what the value counts"})
   :render (fn [ctx {:keys [source title label]} _]
             (view-figure ctx source {:title title}
                          (fn [source]
                            (let [{:keys [rows]} (cells source)]
                              (str "<div class=\"ui-stat\"><span class=\"ui-stat-value\">" (or (ffirst rows) "—") "</span>"
                                   (when label (str "<span class=\"ui-stat-label\">" (esc label) "</span>"))
                                   "</div>")))))
   :pane (fn [_ {:keys [source title label]} _]
           (cond-> (view-pane source (fn [source] {"value" (ffirst (:rows (data-cells source)))}))
             title (assoc "title" title)
             label (assoc "label" label)))})

(register! :value
  {:kind :control :doc "what a slot of the state holds, as a presentation"
   :props {:slot  {:type :slot :required true :doc "the slot to show"}
           :label {:type :string :doc "a label before it"}
           :empty {:type :string :doc "what to say while the slot is empty"}}
   :prepare (fn [_ {:keys [slot label empty]} _]
              (let [{:keys [value presentation]} slot]
                (cond-> {"slot"         (name (:name slot))
                         "empty"        (or empty "nothing chosen")
                         "presentation" (delay (presentation))}
                  label         (assoc "label" label)
                  (some? value) (assoc "value" (plain value)
                                       "text" (str (slot-value value))
                                       "clear" (gadget "push-button" :label "clear" :activate ["clear-slot" (name (:name slot))])))))
   :html (fn [{:strs [slot empty label text clear] :as data} _ {slot-handle :slot} _]
           (str "<div class=\"ui-value\" data-slot=\"" (esc slot) "\">"
                (when label (str "<span class=\"ui-label\">" (esc label) "</span> "))
                (if-not (contains? data "value")
                  (str "<span class=\"g-empty\">" (esc empty) "</span>")
                  (or ((:present slot-handle)) (esc text)))
                (when clear
                  (str " <button class=\"ui-clear\" data-command=\"" (attr-json (get clear "activate")) "\" title=\"" (esc (get clear "label")) "\">✕</button>"))
                "</div>"))})

(register! :input
  {:kind :control
   :doc "a text field: what is typed goes into a slot as a plain value — a word to look for, or a whole Datalog query for a source whose :query is [:state :slot]"
   :props {:slot        {:type :slot :required true :doc "the slot to fill"}
           :label       {:type :string :doc "a label before it"}
           :placeholder {:type :string :doc "what to show while it is empty"}
           :rows        {:type :number :doc "lines of text; more than one makes it a text area"}
           :code        {:type :value  :doc "true when what is typed is code, a query, a ref or Markdown source rather than prose"}}
   ;; what is typed is the command's last argument, a plain value
   :prepare (fn [_ {:keys [slot label placeholder rows code]} _]
              (let [v     (:value slot)
                    lines (if (number? rows) (max 1 (long rows)) 1)]
                (cond-> {"slot"   (name (:name slot))
                         "gadget" (gadget (if (> lines 1) "text-area" "text-field")
                                          :value (if (nil? v) "" (str (slot-value v)))
                                          :value-changed ["set-slot" (name (:name slot))]
                                          :plain true
                                          :code (when code true)
                                          :lines lines
                                          :placeholder placeholder)}
                  label (assoc "label" label))))
   :html (fn [{:strs [slot label gadget]} _ _ _]
           (str "<label class=\"ui-input\" data-slot=\"" (esc slot) "\">"
                (when label (str "<span class=\"ui-label\">" (esc label) "</span>"))
                (gadget-html gadget)
                "</label>"))})

(register! :button
  {:kind :control :doc "a button that runs a command; arguments it lacks are asked for by pointing — or, in a view that :accepts the command, read where the view holds them"
   :props {:command {:type :command :required true :doc "the command, with any arguments it already has: [:name arg ...]"}
           :label   {:type :string :doc "the button's text (default: the command's name — a view's own command by the name the view gives it)"}
           :primary {:type :value :doc "true: the command its group (an :actions) is for: what a reader is most likely to do here, drawn as each platform draws its principal action"}
           :accept  {:type :value :doc "where the view it is in holds the command's arguments, {argument live-name}: the framework's own, set when the document is expanded for a button in a view that :accepts its command"}
           :clears  {:type :value :doc "the live names of that view's acceptors and fields: cleared when the command is done (the framework's own, set with :accept)"}}
   :needs #{:commands}
   :prepare (fn [{:keys [commands]} {:keys [command label accept clears primary]} _]
              (let [n   (name (first command))
                    cmd (get (commands) n)
                    ;; the arguments it lacks, in the command's order, each with where
                    ;; the view holds it (none: asked for as any is)
                    reads (when (map? accept)
                            (vec (for [[arg] (drop (dec (count command)) (get cmd "args"))]
                                   (cond-> {"arg" (name arg)}
                                     (get accept (name arg)) (assoc "live" (get accept (name arg)))))))]
                {"gadget" (gadget "push-button"
                                  :label (or label
                                             ;; a view's own: in the table it is <view>.<name>
                                             (when-let [v (get cmd "view")]
                                               (when (str/starts-with? n (str v ".")) (subs n (inc (count v)))))
                                             n)
                                  :activate (plain command)
                                  :accept reads
                                  :clears (when (and reads (seq clears)) (vec clears))
                                  :primary (when (true? primary) true))}))
   :html (fn [{:strs [gadget]} _ _ _] (gadget-html gadget))})

;; The moves that apply to an object, from what it holds now: an attribute's moves are
;; entities of the graph (the schema's :graph/moves, co.fwoar.moldable.graph/moves), so
;; which apply is a query — the composite `object-moves` asks it of an object — and each
;; is offered as a button naming the change it makes. Nothing here knows an attribute.

(defn- move-arg
  "A value a move goes from or to, as a command is given it: as it is (a number stays
  one), but text that begins with the mark of a value tagged as a value, so it is
  never read as one."
  [v]
  (if (and (string? v) (str/starts-with? v value-mark)) {"value" v} v))

(defn- move-name
  "An attribute's name as a move's row gives it (a keyword, or its name) ->
  \":ticket/status\"."
  [a]
  (let [s (str (if (keyword? a) (subs (str a) 1) a))]
    (if (str/starts-with? s ":") s (str ":" s))))

(defn- move-commands
  "The moves of `rows` ([attribute from to label asks order] ..., in the order the
  schema lists them) on `object` -> [[label command] ...]: a move that asks for
  nothing names the change it makes, one that asks names `move` (its value asked
  for in a sheet) and says so (…)."
  [object rows]
  (vec (for [[a from to label asks] (sort-by (fn [[a _ _ _ _ order]] [(move-name a) (or order 0)]) rows)
             :let [asks  (when (and (some? asks) (seq (str asks))) (move-name asks))
                   label (str (if (seq (str label)) label to) (when asks "…"))]]
         [label (if asks
                  [:move object (move-name a) (move-arg from) (move-arg to) asks]
                  [:change object (move-name a) (move-arg from) (move-arg to)])])))

(defn- move-buttons
  "The buttons that make the moves of `rows` on `object` (`move-commands`)."
  [object rows]
  (mapv (fn [[label command]] [:button {:label label :command command}]) (move-commands object rows)))

(defn- move-menus
  "The menus that make the moves of `rows` on `object`, one for each attribute they
  move -> [{\"label\" \"gadget\"} ...]: an option-pane that begins on what the object
  holds (an option that runs nothing) and offers the moves from it, each option the
  command it runs as JSON, chosen through `run-chosen` — so a move that asks for a
  value asks in its sheet, and a menu whose sheet is cancelled is still on what is
  held. Called `label`, else by the attribute's name."
  [object rows label]
  (vec (for [[a rows] (sort-by key (group-by (comp move-name first) rows))
             :let [held (nth (first rows) 1)]]
         {"label"  (or label (let [n (subs a 1)] (subs n (inc (or (str/index-of n "/") -1)))))
          "gadget" (gadget "option-pane"
                           :value-changed ["run-chosen"]
                           :holds true
                           :value ""
                           :options (into [{"value" "" "text" (str held)}]
                                          (for [[text command] (move-commands object rows)]
                                            {"value" (json/write (plain command)) "text" text})))})))

(defn- moves-menu?
  "Is the :moves gadget drawn as a menu (`:control \"menu\"`)? Buttons otherwise."
  [control]
  (= "menu" (some-> control name)))

(register! :moves
  {:kind :control
   :doc "the moves an object may make from what it holds now, a button each — the change it makes underneath: [:moves {:source :moves :object [:prop :object]}], the source the moves that apply (rows of attribute, from, to, label, asks, order: the composite object-moves asks them of the graph). A move that asks for a value (closing a ticket as done asks what was done) asks for it in a sheet; one that does not apply is not offered. With :control \"menu\", a menu for each attribute in place of the buttons: it shows what the object holds and offers the moves from it, and choosing one makes that move (asking in its sheet what it asks for; cancelled, the menu is still on what is held)"
   :props {:source  {:type :source :required true :doc "the moves that apply: rows of [attribute from to label asks order], as the composite object-moves finds them"}
           :object  {:type :object :required true :doc "the object they move: a ref, or [:state slot] for the one a slot holds"}
           :label   {:type :string :doc "what the group of buttons is called, for a reader who cannot see it (default: Moves); a menu's label (default: the attribute's name)"}
           :control {:type :string :doc "how the moves are offered: \"buttons\" (the default), a button each, or \"menu\", a menu of them beginning on what is held"}}
   ;; for a port: a row of buttons, each a pane as any button's — or of menus, each an
   ;; option-pane gadget's (nothing new to draw)
   :pane (fn [{:keys [pane]} {:keys [source object label control]} _]
           (cond-> {"children" (cond
                                 (not (seq (str object))) []
                                 (moves-menu? control)    (move-menus object (rows-of source) label)
                                 :else                    (mapv pane (move-buttons object (rows-of source))))}
             label (assoc "label" label)))
   :render (fn [{:keys [draw]} {:keys [source object label control]} _]
             (let [menu?    (moves-menu? control)
                   controls (when (seq (str object))
                              (if menu?
                                (move-menus object (rows-of source) label)
                                (move-buttons object (rows-of source))))]
               (if (empty? controls)
                 ""
                 (str "<div class=\"ui-moves" (when menu? " ui-moves-menu") "\" role=\"group\" aria-label=\"" (esc (or label "Moves")) "\">"
                      (if menu?
                        (apply str (for [{l "label" g "gadget"} controls]
                                     (str "<label class=\"ui-input ui-select\"><span class=\"ui-label\">" (esc l) "</span>"
                                          (gadget-html g) "</label>")))
                        (apply str (map draw controls)))
                      "</div>"))))})

(register! :choose
  {:kind :view :doc "a menu of what is in a source's first column — entities, or plain values; choosing one puts it in a slot"
   :props {:source {:type :source :required true :doc "the data source whose first column is offered"}
           :slot   {:type :slot :required true :doc "the slot the choice goes in"}
           :label  {:type :string :doc "a label before the menu"}}
   ;; the options as the menu offers them: what choosing one gives the command, and
   ;; its text; "value" is the slot's value when an option has it
   :prepare (fn [_ {:keys [source slot label]} _]
              (let [slot-name (name (:name slot))]
                (cond-> (view-pane source
                                   (fn [source]
                                     (let [found   (entities source)
                                           options (if (seq found)
                                                     (for [{:keys [ref title]} (sort-by (comp str/lower-case str :title) found)
                                                           :when ref]
                                                       {"value" ref "text" (str (or title ref))})
                                                     (for [v (sort-by (comp str/lower-case str) (first-values source))]
                                                       {"value" (str value-mark v) "text" (str v)}))
                                           options (vec options)]
                                       ;; "none": the value of choosing nothing (the menu's "—")
                                       {"slot"   slot-name
                                        "gadget" (gadget "option-pane"
                                                         :value-changed ["set-slot" slot-name]
                                                         :options options
                                                         :none ""
                                                         :value (when (some #(= (:value slot) (get % "value")) options)
                                                                  (:value slot)))})))
                  label (assoc "label" label))))
   :html (fn [{:strs [label error] g "gadget"} ctx {:keys [source]} _]
           (view-figure ctx source {}
                        (fn [_]
                          (if error
                            (throw (ex-info error {}))
                            (str "<label class=\"ui-choose\">"
                                 (when label (str "<span class=\"ui-label\">" (esc label) "</span> "))
                                 (when g (gadget-html g))
                                 "</label>")))))})

;; the molded inspector: an object's views, found by its type (after the GTInspector)

(defn- view-shown
  "Which of an object's views is shown where a slot says (an :inspector's :tab):
  the one whose name the slot holds, else the first."
  [views tab]
  (let [held (str (slot-value (:value tab)))]
    (or (first (keep-indexed (fn [i v] (when (= held (name (:tag v))) i)) views)) 0)))

(defn- design-link
  "The link that opens a view in the designer with an object in hand — with
  `presents`, a new view of that type."
  [tag ref label title presents]
  (str "<a class=\"ui-design-link mono\" title=\"" (esc title) "\" href=\""
       (esc (str "/ui/view:" (name tag) (routes/design-query ref presents))) "\">" label "</a>"))

(defn- panel-html
  "What an inspector's panel holds for one view of an object: the way to mold it,
  where it may be molded, and the view drawn."
  [ref designable? {:keys [tag draw]}]
  (str (when designable?
         (design-link tag ref "✎ design this view" "Open this view in the designer, on this object" nil))
       (draw)))

(defn type-said?
  "Whether an object's presentation already says its type: a ref in the type's own
  namespace (shared-list:…) is drawn with that namespace before its title, and an
  inspector's heading then says the type once, not twice."
  [ref type]
  (boolean (and type (str/starts-with? (str ref) (str (name type) ":")))))

(defn- inspect-object
  "One object's inspector: what it is, and a tab per view that presents its type.
  `inspect` is the :inspect capability; it is all this can reach. **Only the view
  shown is worked out and drawn.** Where a slot says which (`tab`), a tab is a
  command that puts its view there; otherwise the first is shown, the others'
  panels come empty and marked (`data-pending`), and whoever shows the drawing
  draws one when it is chosen, from its data (`view-drawing`)."
  ([inspect ref as] (inspect-object inspect ref as nil))
  ([inspect ref as tab]
  (let [{:keys [type present views new-view designable?]} (inspect ref as)
        shown  (when tab (view-shown views tab))]
    (str "<div class=\"ui-inspector\" data-type=\"" (esc (if type (name type) "")) "\""
         ;; which object, for whoever draws another of its views
         (when (and type (nil? tab)) (str " data-ref=\"" (esc ref) "\"")) ">"
         "<div class=\"ui-inspector-head\">"
         (if type
           (str present (when-not (type-said? ref type) (str " <span class=\"ui-type mono\">" (esc (name type)) "</span>"))
                ;; molding from within: a new view of this kind of thing, started on this one
                (when new-view
                  (design-link new-view ref "+ view" (str "Design a new view of a " (name type) ", with this one as its example")
                               (name type))))
           (str "<span class=\"g-empty\">nothing called " (esc ref) "</span>"))
         "</div>"
         (cond
           ;; which view is shown is in a slot: a tab is a command that puts its view
           ;; there, and only the one shown is drawn — the others are not worked out
           (and tab (seq views))
           (str "<div class=\"ui-tabs\" role=\"tablist\">"
                (apply str (map-indexed
                            (fn [i {:keys [tag title doc]}]
                              (str "<button role=\"tab\"" (when (= i shown) " class=\"active\"")
                                   " aria-selected=\"" (if (= i shown) "true" "false") "\""
                                   (command-attr ["set-slot" (name (:name tab)) (str value-mark (name tag))])
                                   " title=\"" (esc (or doc "")) "\">" (esc title) "</button>"))
                            views))
                "</div>"
                (let [{:keys [tag] :as view} (nth views shown)]
                  (str "<div class=\"ui-tab-panel\" role=\"tabpanel\" data-tab=\"" (esc (name tag)) "\">"
                       (panel-html ref designable? view)
                       "</div>")))
           (seq views)
           (str "<div class=\"ui-tabs\" role=\"tablist\">"
                (apply str (map-indexed
                            (fn [i {:keys [tag title doc]}]
                              (str "<button role=\"tab\" data-tab=\"" (esc (name tag)) "\""
                                   " data-command=\"" (attr-json ["show-tab" (name tag)]) "\"" (when (zero? i) " class=\"active\"")
                                   " title=\"" (esc (or doc "")) "\">" (esc title) "</button>"))
                            views))
                "</div>"
                (apply str (map-indexed
                            (fn [i {:keys [tag] :as view}]
                              (if (zero? i)
                                (str "<div class=\"ui-tab-panel\" role=\"tabpanel\" data-tab=\"" (esc (name tag)) "\">"
                                     (panel-html ref designable? view)
                                     "</div>")
                                ;; not worked out until it is chosen
                                (str "<div class=\"ui-tab-panel\" role=\"tabpanel\" data-tab=\"" (esc (name tag)) "\" hidden data-pending=\"1\"></div>")))
                            views))))
         "</div>"))))

(defn- inspect-pane
  "One object's inspector as data: {\"ref\" \"type\" \"object\" (its presentation)
  \"views\" [{\"tag\" \"title\" \"doc\" \"pane\"}]}; no \"type\" when there is no such
  object, and then \"problem\" says so as data ({\"kind\" \"missing\" \"ref\" \"message\"}).
  A plain value is inspected as a presentation of `as` (its slot's type).

  **Only the view shown is worked out**, and only it has a \"pane\". Where a slot
  holds which view is shown (`tab`), \"shown\" and \"tabs\" (a gadget each, whose
  command shows its view) say so. Otherwise the first is shown, which of them the
  reader looks at is the port's own, and each of the others is **pending**:
  \"pending\" {\"object\" \"view\" [\"type\": a plain value's]} is what to ask for when
  its tab is chosen — of the store (POST <api>/ui-view) or of the core, which
  make it apart from the rest of the UI (`view-drawing`); a port hands the entry to
  its core, which does the asking (co.fwoar.moldable-native.loop/view-wanted). A tree
  nothing can ask about again (a sheet's: :every-view? of `panes`) has every pane.

  A view that can be molded where it is has \"design\", a gadget whose command opens
  the designer on it with this object in hand — what the web's \"✎ design this
  view\" link does; and the object's kind has \"new-view\", one whose command
  designs a new view of it on this object (the web's \"+ view\")."
  ([inspect ref as] (inspect-pane inspect ref as nil))
  ([inspect ref as tab]
  (let [{:keys [type presentation views problem designable? new-view value? every-view?]} (inspect ref as)
        shown (if tab (view-shown views tab) 0)]
    (cond-> {"ref" ref
             "views" (vec (map-indexed
                           (fn [i {:keys [tag title doc] make :pane}]
                             (let [made? (or (= i shown) (and every-view? (nil? tab)))]
                               (cond-> {"tag" (name tag) "title" (str title)}
                                 made? (assoc "pane" (make))
                                 (not (or made? tab)) (assoc "pending" (cond-> {"object" ref "view" (name tag)}
                                                                         value? (assoc "type" (name type))))
                                 designable? (assoc "design" (gadget "push-button" :label "design this view"
                                                                     :activate ["design-view" (str value-mark (name tag)) (str value-mark ref)]))
                                 doc (assoc "doc" doc))))
                           views))}
      type    (assoc "type" (name type) "object" presentation)
      (type-said? ref type) (assoc "type-said" true)
      (and type new-view)
      (assoc "new-view" (gadget "push-button" :label "design a new view"
                                :activate ["new-view" (str value-mark (name new-view)) (str value-mark ref) (str value-mark (name type))]))
      problem (assoc "problem" problem)
      (and tab (seq views))
      (assoc "shown" shown
             "tabs" (vec (for [{:keys [tag title]} views]
                           (gadget "push-button" :label (str title)
                                   :activate ["set-slot" (name (:name tab)) (str value-mark (name tag))]))))))))

(register! :inspector
  {:kind :control
   :doc "the object a slot holds, through every view that presents its type: one tab each"
   :needs #{:inspect}
   :props {:slot  {:type :slot :required true :doc "the slot holding the object"}
           :empty {:type :string :doc "what to say while the slot is empty"}
           :title {:type :string :doc "a heading: with one the inspector is a panel like a view — heading, then a body that scrolls — and lines up with the views beside it"}
           :tab   {:type :slot :doc "a slot that holds which view is shown, by its name. With one, only the view shown is worked out and drawn — the others not until they are chosen — and which is shown is in the address; without, the first is drawn and another when its tab is chosen, the address as it was"}}
   :render (fn [{:keys [inspect]} {:keys [slot empty title tab]} _]
             (let [body (str "<div class=\"ui-value ui-inspecting\" data-slot=\"" (esc (name (:name slot))) "\">"
                             (if-let [ref (:value slot)]
                               (inspect-object inspect (str ref) (:type slot) tab)
                               (str "<p class=\"g-empty\">" (esc (or empty "nothing to inspect yet")) "</p>"))
                             "</div>")]
               (if title
                 (str "<section class=\"ui-panel\"><header class=\"ui-view-head\"><h3 class=\"ui-title\">" (esc title) "</h3>"
                      (when (:value slot)
                        (str "<button class=\"ui-clear\" title=\"clear\" data-command=\"" (attr-json ["clear-slot" (name (:name slot))])
                             "\">✕</button>"))
                      "</header>" body "</section>")
                 body)))
   :pane (fn [{:keys [inspect]} {:keys [slot empty title tab]} _]
           (let [ref (:value slot)]
             (cond-> {"slot" (name (:name slot))}
               ref          (assoc "inspecting" (inspect-pane inspect (str ref) (:type slot) tab)
                                   ;; what puts it away — a port that shows the object as a
                                   ;; level of its own (a screen pushed) runs it on going back
                                   "close" (gadget "push-button" :label "close"
                                                   :activate ["clear-slot" (name (:name slot))]))
               (not ref)    (assoc "empty" (or empty "nothing to inspect yet"))
               title        (assoc "title" title)
               (and title ref) (assoc "clear" (gadget "push-button" :label "clear"
                                                      :activate ["clear-slot" (name (:name slot))])))))})

(defn- view-named
  "Of an object's views (the :inspect capability's), the one a document names by
  its tag, or the first — the one its type is most specifically shown by — where
  it names none. nil where it names one the object has not."
  [views view]
  (if (seq (str view))
    (first (filter #(= (name (:tag %)) (str view)) views))
    (first views)))

(defn- viewed
  "What an :object-view shows: the object (or the plain value, as a presentation
  of `presents`), the view found for it, and what is wrong where none is ->
  {:ref :found :problem}."
  [inspect {:keys [object value presents view]}]
  (let [ref (cond (some? object)                 (str object)
                  (and (some? value) (seq (str value))) (str value-mark value))
        {:keys [views problem]} (when ref (inspect ref presents))
        found (view-named views view)]
    {:ref ref
     :found found
     :problem (cond (nil? ref) nil
                    found      nil
                    problem    problem
                    (seq (str view)) {"kind" "no-view" "ref" ref "view" (str view)
                                      "message" (str (name view) " is not a view of " ref)}
                    :else      {"kind" "no-view" "ref" ref "message" (str "there is no view of " ref)})}))

(register! :object-view
  {:kind :control
   :doc "an object through one of the views that present its type — the one named, or the first its type has (the most specific). In place of naming a view's component for each kind of object: the same node shows a person by a person's view and a work by a work's. Which view is the document's choice, made where it is designed; a reader is given no picker (an :inspector gives one). A plain value (an ingredient's name, a year) is shown the same way, by a view that presents its type: give it as :value, with the type as :presents"
   :needs #{:inspect}
   :props {:object {:type :object :doc "the object: a ref, or [:state slot] for the one a slot holds"}
           :value  {:type :string :doc "in place of an object, a plain value: the text, or [:state slot] for the value a slot holds"}
           :presents {:type :type :doc "the presentation type of the :value (:ingredient): its views are the ones that present that type"}
           :view   {:type :string :is "view" :doc "the view, by its component's name (\"person-works\"): one that presents the object's type. The first of its views if absent"}
           :empty  {:type :string :doc "what to say while there is no object, or none of its views is the one named (nothing, if absent)"}}
   :prepare (fn [{:keys [inspect]} {:keys [empty] :as props} _]
              (let [{:keys [ref found problem]} (viewed inspect props)]
                (cond-> {}
                  ref            (assoc "object" ref)
                  found          (assoc "view" (name (:tag found)) "title" (:title found) "pane" ((:pane found)))
                  ;; what is wrong, as data: a port or a tool need not read it out of a drawing
                  problem        (assoc "problem" problem)
                  (and (not found) empty) (assoc "empty" empty))))
   ;; the view's own drawing, with nothing of this component's around it
   :html (fn [{:strs [empty]} {:keys [inspect]} props _]
           (let [{:keys [found]} (viewed inspect props)]
             (cond found ((:draw found))
                   empty (str "<p class=\"g-empty\">" (esc empty) "</p>")
                   :else "")))})

(def path-refs
  "A path slot's value -> the refs: a vector as it is, text by the one rule an
  address holds a sequence by (`co.fwoar.moldable.interact/path-refs`)."
  interact/path-refs)

(register! :columns
  {:kind :control
   :doc "a drill-down: the path of objects a slot holds, one inspector pane each, left to right"
   :needs #{:inspect}
   :props {:slot  {:type :slot :required true :sequence true :doc "the slot holding the path: a sequence of objects, which the :drill effect extends (:ui/slots {path {:type [:entity]}} says so; in an address the refs are joined by |)"}
           :empty {:type :string :doc "what to say while the path is empty"}}
   :render (fn [{:keys [inspect]} {:keys [slot empty]} _]
             (let [refs (path-refs (:value slot))]
               (str "<div class=\"ui-value ui-columns\" data-slot=\"" (esc (name (:name slot))) "\">"
                    (if (empty? refs)
                      (str "<p class=\"g-empty\">" (esc (or empty "nothing to inspect yet")) "</p>")
                      (apply str (map-indexed
                                  (fn [i ref]
                                    (str "<div class=\"ui-pane\" data-depth=\"" i "\">"
                                         ;; a gadget: closing a pane is putting the path up to it
                                         ;; back in the slot (what it led to closes with it)
                                         "<button class=\"ui-clear ui-pane-close\" title=\"close"
                                         (when (< (inc i) (count refs)) ", and what it led to")
                                         "\" data-command=\""
                                         (attr-json (if (zero? i)
                                                      ["clear-slot" (name (:name slot))]
                                                      ["set-slot" (name (:name slot)) (interact/path-text (take i refs))]))
                                         "\">✕</button>"
                                         (inspect-object inspect ref nil) "</div>"))
                                  refs)))
                    "</div>")))
   ;; each pane with the command that closes it (and what it led to)
   :pane (fn [{:keys [inspect]} {:keys [slot empty]} _]
           (let [slot-name (name (:name slot))
                 refs      (path-refs (:value slot))]
             (cond-> {"slot" slot-name
                      "panes" (vec (map-indexed
                                    (fn [i ref]
                                      (assoc (inspect-pane inspect ref nil)
                                             "close" (gadget "push-button" :label "close"
                                                             :activate (if (zero? i)
                                                                         ["clear-slot" slot-name]
                                                                         ["set-slot" slot-name (interact/path-text (take i refs))]))))
                                    refs))}
               (empty? refs) (assoc "empty" (or empty "nothing to inspect yet")))))})

;; ------------------------------------------------- one view, drawn apart
;;
;; An inspector works out only the view it shows. Another is drawn when it is
;; chosen, by whoever shows the drawing and on whichever side it likes: the
;; server (this, over the graph), or the browser or a native core (this, over what
;; the server's drawing of it read: co.fwoar.moldable.cut). It is the same code
;; over the same answers, so the two cannot differ.

(defn view-drawing
  "One view of an object — `view`, the tag of one that presents its type — drawn
  apart from the rest of its document, as an :inspector draws it: -> {:html (what
  the inspector's panel holds: the way to mold it, and the view)}, or with :form
  :pane in `opts` {:pane (the view as the inspector's pane lists it: {\"tag\"
  \"title\" \"pane\" …})}. nil where the object has no such view, the document has
  problems or there is no graph. `ref` is the object (a plain value marked, and
  then `as` its presentation type); `opts` are `render`'s (:library, :state and
  what the capabilities are given). Nothing is kept of it (no :cache): each asking
  is worked out."
  [snapshot doc {:keys [library cap-version authority form] given :state :as opts} ref view as]
  (let [state (state doc given)
        {expanded :doc problems :problems} (expand doc library)]
    (when (and snapshot (empty? problems))
      (let [env {:snapshot    snapshot
                 :given       (apply dissoc opts :form own-options)
                 :layout      (:ui/layout expanded)
                 :provided    (volatile! {})
                 :once        (volatile! {})
                 :regions     (volatile! {})
                 :pages       (volatile! {})
                 :state       state
                 :design?     false
                 :doc         doc
                 :doc-key     [(hash doc) (platform/identity-token library)]
                 :cap-version cap-version
                 :authority   (if (contains? opts :authority) authority g/*granted*)
                 :library     (merge {} library (when (map? (:ui/components doc)) (:ui/components doc)))
                 :sources     (bind-sources (:db snapshot) (:ui/sources expanded) state)}
            {:keys [views designable?]} ((grant env :inspect) ref as)]
        (when-let [{:keys [tag title doc] make :pane :as found}
                   (first (filter #(= (str view) (name (:tag %))) views))]
          (if (= :pane form)
            {:pane (cond-> {"tag" (name tag) "title" (str title) "pane" (make)}
                     designable? (assoc "design" (gadget "push-button" :label "design this view"
                                                         :activate ["design-view" (str value-mark (name tag)) (str value-mark ref)]))
                     doc (assoc "doc" doc))}
            {:html (panel-html ref designable? found)}))))))

;; ------------------------------------------------------------------- editing
;;
;; A designer never rewrites a document: it issues commands, and `edit` applies
;; them. Dragging a component in, changing a prop in the inspector and a model
;; answering a prompt are three ways of producing the same commands, which is
;; what makes them interchangeable, checkable and undoable.

(defn- fail [& msg] (throw (ex-info (apply str msg) {:wiki/error true})))

(defn- rebuild [tag props kids] (into (if (seq props) [tag props] [tag]) kids))

(defn node-at
  "The layout node at a path (child indexes from the root; [] is the root)."
  [layout path]
  (reduce (fn [n i] (when (vector? n) (get (nth (node-parts n) 2) i))) layout path))

(defn- update-at [layout path f]
  (if (empty? path)
    (f layout)
    (let [[tag props kids] (node-parts layout)
          i (first path)]
      (when-not (and (integer? i) (< -1 i (count kids)) (vector? (kids i)))
        (fail "no node at that path"))
      (rebuild tag props (assoc kids i (update-at (kids i) (rest path) f))))))

(defn- update-kids [layout path f]
  (update-at layout path (fn [n] (let [[tag props kids] (node-parts n)] (rebuild tag props (vec (f kids)))))))

(defn- spec-of
  "A component's kind and published props, code or composite."
  [library tag]
  (or (when-let [c (@registry tag)] {:kind (:kind c) :props (:props c)})
      (when-let [d (get library tag)] {:kind :composite :props (:props d {})})
      (fail "no component " tag)))

(defn- read-edn [text]
  (try (edn/read-string {:readers {}} (str text))
       (catch #?(:clj Exception :cljs :default) e
         (fail "not readable as EDN: " (or (ex-message e) (str e))))))

(defn- kw [x] (if (keyword? x) x (keyword (str/replace (str x) #"^:" ""))))

(defn- slot-text
  "What was typed for a slot's value -> the value. It is read as EDN where it is
  written as EDN (a string in quotes, a number, a keyword, a vector, nil, true);
  anything else is what a person types to say an object — its id, plainly:
  composer:mozart, not \"composer:mozart\" — and is that text."
  [text]
  (let [t (str/trim (str text))]
    (cond
      (re-find #"^[\"\[\{\(:#\\]" t)                     (read-edn t)
      (contains? #{"nil" "true" "false"} t)                (read-edn t)
      (re-matches #"[-+]?(\d+\.?\d*|\.\d+)([eE][-+]?\d+)?" t) (read-edn t)
      :else                                                t)))

(defn- coerce
  "A prop's value as a designer sends it (JSON) -> the value the document holds:
  text for a :string, a number, a keyword for a :source or :slot, and EDN text
  read for the rest. nil or \"\" removes the prop."
  [type v]
  (cond
    (or (nil? v) (= "" v)) nil
    (= type :string)       (str v)
    (#{:source :slot} type) (kw v)
    (= type :number)       (let [n (if (number? v) v (read-edn v))]
                             (if (number? n) n (fail "not a number: " v)))
    (string? v)            (read-edn v)
    :else                  v))

(defn- starting-props
  "Props for a newly placed component: its required ones, pointed at the first
  source or slot there is."
  [doc library tag]
  (into {}
        (for [[k p] (:props (spec-of library tag))
              :when (:required p)
              :let [v (case (:type p)
                        :source (first (keys (:ui/sources doc)))
                        :slot   (first (keys (:ui/state doc)))
                        :string "Untitled"
                        nil)]
              :when (some? v)]
          [k v])))

(def edit-commands
  "The designer's command table: name -> {:args :doc}. A path is a vector of
  child indexes from the layout's root ([] is the root); a name is a keyword's
  name; a query or a value is EDN text."
  {"set-title"     {:args ["text"] :doc "name the UI"}
   "set-doc"       {:args ["text"] :doc "say what the UI is for"}
   "add-node"      {:args ["parent path" "index" "tag" "props"]
                    :doc "place a component as a child of a container (index null appends; props, optional, is a map of prop name to value as set-prop takes them)"}
   "remove-node"   {:args ["path"] :doc "remove a node (and what is in it)"}
   "move-node"     {:args ["path" "new parent path" "index"] :doc "move a node to another place"}
   "wrap-node"     {:args ["path" "container tag"] :doc "put a node inside a new container"}
   "set-prop"      {:args ["path" "prop" "value"] :doc "set (or with no value, remove) a prop of a node"}
   "set-text"      {:args ["path" "strings"] :doc "set the strings of a :text or :heading"}
   "set-source"    {:args ["name" "query" "inputs"] :doc "add or change a data source: a Datalog query and the inputs for its :in"}
   "set-data-source" {:args ["name" "node" "relation"]
                      :doc "add or change a data source that is what a component provides: the node named with its `as` prop, and one of the relations it provides (a field's text is \"value\")"}
   "remove-source" {:args ["name"] :doc "remove a data source"}
   "set-slot"      {:args ["name" "initial value"] :doc "add or change a slot of the state; the value is EDN, or an object's id written plainly"}
   "remove-slot"   {:args ["name"] :doc "remove a slot of the state"}
   "set-slot-type" {:args ["name" "type"] :doc "say what a slot holds: a presentation type (a type of the graph, or one of the document's own); with no type, that it may hold anything"}
   "set-key"       {:args ["key" "value"] :doc "replace one top-level key of the document (:ui/commands, :ui/translators, …) with EDN"}
   "replace"       {:args ["document"] :doc "replace the whole document with EDN text"}})

(defn edit
  "Apply one designer command (`[name arg ...]`, as JSON gives it) to a document
  -> the new document. Throws ex-info on a command that cannot apply. The result
  is not checked here: `check` says what is wrong with it."
  [doc library [cmd & args]]
  (let [layout (:ui/layout doc [:stack])
        path   (fn [x] (if (sequential? x) (vec x) (fail "a path is a vector of child indexes")))
        on     (fn [f] (assoc doc :ui/layout (f layout)))]
    (case cmd
      "set-title" (assoc doc :ui/title (str (first args)))
      "set-doc"   (if (str/blank? (str (first args))) (dissoc doc :ui/doc) (assoc doc :ui/doc (str (first args))))

      "add-node"
      (let [;; the index may be left out: [parent tag] or [parent tag props]
            [parent index tag given] (if (or (string? (second args)) (keyword? (second args)))
                                       [(first args) nil (second args) (nth args 2 nil)]
                                       args)
            tag    (kw tag)
            parent (path parent)
            _      (when-not (= :container (:kind (spec-of library (first (node-at layout parent)))))
                     (fail "only a container takes children"))
            spec   (:props (spec-of library tag))
            given  (when (map? given)
                     (into {} (for [[k v] given
                                    :let [k (kw k)
                                          p (or (spec k) (fail tag " has no prop " k))
                                          v (coerce (:type p) v)]
                                    :when (some? v)]
                                [k v])))
            node   (let [props (merge (starting-props doc library tag) given)]
                     (cond-> (rebuild tag props [])
                       (= :text (:kind (spec-of library tag))) (conj "Text")))]
        (on #(update-kids % parent (fn [kids]
                                     (let [i (max 0 (min (count kids) (if (integer? index) index (count kids))))]
                                       (concat (take i kids) [node] (drop i kids)))))))

      "remove-node"
      (let [p (path (first args))]
        (when (empty? p) (fail "the root stays"))
        (on #(update-kids % (pop p) (fn [kids] (concat (take (peek p) kids) (drop (inc (peek p)) kids))))))

      "move-node"
      (let [[from to index] args
            from (path from) to (path to)
            node (or (node-at layout from) (fail "no node at that path"))]
        (when (empty? from) (fail "the root stays"))
        (when (= from (vec (take (count from) to))) (fail "a node cannot move into itself"))
        (when-not (= :container (:kind (spec-of library (first (node-at layout to)))))
          (fail "only a container takes children"))
        (let [same?   (= (pop from) to)
              ;; removing the node first shifts what follows it: among its siblings
              ;; the index, and under a later sibling the destination path itself
              index   (let [i (if (integer? index) index 1000000)]
                        (if (and same? (> i (peek from))) (dec i) i))
              depth   (dec (count from))
              to      (if (and (> (count to) depth) (= (pop from) (vec (take depth to))) (> (to depth) (peek from)))
                        (update to depth dec)
                        to)
              removed (update-kids layout (pop from) (fn [kids] (concat (take (peek from) kids) (drop (inc (peek from)) kids))))]
          (assoc doc :ui/layout
                 (update-kids removed to (fn [kids]
                                           (let [i (max 0 (min (count kids) index))]
                                             (concat (take i kids) [node] (drop i kids))))))))

      "wrap-node"
      (let [[p tag] args
            tag (kw tag)]
        (when-not (= :container (:kind (spec-of library tag))) (fail tag " is not a container"))
        (on #(update-at % (path p) (fn [n] (rebuild tag (starting-props doc library tag) [n])))))

      "set-prop"
      (let [[p prop v] args
            prop (kw prop)]
        (on #(update-at % (path p)
                        (fn [n]
                          (let [[tag props kids] (node-parts n)
                                spec (or (get (:props (spec-of library tag)) prop)
                                         (fail tag " has no prop " prop))
                                v    (coerce (:type spec) v)]
                            (rebuild tag (if (nil? v) (dissoc props prop) (assoc props prop v)) kids))))))

      "set-text"
      (let [[p strings] args]
        (on #(update-at % (path p)
                        (fn [n]
                          (let [[tag props _] (node-parts n)]
                            (when-not (= :text (:kind (spec-of library tag))) (fail tag " takes no text"))
                            (rebuild tag props (mapv str (if (sequential? strings) strings [strings]))))))))

      "set-source"
      (let [[n query inputs] args
            q   (read-edn query)
            ins (when-not (str/blank? (str inputs)) (read-edn inputs))]
        (when (str/blank? (str n)) (fail "a source needs a name"))
        (when-not (or (vector? q) (map? q)) (fail "a query is [:find … :where …]"))
        (when-not (or (nil? ins) (vector? ins)) (fail "inputs are a vector"))
        (assoc-in doc [:ui/sources (kw n)]
                  (cond-> (assoc (get-in doc [:ui/sources (kw n)] {}) :query q)
                    (seq ins) (assoc :inputs ins)
                    (empty? ins) (dissoc :inputs))))

      "set-data-source"
      (let [[n node relation] args]
        (when (str/blank? (str n)) (fail "a source needs a name"))
        (when (or (str/blank? (str node)) (str/blank? (str relation)))
          (fail "a data source names a node (its `as`) and a relation it provides"))
        (assoc-in doc [:ui/sources (kw n)] {:from (kw node) :relation (kw relation)}))

      "remove-source" (update doc :ui/sources dissoc (kw (first args)))

      "set-slot"
      (let [[n v] args]
        (when (str/blank? (str n)) (fail "a slot needs a name"))
        (assoc-in doc [:ui/state (kw n)] (when-not (str/blank? (str v)) (slot-text v))))

      "remove-slot"
      (let [slot  (kw (first args))
            doc   (update doc :ui/state dissoc slot)
            types (dissoc (:ui/slots doc) slot)]
        (if (seq types) (assoc doc :ui/slots types) (dissoc doc :ui/slots)))

      "set-slot-type"
      (let [[n t] args
            slot  (kw n)
            ;; a type, or [type] for a slot that holds a sequence of them
            text  (str/trim (str (if (sequential? t) (str "[" (first t) "]") t)))
            many? (and (str/starts-with? text "[") (str/ends-with? text "]"))
            text  (if many? (str/trim (subs text 1 (dec (count text)))) text)
            type  (when-not (str/blank? text) (cond-> (kw text) many? vector))]
        (when-not (contains? (:ui/state doc) slot) (fail (str "no slot " slot)))
        (let [types (if type
                      (assoc-in (:ui/slots doc) [slot :type] type)
                      (dissoc (:ui/slots doc) slot))]
          (if (seq types) (assoc doc :ui/slots types) (dissoc doc :ui/slots))))

      "set-key"
      (let [[k v] args
            k (keyword "ui" (str/replace (str k) #"^:?(ui/)?" ""))]
        (when-not (doc-keys k) (fail "no such key " k))
        (if (str/blank? (str v)) (dissoc doc k) (assoc doc k (read-edn v))))

      "replace"
      (let [d (read-edn (first args))]
        (if (map? d) d (fail "a document is an EDN map")))

      (fail "no such command " cmd))))

(defn outline
  "A document's own layout as a designer shows it: {\"path\" \"tag\" \"kind\"
  \"props\" {name EDN-text} \"text\" [...] \"children\" [...]}, nested."
  [doc library]
  (letfn [(walk [node path]
            (when (and (vector? node) (keyword? (first node)))
              (let [[tag props kids] (node-parts node)
                    kind (try (:kind (spec-of library tag)) (catch #?(:clj Exception :cljs :default) _ :unknown))]
                {"path"  path
                 "tag"   (name tag)
                 "kind"  (name kind)
                 "props" (into {} (for [[k v] props] [(name k) (if (string? v) v (g/print-form v))]))
                 "text"  (vec (filter string? kids))
                 "children" (vec (keep-indexed (fn [i k] (walk k (conj path i))) kids))})))]
    (walk (:ui/layout doc) [])))
