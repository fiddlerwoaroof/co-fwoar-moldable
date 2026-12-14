(ns co.fwoar.moldable.designing
  "The designer's working copy as data, and the panes drawn from it, as pure
  functions.

  A working copy is what POST /api/ui-draft answered for the text being
  designed: its outline, its sources, its slots, its problems. `relations`
  says them as relations — rows under a name, as any data source's are — and
  the designer publishes them as live sources (`source`: \"designer/outline\"
  …), so a part of the designer is a follower of one of them, drawn again from
  its rows by the function here that draws it (co.fwoar.moldable.live/drawer!):
  the outline, the palette. Nothing here touches a page: what a row's element
  does is a command it names (data-command), run by the one command loop.

  Plain string code, portable: what draws here in the browser can draw on a
  server."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.ui :as ui]))

(defn esc "Text escaped for HTML, as the browser's own drawing escapes it." [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;") (str/replace "'" "&#39;")))

(defn gadget
  "The attribute by which an element is a gadget: a click on it runs `command`
  (a vector: the name and what is given)."
  [command]
  (str " data-command=\"" (esc (json/write command)) "\""))

(defn value-gadget
  "The attribute by which a control is a gadget: its new value runs `command`
  with the value last."
  [command]
  (str " data-value-command=\"" (esc (json/write command)) "\""))

(defn path-key "A node's path as an element says it: its indexes, apart by commas." [path]
  (str/join "," path))

(defn source
  "The name a relation of the working copy is published under, live."
  [relation]
  (str "designer/" (name relation)))

(def columns
  "The columns of each relation of the working copy (`relations`)."
  {:outline    ["path" "tag" "hint" "selected"]
   :components ["tag" "kind" "doc"]
   :problems   ["path" "message"]
   :sources    ["name" "query" "inputs"]
   :slots      ["slot" "value" "type" "fixed" "given"]
   :keys       ["key" "text"]
   :types      ["type"]})

(defn- bare [s] (let [s (str s)] (if (str/starts-with? s ":") (subs s 1) s)))

(defn- outline-rows
  "The outline's nodes, each before what it holds: [path tag hint selected]."
  [node selected]
  (when node
    (let [{:strs [path tag props text children]} node
          hint (str (or (get props "title") (get props "source") (get props "slot") (first text) ""))]
      (cons [(path-key path) (str tag) (subs hint 0 (min 40 (count hint))) (= selected path)]
            (mapcat #(outline-rows % selected) children)))))

(def key-names
  "The parts of the interaction a designer edits as EDN, in the order the State
  pane has them."
  ["commands" "translators" "types"])

(defn relations
  "The working copy as relations -> {relation rows} (`columns`): `draft` is the
  store's answer for the text (its \"outline\", \"problems\", \"sources\",
  \"slots\", \"slot-types\"), `vocab` the components there are (the store's
  list: each {\"tag\" \"kind\" \"doc\" [\"presents\"]}) and `selected` the path
  of the node selected, or nil.

  - :outline — the layout's nodes, each before what it holds: its path (as
    `path-key` writes it), its tag, a few words of what it is of, whether it is
    the one selected;
  - :components — the components to place, as the store lists them (a view of a
    type is not one: it is what an :object-view shows);
  - :problems — where each is and what it is;
  - :sources — each source's name, query and inputs, as written;
  - :slots — each slot, in the document's order, what it starts with (as
    written), the type it holds, whether that type is fixed (a view's object
    holds what the view presents) and the object it is drawn on where the
    designer was opened on one (`given`: slot -> object), else nil;
  - :keys — the parts of the interaction edited as EDN (commands, translators,
    types), each with its text, as written (empty where the document has none);
  - :types — every presentation type the copy's command table knows, by name."
  ([draft vocab selected] (relations draft vocab selected nil))
  ([draft vocab selected given]
   (let [types (get-in draft ["table" "types"])]
     {:outline    (vec (outline-rows (get draft "outline") selected))
   :components (vec (for [{:strs [tag kind doc presents]} vocab :when (not presents)]
                      [(bare tag) (bare kind) (str (or doc ""))]))
   :problems   (vec (for [{:strs [path message]} (get draft "problems")]
                      [(str/join " " path) (str message)]))
   :sources    (vec (for [{:strs [name query inputs]} (get draft "sources")]
                      [(str name) (str query) (str inputs)]))
   :slots      (vec (for [[slot value] (get draft "slots")]
                      [(str slot) (str value) (str (or (get (get draft "slot-types") slot) ""))
                       (and (= "object" (str slot)) (some? (get draft "presents")))
                       (some-> (get given slot) str)]))
   :keys       (vec (for [k key-names] [k (str (or (get (get draft "keys") k) ""))]))
   :types      (vec (for [t (sort (distinct (concat (keys types) (mapcat val types))))] [(str t)]))})))

;; ---------------------------------------------------------------- the outline

(defn- depth [[path]] (if (= "" path) 0 (count (str/split path #","))))

(defn outline-html
  "The outline drawn from its rows (the working copy's :outline): the layout as
  a tree, each node a row that selects it (the command `design-select`) and, but
  for the root, can be dragged to another place."
  [rows]
  (if (empty? rows)
    "<p class=\"g-empty\">no layout</p>"
    (letfn [(items [rows d]
              ;; the rows at depth `d` from the front, each with what it holds -> [html rest]
              (loop [rows rows out []]
                (if (and (seq rows) (= d (depth (first rows))))
                  (let [[path tag hint selected] (first rows)
                        [kids more] (items (rest rows) (inc d))]
                    (recur more
                           (conj out
                                 (str "<li><div class=\"ud-row" (when selected " ud-selected") "\" data-select=\"" (esc path) "\""
                                      (gadget ["design-select" path])
                                      (when (seq path) " draggable=\"true\"") ">"
                                      "<code>" (esc tag) "</code> <span>" (esc hint) "</span></div>"
                                      (when (seq kids) (str "<ul>" kids "</ul>"))
                                      "</li>"))))
                  [(apply str out) rows])))]
      (str "<ul class=\"ud-tree\">" (first (items rows 0)) "</ul>"))))

;; ---------------------------------------------------------------- the palette

(def kinds
  "The kinds of component, in the order the palette has them."
  ["container" "view" "text" "control" "island" "behaviour" "composite"])

(def kinds-open
  "The kinds of component the palette shows opened: what a document is mostly made of."
  #{"container" "view" "text" "control"})

(defn palette-html
  "The palette drawn from its rows (the working copy's :components): the
  components there are, by kind, each kind folding, each component a chip that
  places it (the command `design-add`) and can be dragged onto the layout."
  [rows]
  (apply str
         (for [kind kinds
               :let [cs (filter #(= kind (second %)) rows)]
               :when (seq cs)]
           (str "<details class=\"ud-kinds\"" (when (kinds-open kind) " open") ">"
                "<summary class=\"ud-kind mono\">" kind " <span>" (count cs) "</span></summary>"
                (apply str (for [[tag _ doc] cs]
                             (str "<button class=\"ud-comp\" draggable=\"true\" data-add=\"" (esc tag) "\""
                                  (gadget ["design-add" tag])
                                  " title=\"" (esc doc) "\">" (esc tag) "</button>")))
                "</details>"))))

;; ------------------------------------------------------------- a property's row

(defn property-html
  "A property of a component as the designer's pane edits it, one labelled row:
  its name (and a mark where it is required) and what it is for, then a control
  holding its value — `input` \"text\", \"number\" or \"edn\" (a field), or
  \"menu\" (a menu of `options`, [value label] each, after one whose label is
  `blank` that holds nothing; `chosen` the one held), with `note` after a menu.
  The control holds the value under `live` (data-live): it is an `:edit`'s view,
  and a change of it runs the `:edit`'s command."
  [{:keys [name doc required input value options blank chosen note live]}]
  (let [n     (str name)
        id    (str "ud-prop-" n)
        held  (when live (str " data-live=\"" (esc live) "\""))]
    (str "<label for=\"" id "\"><code>" (esc n) "</code>" (when required " *")
         " <span class=\"ud-doc\">" (esc (or doc "")) "</span></label>"
         (if (= input "menu")
           (str "<select id=\"" id "\" data-prop=\"" n "\"" held "><option value=\"\">" (esc (or blank "—")) "</option>"
                (apply str (for [[v label] options]
                             (str "<option value=\"" (esc v) "\"" (when (= (str v) (str chosen)) " selected") ">"
                                  (esc label) "</option>")))
                "</select>"
                (when (seq note) (str "<span class=\"ud-doc\">" (esc note) "</span>")))
           (str "<input id=\"" id "\" data-prop=\"" n "\"" held " type=\"" (if (= input "number") "number" "text") "\""
                " value=\"" (esc (or value "")) "\" placeholder=\"" (if (= input "edn") "EDN" "") "\" />")))))

(ui/register! :property-field
  {:kind :control
   :doc "a property of a component as the designer edits it, in one labelled row: its name, what it is for, and a field or a menu holding its value. It is the view of an :edit written with it ([:edit {:command [:design-set-prop \"title\"]} [:property-field {:as :title :name \"title\" :input \"text\"}]]), which runs its command when the value changes"
   :props {:name     {:type :string :required true :doc "the property"}
           :doc      {:type :string :doc "what the property is for"}
           :required {:type :value :doc "true where the component must be given it"}
           :input    {:type :string :doc "how its value is given: \"text\", \"number\", \"edn\" (a field) or \"menu\" (one of :options)"}
           :value    {:type :string :doc "the value as it stands, as written (a field's)"}
           :options  {:type :value :doc "a menu's choices: [[value label] ...]"}
           :blank    {:type :string :doc "what a menu's choice of nothing is called"}
           :chosen   {:type :string :doc "the choice a menu holds (an option's value)"}
           :note     {:type :string :doc "a line after a menu"}}
   :provides {:value {:doc "the value its control holds (read in the browser)" :columns ["value"] :live true
                      :rows (fn [_ {:keys [value chosen]} _] (if-let [v (not-empty (or chosen value))] [[v]] []))}}
   :render (fn [_ {:keys [as] :as props} _]
             (property-html (assoc props :live (when (keyword? as) (ui/live-name as :value)))))
   :pane (fn [_ {:keys [name value chosen]} _]
           (cond-> {"label" (str name)}
             (or chosen value) (assoc "value" (str (or chosen value)))))})

;; ------------------------------------------------------------------ the panes
;;
;; The panes of the designer's right side, each drawn from the relations of the
;; working copy it shows (and what the designer has chosen: the source shown, the
;; types there are): the same markup the designer wrote from its own state.

(defn problems-html
  "The Component pane where nothing is selected: what to do, and the working
  copy's problems (its :problems rows)."
  [rows]
  (str "<p class=\"g-empty\">Click a component on the canvas or in the outline. A palette click adds one.</p>"
       (when (seq rows)
         (str "<h4>Problems</h4><ul class=\"ud-problems\">"
              (apply str (for [[path message] rows]
                           (str "<li><code>" (esc path) "</code> — " (esc message) "</li>")))
              "</ul>"))))

(defn sources-html
  "The Sources pane: the working copy's sources (its :sources rows), each a
  gadget that shows it (`design-source`), and the one called `shown` (or a new
  one, where none is) to change, run or remove."
  [rows shown]
  (let [[cname query inputs :as cur] (first (filter #(= shown (first %)) rows))]
    (str "<div class=\"ud-list\">"
         (apply str (for [[n] rows]
                      (str "<button data-source=\"" (esc n) "\"" (gadget ["design-source" n]) (when (= n shown) " class=\"active\"") ">"
                           (esc n) "</button>")))
         "<button data-source=\"\"" (gadget ["design-source" ""]) ">＋ new</button></div>"
         "<label for=\"ud-src-name\">name</label>"
         "<input id=\"ud-src-name\" value=\"" (esc (or cname "")) "\"" (when cur " readonly") " placeholder=\"works\" />"
         "<label for=\"ud-src-query\">query <span class=\"ud-doc\">Datalog</span></label>"
         "<textarea id=\"ud-src-query\" rows=\"7\" spellcheck=\"false\" "
         "placeholder=\"[:find ?w ?year :where [?w :work/year ?year]]\">" (esc (or query "")) "</textarea>"
         "<label for=\"ud-src-inputs\">inputs <span class=\"ud-doc\">for its :in — e.g. [[:state :author]]; the source waits until each slot holds something, unless the input is [:optional [:state :venue]], which gives the query nil while the slot is empty</span></label>"
         "<input id=\"ud-src-inputs\" value=\"" (esc (or inputs "")) "\" spellcheck=\"false\" />"
         "<div class=\"ud-actions\">"
         "<button data-src-apply" (gadget ["design-source-apply"]) " class=\"ud-primary\">" (if cur "Apply" "Add") "</button>"
         "<button data-src-run" (gadget ["design-source-run"]) ">Run</button>"
         (when cur (str "<button data-src-remove" (gadget ["design-source-remove"]) " class=\"ud-danger\">remove</button>"))
         "</div><div id=\"ud-src-out\" class=\"ud-out\"></div>")))

(def ^:private key-help
  {"commands"    ["What a click can do. Each has a name, the arguments it takes — a name and the type of thing it must be — and what it does with them: usually, put one in a slot."
                  "name → {:doc :key :args [[name type]] :do [[effect …]]}"]
   "translators" ["Which command a click runs, said for a type of thing: a click on any composer, wherever one is shown, runs the command named, with :object standing for the one clicked."
                  "[{:from type :gesture :select :command [name :object] :when query}]"]
   "types"       ["Rarely needed: the types of plain values (a year, a word) this screen makes clickable. Objects have their types already."
                  "{type {:isa supertype}}"]})

(defn slots-html
  "The State pane's slots (the working copy's :slots rows), each with what it
  starts with, what it holds — one of `types` (the :types rows' names), but for
  one whose type is fixed (a view's own object, which holds what the view
  presents) — and, where it is drawn on another object than the one it keeps
  (the one the designer was opened on), a gadget to keep that one; then a slot
  to add."
  [slots types]
  (str "<h4>Slots</h4>"
       "<p class=\"ud-doc\">A slot remembers a choice — which composer was clicked. What is written here is "
       "what the screen <em>starts</em> with: leave it empty for nothing chosen, or type an object's id "
       "(as its address has it) to start with that one chosen.</p>"
       (apply str
              (for [[s value held fixed on] slots
                    :let [held (not-empty held)]]
                (str "<div class=\"ud-slot\"><code>" (esc s) "</code>"
                     "<input data-slot-value=\"" (esc s) "\"" (value-gadget ["design-slot-value" s]) " value=\"" (esc value) "\" placeholder=\"starts empty — or an object's id, or a value\" />"
                     ;; what it holds: its type (a view's object is what the view presents)
                     (if fixed
                       (str "<span class=\"ud-doc\">" (esc (or held "")) "</span>")
                       (str "<select data-slot-type=\"" (esc s) "\"" (value-gadget ["design-slot-type" s]) " title=\"what the slot holds\">"
                            "<option value=\"\">holds anything</option>"
                            (apply str (for [t types]
                                         (str "<option value=\"" (esc t) "\"" (when (= t held) " selected") ">"
                                              (esc t) "</option>")))
                            ;; a slot that holds a sequence (a path), as the document says it
                            (when (and held (str/starts-with? held "["))
                              (str "<option value=\"" (esc held) "\" selected>a path of "
                                   (esc (subs held 1 (dec (count held)))) "</option>"))
                            "</select>"))
                     "<button data-slot-remove=\"" (esc s) "\"" (gadget ["design-slot-remove" s]) " class=\"ud-danger\">✕</button></div>"
                     ;; drawn on another object than the one it keeps (the one the
                     ;; designer was opened on): said, and kept only when asked
                     (when (and on (not= (pr-str on) value))
                         (str "<div class=\"ud-slot ud-given\"><span class=\"ud-doc\">drawn here on <code>" (esc on)
                              "</code>, the object it was opened on</span>"
                              "<button data-slot-example=\"" (esc s) "\"" (gadget ["design-slot-example" s]) " title=\"Keep this object as what the slot starts with: a view's example\">"
                              "keep it</button></div>")))))
       "<div class=\"ud-slot\"><input id=\"ud-slot-new\" placeholder=\"a new slot's name\" /><button data-slot-add" (gadget ["design-slot-add"]) ">add</button></div>"
       "<p class=\"ud-doc\">A source reads a slot with <code>[:state :slot]</code> among its inputs (and waits "
       "until the slot holds something); a command sets one with <code>[:set :slot :arg]</code>.</p>"))

(defn keys-html
  "The State pane's parts of the interaction, each as EDN to edit (the working
  copy's :keys rows): what it is, how it is written, its text."
  [keys]
  (apply str
              (for [[k text] keys
                    :let [[what hint] (key-help k)]]
                (str "<h4>" k "</h4><p class=\"ud-doc\">" (esc what) "</p><p class=\"ud-doc\"><code>" (esc hint) "</code></p>"
                     "<textarea data-key=\"" k "\"" (value-gadget ["design-key" k]) " rows=\"" (if (= k "types") 2 6) "\" spellcheck=\"false\">"
                     (esc text) "</textarea>"))))

(defn state-html
  "The State pane: the slots, then the interaction's parts (`slots-html`,
  `keys-html`)."
  [slots keys types]
  (str (slots-html slots types) (keys-html keys)))

;; ------------------------------------------------------------- the components
;;
;; What a document needs to be a designer's chrome: the working copy as data (an
;; invisible :working-copy, providing the relations above — live: the browser's
;; designer publishes them — and the kinds of component), and a follower of each
;; relation, drawn by the function above that draws it, here or on a server
;; alike: an element that says what it follows and how it is drawn (data-follows,
;; data-rows), drawn again from the rows by its difference from the last drawing
;; (co.fwoar.moldable.live). The designer itself writes its outline's and
;; palette's hooks with `follower-html`, as these components draw them.

(def ^:private relation-docs
  {:outline    "the layout's nodes, each before what it holds: path, tag, a few words of what it is of, whether it is the one selected"
   :components "the components to place: tag, kind, what it is for"
   :problems   "the copy's problems: where each is, what it is"
   :sources    "the copy's sources: name, query and inputs, as written"
   :slots      "the copy's slots: what each starts with, the type it holds, whether that is fixed, the object it is drawn on"
   :keys       "the parts of the interaction edited as EDN: commands, translators, types, each with its text"
   :types      "the presentation types the copy's command table knows"})

(defn follower-html
  "A follower's hook: an element (with `id` where one is given) that says the
  live source it follows and the kind of drawing it is drawn again by
  (data-follows, data-rows; `attrs` are more of its data-* attributes), holding
  what `draw` makes of `rows` — nothing while there are none, until they come."
  [{:keys [id live kind attrs]} draw rows]
  (str "<div" (when id (str " id=\"" (esc id) "\""))
       (when live (str " data-follows=\"" (esc live) "\" data-rows=\"" (esc kind) "\""))
       (apply str (for [[k v] (sort-by key attrs) :when (some? v)] (str " data-" (name k) "=\"" (esc (str v)) "\"")))
       ">" (when (seq rows) (draw rows)) "</div>"))

(ui/register! :working-copy
  {:kind :behaviour
   :doc "invisible: a designer's working copy of a UI document, as data. It provides, live — kept current by the designer as the copy changes — :outline, :components, :problems, :sources, :slots, :keys and :types (co.fwoar.moldable.designing/relations), and :kinds, the kinds of component in the palette's order. Named :designer, it is what the designer publishes (\"designer/outline\" …); :design-outline, :design-palette and the panes' components follow it"
   :props {}
   :provides (assoc (into {} (for [[r cols] columns]
                               [r {:doc (relation-docs r) :columns cols :live true :rows (fn [_ _ _] [])}]))
                    :kinds {:doc "the kinds of component, in the order the palette has them, and whether each is shown opened"
                            :columns ["kind" "open"]
                            :rows (fn [_ _ _] (mapv (fn [k] [k (contains? kinds-open k)]) kinds))})
   :pane (fn [_ {:keys [as]} _] (cond-> {} as (assoc "live" (ui/live-name as :outline))))
   :render (fn [_ {:keys [as]} _]
             (ui/behaviour-mark "working-copy" {:live (when as (ui/live-name as :outline))}))})

(defn- follower!
  "Register a component that follows a relation of the working copy: drawn by
  `draw` ((fn [rows props] html)) from its :source's rows, the kind `kind`."
  [tag kind doc draw & {:keys [props attrs]}]
  (ui/register! tag
    {:kind :control
     :doc doc
     :props (merge {:source {:type :source :required true :doc "the relation it follows: a :working-copy's"}} props)
     :pane (fn [_ {:keys [source]} _]
             (cond-> {} (:live source) (assoc "follows" (:live source) "rows" kind)))
     :render (fn [_ {:keys [source] :as props} _]
               (follower-html {:live (:live source) :kind kind :attrs (when attrs (attrs props))}
                              #(draw % props) (ui/rows-of source)))}))

(follower! :design-outline "design-outline"
  "a designer's outline: the layout of the working copy as a tree, each node a row that selects it and can be dragged; given a :working-copy's :outline"
  (fn [rows _] (outline-html rows)))

(follower! :design-palette "design-palette"
  "a designer's palette: the components there are, by kind, each a chip that places it; given a :working-copy's :components"
  (fn [rows _] (palette-html rows)))

(follower! :design-problems "design-problems"
  "a designer's Component pane where nothing is selected: what to do, and the working copy's problems; given a :working-copy's :problems"
  (fn [rows _] (problems-html rows)))

(follower! :design-sources "design-sources"
  "a designer's Sources pane: the working copy's sources, and the one shown to change, run or remove; given a :working-copy's :sources"
  (fn [rows {:keys [shown]}] (sources-html rows shown))
  :props {:shown {:type :string :doc "the source shown (none: a new one)"}}
  :attrs (fn [{:keys [shown]}] {:shown shown}))

(follower! :design-slots "design-slots"
  "a designer's slots: what each starts with and holds, and a slot to add; given a :working-copy's :slots, and its :types for what a slot may hold"
  (fn [rows {:keys [types]}] (slots-html rows (map first (ui/rows-of types))))
  :props {:types {:type :source :doc "the types a slot may hold: a :working-copy's :types"}}
  :attrs (fn [{:keys [types]}] {:types (:live types)}))

(follower! :design-keys "design-keys"
  "a designer's parts of the interaction, each as EDN to edit: commands, translators, types; given a :working-copy's :keys"
  (fn [rows _] (keys-html rows)))
