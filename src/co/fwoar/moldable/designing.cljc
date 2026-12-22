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
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [co.fwoar.moldable.command-views :as command-views]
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

(defn taking-gadget
  "The attribute by which an element is a gadget that gives `command` what was typed
  beside it: each argument it lacks is read where the pane holds it, the field that
  carries the argument's name (data-live: `held-as`), as a view that accepts a command
  in the page is read (co.fwoar.moldable.client, data-accept-command)."
  [command]
  (str " data-accept-command=\"" (esc (json/write command)) "\""))

(defn held-as
  "The attribute by which a field says which argument of a command it holds: what a
  `taking-gadget` beside it gives its command."
  [argument]
  (str " data-live=\"" (esc argument) "\""))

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
   :types      ["type"]
   :node       ["path" "tag" "kind" "doc" "text"]
   :fields     ["prop" "common" "set" "html"]
   :text       ["text"]
   :dug        ["root" "title" "type" "types" "steps" "error" "dug"]
   :attributes ["dir" "attr" "doc" "count" "values"]})

(def published
  "The order the relations are published in: what a follower reads beside the
  relation it follows comes before it — the State pane reads the parts and the
  types beside the slots, the Component pane the fields beside the node, Dig the
  attributes and the slots beside what was dug."
  (let [followed [:slots :node :dug :text]]
    (concat (remove (set followed) (sort (keys columns))) followed)))

(defn- bare [s] (let [s (str s)] (if (str/starts-with? s ":") (subs s 1) s)))

(defn- outline-rows
  "The outline's nodes, each before what it holds: [path tag hint selected]."
  [node selected]
  (when node
    (let [{:strs [path tag props text children]} node
          hint (str (or (get props "title") (get props "source") (get props "slot") (first text) ""))]
      (cons [(path-key path) (str tag) (subs hint 0 (min 40 (count hint))) (= selected path)]
            (mapcat #(outline-rows % selected) children)))))

(defn node-at
  "The outline node (the store's draft's \"outline\") at a path, or nil."
  [node path]
  (cond
    (nil? node)   nil
    (empty? path) node
    :else (recur (first (filter #(= (first path) (peek (get % "path"))) (get node "children")))
                 (rest path))))

(defn spec-of
  "The component called `tag` (bare) as the store's list says it, or nil."
  [vocab tag]
  (first (filter #(= (str ":" tag) (get % "tag")) vocab)))

(defn number-of
  "The number a text writes (\"3\", \"-0.5\"), a whole one as a whole number; nil
  where it writes none."
  [text]
  (when-let [t (re-matches #"\s*([-+]?(?:\d+\.?\d*|\.\d+)(?:[eE][-+]?\d+)?)\s*" (str text))]
    (let [n (double (parse-double (second t)))]
      (if (and (== n (Math/floor n)) (< (Math/abs n) 1e15)) (long n) n))))

(defn prop-value
  "What was typed (`text`) for a property of the component called `tag`, as the edit
  command `set-prop` is given it: nothing typed is no value (nil: it clears it), and
  a property the component says is a number is one."
  [vocab tag prop text]
  (let [type (some #(when (= prop (bare (get % "name"))) (bare (get % "type"))) (get (spec-of vocab tag) "props"))]
    (cond (= "" text)       nil
          (= "number" type) (or (number-of text) text)
          :else             text)))

(defn title-of
  "What the store's answer about an object (`data`: /api/ui-attributes') calls the
  object `ref` that its attribute `attr` leads to (`dir`: \"out\" of it, \"in\" to it);
  the ref itself where it does not say."
  [data attr dir ref]
  (or (first (for [a (get data dir) :when (= attr (str (get a "attr")))
                   v (get a "values") :when (and (map? v) (= ref (str (get v "ref"))))]
               (str (get v "title"))))
      ref))

(defn slot-rows
  "The working copy's :slots rows (`relations`), from its draft and the state it is
  drawn in that its document does not hold."
  [draft given]
  (vec (for [[slot value] (get draft "slots")]
         [(str slot) (str value) (str (or (get (get draft "slot-types") slot) ""))
          (and (= "object" (str slot)) (some? (get draft "presents")))
          (some-> (get given slot) str)])))

(declare field-html)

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
  - :types — every presentation type the copy's command table knows, by name;
  - :node — the node selected, where one is: its path, tag and kind, what its
    component is for, its text (one string a line);
  - :fields — the selected node's properties, in its component's order: each
    with whether it is one every component takes (an id, a class), whether the
    node sets it, and its row drawn through :edit (the draft's \"editors\" and
    \"fields\": `field-html`);
  - :text — the working text, one row;
  - :dug — what the designer has dug to (`more`'s :dig: {:root :root-title
    :root-type :steps :data :error}): where it began, its title and type, the
    types of what is shown, the steps taken from there ([attr dir title] each),
    an error, whether there is anything to show; one row;
  - :attributes — what /api/ui-attributes answered of what is shown: each
    attribute, out of it (\"out\") or into it (\"in\"), what it is, how many
    values, a few of them (a reference as [ref title]).

  `more`: {:source the working text, :dig what was dug}."
  ([draft vocab selected] (relations draft vocab selected nil nil))
  ([draft vocab selected given] (relations draft vocab selected given nil))
  ([draft vocab selected given {:keys [source dig]}]
   (let [types (get-in draft ["table" "types"])
         n     (when selected (node-at (get draft "outline") selected))
         spec  (when n (spec-of vocab (get n "tag")))
         {:keys [root root-type root-title steps data error]} dig]
     {:outline    (vec (outline-rows (get draft "outline") selected))
      :node       (if n
                    (let [{:strs [path tag kind text]} n]
                      [[(path-key path) (str tag) (str kind) (str (or (get spec "doc") "")) (str/join "\n" text)]])
                    [])
      :fields     (if n
                    (let [k (path-key (get n "path"))]
                      (vec (for [p (get spec "props")
                                 :let [prop (bare (get p "name"))]]
                             [prop (boolean (get p "common")) (some? (get (get n "props") prop))
                              (field-html p (get-in draft ["editors" k]) (get-in draft ["fields" k]))])))
                    [])
      :text       [[(str (or source (get draft "source") ""))]]
      :dug        [[(some-> root str) (some-> root-title str) (some-> root-type str)
                    (mapv str (get data "types"))
                    (mapv (fn [{:strs [attr dir title]}] [(str attr) (str dir) (str title)]) steps)
                    (some-> error str) (some? data)]]
      :attributes (vec (for [dir ["out" "in"]
                             {:strs [attr doc values] many "count"} (get data dir)]
                         [dir (str attr) (str (or doc "")) many
                          (mapv #(if (map? %) [(str (get % "ref")) (str (get % "title"))] (str %)) values)]))
   :components (vec (for [{:strs [tag kind doc presents]} vocab :when (not presents)]
                      [(bare tag) (bare kind) (str (or doc ""))]))
   :problems   (vec (for [{:strs [path message]} (get draft "problems")]
                      [(str/join " " path) (str message)]))
   :sources    (vec (for [{:strs [name query inputs]} (get draft "sources")]
                      [(str name) (str query) (str inputs)]))
   :slots      (slot-rows draft given)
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
   ;; for a port: the property, what it is for, and the gadget that holds its value
   :pane (fn [_ {:keys [as name doc required input value options blank chosen note]} _]
           (let [held (str (or chosen value ""))
                 live (when (keyword? as) (ui/live-name as :value))]
             (cond-> {"label"  (str name)
                      "gadget" (if (= input "menu")
                                 (ui/gadget "option-pane" :none "" :blank (or blank "—") :value held :live live
                                            :options (vec (for [[v label] options] {"value" (str v) "text" (str label)})))
                                 (ui/gadget "text-field" :value held :live live
                                            :placeholder (when (= input "edn") "EDN")))}
               (or chosen value) (assoc "value" held)
               (seq doc)         (assoc "doc" doc)
               required          (assoc "required" true)
               (seq note)        (assoc "note" note))))})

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
         "<input id=\"ud-src-name\"" (held-as "name") " value=\"" (esc (or cname "")) "\"" (when cur " readonly") " placeholder=\"works\" />"
         "<label for=\"ud-src-query\">query <span class=\"ud-doc\">Datalog</span></label>"
         "<textarea id=\"ud-src-query\"" (held-as "query") " rows=\"7\" spellcheck=\"false\" "
         "placeholder=\"[:find ?w ?year :where [?w :work/year ?year]]\">" (esc (or query "")) "</textarea>"
         "<label for=\"ud-src-inputs\">inputs <span class=\"ud-doc\">for its :in — e.g. [[:state :author]]; the source waits until each slot holds something, unless the input is [:optional [:state :venue]], which gives the query nil while the slot is empty</span></label>"
         "<input id=\"ud-src-inputs\"" (held-as "inputs") " value=\"" (esc (or inputs "")) "\" spellcheck=\"false\" />"
         "<div class=\"ud-actions\">"
         "<button data-src-apply" (taking-gadget ["design-source-apply"]) " class=\"ud-primary\">" (if cur "Apply" "Add") "</button>"
         "<button data-src-run" (taking-gadget ["design-source-run"]) ">Run</button>"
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
       "<div class=\"ud-slot\"><input id=\"ud-slot-new\"" (held-as "slot") " placeholder=\"a new slot's name\" /><button data-slot-add" (taking-gadget ["design-slot-add"]) ">add</button></div>"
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

;; ------------------------------------------------- the last three panes
;;
;; The Component pane of a selected node, Dig and EDN, drawn from relations as the
;; others are: the node and its fields, what was dug and the attributes the store
;; answered of it, the working text.

(defn field-html
  "One property as the Component pane draws it: every property comes drawn through
  :edit with the working copy (co.fwoar.moldable.store/draft) — one a view edits
  (by the kind of value it holds: the draft's \"editors\", by property) under its
  label here, and the rest (text, numbers, EDN, the menus of the sources, the
  slots and the views of a type: the draft's \"fields\") as the pane's labelled
  row, whole. Either way a change of the value runs the :edit's command,
  design-set-prop, in the command loop; nothing here draws a control."
  [{:strs [name required doc] kind "is"} editors fields]
  (let [n (bare name)]
    (if-let [editor (get editors n)]
      (str "<label for=\"ud-prop-" n "\"><code>" (esc n) "</code>" (when required " *")
           " <span class=\"ud-doc\">" (esc (or doc "")) "</span></label>"
           "<div class=\"ud-editor\" data-editor-prop=\"" n "\" data-kind=\"" (esc kind) "\">" editor "</div>")
      (get fields n ""))))

(defn node-html
  "The Component pane of the node selected (the working copy's :node row), its
  properties (its :fields rows) each drawn as `field-html` drew it — those every
  component takes folded away until one is set — and the gadgets that move, wrap
  and remove it."
  [[path tag kind doc text] fields]
  (let [root?  (= "" path)
        depth  (if root? 0 (count (str/split path #",")))
        common (filter second fields)]
    (str "<h4><code>" (esc tag) "</code> <span class=\"mono ud-doc\">" (esc kind) "</span></h4>"
         "<p class=\"ud-doc\">" (esc doc) "</p>"
         (when (= kind "text")
           (str "<label for=\"ud-text\">text <span class=\"ud-doc\">one string per line</span></label>"
                "<textarea id=\"ud-text\"" (value-gadget ["design-set-text"]) " rows=\"4\">" (esc text) "</textarea>"))
         (apply str (map #(nth % 3) (remove second fields)))
         (when (seq common)
           (str "<details class=\"ud-common\"" (when (some #(nth % 2) common) " open") ">"
                "<summary>id and class</summary>"
                (apply str (map #(nth % 3) common))
                "</details>"))
         "<div class=\"ud-actions\">"
         "<button data-move=\"-1\"" (gadget ["design-move" -1]) (when root? " disabled") " title=\"Move earlier\">↑</button>"
         "<button data-move=\"1\"" (gadget ["design-move" 1]) (when root? " disabled") " title=\"Move later\">↓</button>"
         "<button data-out" (gadget ["design-move-out"]) (when (< depth 2) " disabled") " title=\"Move out of its container\">⇤</button>"
         "<button data-wrap=\"row\"" (gadget ["design-wrap" "row"]) " title=\"Put it in a row\">in row</button>"
         "<button data-wrap=\"stack\"" (gadget ["design-wrap" "stack"]) " title=\"Put it in a stack\">in stack</button>"
         "<button data-wrap=\"section\"" (gadget ["design-wrap" "section"]) " title=\"Put it in a section\">in section</button>"
         "<button data-remove" (gadget ["design-remove"]) (when root? " disabled") " class=\"ud-danger\">remove</button>"
         "</div>")))

(defn slot-refs
  "The slots that hold an object, as [slot ref], from the working copy's :slots
  rows: the object it is drawn on, else what it starts with, read as EDN."
  [slots]
  (for [[slot value _ _ given] slots
        :let [v (or given (try (edn/read-string (str value)) (catch #?(:clj Exception :cljs :default) _ nil)))]
        :when (string? v)]
    [slot v]))

(defn dig-html
  "The Dig pane: what was dug to (the working copy's :dug row), the attributes
  the store answered of it (its :attributes rows) — a reference a gadget that
  digs into it, each attribute gadgets that make the path to it a source, from
  the slot that holds where it began (one of the :slots rows' objects) or over
  every one of its type — and the way back along the steps taken."
  [dug attributes slots]
  (let [[root title type types steps error dug?] (first dug)
        refs   (slot-refs slots)
        rooted (first (for [[slot v] refs :when (= v root)] slot))
        value  (fn [attr dir v]
                 (if (vector? v)
                   (let [[ref t] v]
                     (str "<button class=\"ud-dig-go\" data-dig-go=\"" (esc ref) "\"" (gadget ["design-dig-into" ref attr dir]) " data-dig-attr=\"" (esc attr)
                          "\" data-dig-dir=\"" dir "\" title=\"dig into " (esc ref) "\">" (esc t) "</button>"))
                   (str "<span class=\"ud-dig-value\">" (esc (str v)) "</span>")))
        row    (fn [[dir attr doc many values]]
                 (str "<tr><td><code title=\"" (esc doc) "\">" (esc attr) "</code>"
                      (when (and (number? many) (> many (count values))) (str " <span class=\"ud-doc\">" many "</span>"))
                      "</td><td>" (str/join " " (map #(value attr dir %) values)) "</td><td class=\"ud-dig-make\">"
                      (when rooted
                        (str "<button data-dig-source=\"slot\"" (gadget ["design-dig-source" attr dir "slot"])
                             " data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                             "\" title=\"a source for the " (esc rooted) " this UI holds\">＋ this</button>"))
                      (when type
                        (str "<button data-dig-source=\"type\"" (gadget ["design-dig-source" attr dir "type"])
                             " data-dig-attr=\"" (esc attr) "\" data-dig-dir=\"" dir
                             "\" title=\"a source over every " (esc type) "\">＋ every " (esc type) "</button>"))
                      "</td></tr>"))
        of     (fn [dir] (filter #(= dir (first %)) attributes))]
    (str "<p class=\"ud-doc\">Dig from an object to what is worth showing: follow a reference to see what it leads to; "
         "<strong>＋</strong> makes the path to an attribute a source.</p>"
         "<div class=\"ud-slot\"><input id=\"ud-dig-ref\"" (held-as "object") " list=\"ud-dig-refs\" spellcheck=\"false\" placeholder=\"the id of an object, as its address has it\" value=\""
         (esc (or root "")) "\" /><datalist id=\"ud-dig-refs\">"
         (apply str (for [[slot v] refs] (str "<option value=\"" (esc v) "\">" (esc slot) "</option>")))
         "</datalist><button data-dig-root" (taking-gadget ["design-dig"]) ">look</button></div>"
         (when error (str "<p class=\"g-err mono\">" (esc error) "</p>"))
         (when dug?
           (str "<div class=\"ud-dig-path mono\">"
                "<button data-dig-back=\"0\"" (gadget ["design-dig-back" 0]) ">" (esc (or title root)) "</button>"
                (apply str (map-indexed (fn [i [attr dir t]]
                                          (str " " (if (= dir "in") "←" "→") " <code>" (esc attr) "</code> "
                                               "<button data-dig-back=\"" (inc i) "\"" (gadget ["design-dig-back" (inc i)]) ">" (esc t) "</button>"))
                                        steps))
                "</div>"
                "<p class=\"ud-doc\">" (esc (str/join " · " types))
                (when-not rooted " — no slot of this UI holds the starting object, so a source can only be over every one of its type")
                "</p>"
                "<h4>Says of it</h4><table class=\"ud-dig\"><tbody>" (apply str (map row (of "out"))) "</tbody></table>"
                (when (seq (of "in"))
                  (str "<h4>Points at it</h4><table class=\"ud-dig\"><tbody>" (apply str (map row (of "in"))) "</tbody></table>")))))))

(defn edn-html
  "The EDN pane: the working text (the working copy's :text row) to edit whole,
  and the gadget that takes it as the document."
  [rows]
  (str "<textarea id=\"ud-edn\"" (held-as "document") " rows=\"28\" spellcheck=\"false\">" (esc (ffirst rows)) "</textarea>"
       "<div class=\"ud-actions\"><button data-edn-apply" (taking-gadget ["design-edn-apply"]) " class=\"ud-primary\">Apply</button></div>"))

;; ------------------------------------------------- the same, as panes for a port
;;
;; What a port that draws natively is given of a working copy (its draft asked for as
;; panes: co.fwoar.moldable.store/draft's `form`): the outline as a gadget with a
;; selection, the node selected and its properties, each the `:edit` pane the store made,
;; the problems. A port draws each with its platform's own controls; which command a
;; choice or a changed value runs is said here, as it is in the markup above.

(def ^:private kind-symbols
  "What a kind of component is drawn with beside its name, as SF Symbols are named
  (what a command's \"symbol\" is)."
  {"container" "rectangle.split.2x1" "view" "tablecells" "text" "textformat" "control" "switch.2"
   "composite" "square.stack.3d.up" "island" "safari" "behaviour" "gearshape"})

(defn outline-pane
  "The outline of a draft (the store's \"outline\") as a pane: a gadget of class
  \"outline\", its \"rows\" nested ({\"id\" \"title\" \"detail\" \"symbol\" \"children\"}),
  its \"value\" the id of the row selected; choosing a row runs `design-select` with its id.
  A row that can be taken hold of says what is then held (\"drag\": {\"move\" its id}; not
  the root), and while something is held `drops` are the places it can be let go
  (co.fwoar.moldable.working-copy/drops), each with the command that does it."
  ([outline selected] (outline-pane outline selected nil))
  ([outline selected drops]
   (letfn [(row [{:strs [path tag kind children] :as node}]
             (let [[_ _ hint] (first (outline-rows (dissoc node "children") nil))]
               (cond-> {"id" (path-key path) "title" (str tag) "symbol" (kind-symbols kind "questionmark.square.dashed")}
                 (seq path)     (assoc "drag" {"move" (path-key path)})
                 (seq hint)     (assoc "detail" hint)
                 (seq children) (assoc "children" (mapv row children)))))]
     {"tag" "design-outline" "kind" "control"
      "gadget" (ui/gadget "outline" :rows (if outline [(row outline)] [])
                          :value (some-> selected path-key)
                          :value-changed ["design-select"]
                          :drops drops)})))

(defn palette-pane
  "The palette as a pane, from its rows (the working copy's :components): \"menus\", a
  menu of push-buttons for each kind of component there is (\"label\" the kind, \"items\"
  gadgets that place one: clicked, in the container selected or after the node; dragged,
  holding \"drag\" {\"add\" tag}); \"library\", the same as an outline gadget to drag
  from (a row for each kind, opened where `kinds-open` says, holding a row for each of its
  components: what it is for beside it, what it holds where it is dragged, and its own
  command, \"activate\", to place it as a click does); and \"remove\", the push-button
  that takes away the node selected (the root of a layout is not taken away)."
  [rows selected]
  (let [by-kind (for [kind kinds
                      :let [cs (filter #(= kind (second %)) rows)]
                      :when (seq cs)]
                  [kind cs])]
    {"tag" "design-palette" "kind" "control"
     "menus" (vec (for [[kind cs] by-kind]
                    {"label" kind
                     "items" (vec (for [[tag _ doc] cs]
                                    (assoc (ui/gadget "push-button" :label (str tag) :title (str doc) :activate ["design-add" (str tag)])
                                           "drag" {"add" (str tag)})))}))
     "library" (ui/gadget "outline"
                          :rows (vec (for [[kind cs] by-kind]
                                       (cond-> {"id" (str "kind/" kind) "title" (str/capitalize kind)
                                                "symbol" (kind-symbols kind "questionmark.square.dashed")
                                                "children" (vec (for [[tag _ doc] cs]
                                                                  (cond-> {"id" (str tag) "title" (str tag)
                                                                           "symbol" (kind-symbols kind "questionmark.square.dashed")
                                                                           "drag" {"add" (str tag)} "activate" ["design-add" (str tag)]}
                                                                    (seq (str doc)) (assoc "detail" (str doc)))))}
                                         (not (kinds-open kind)) (assoc "closed" true)))))
     "remove" (ui/gadget "push-button" :label "Remove" :enabled (boolean (seq selected)) :activate ["design-remove"])}))

(defn node-pane
  "The node selected as a pane — its \"title\" (its component), \"of\" (the kind of
  component), \"doc\", and its \"fields\" and \"common\" (an id and a class, which every
  component takes): each property {\"name\" \"doc\" \"required\" \"set\" \"pane\"}, the pane
  the `:edit` the draft has for it; a text component's text is the first field. `spec`
  is the component as the store lists it (`spec-of`)."
  [{:strs [editors fields]} {:strs [path tag kind text props]} spec]
  (let [k     (path-key path)
        drawn (merge (get fields k) (get editors k))
        field (fn [{:strs [doc required] :as p}]
                (let [n (bare (get p "name"))]
                  (cond-> {"name" n "set" (some? (get props n)) "pane" (get drawn n)}
                    (seq doc) (assoc "doc" doc)
                    required  (assoc "required" true))))
        ps    (filter #(get drawn (bare (get % "name"))) (get spec "props"))
        live  "property text/value"
        words (str/join "\n" text)]
    {"tag" "design-node" "kind" "control"
     "title" (str tag) "of" (str kind) "doc" (str (or (get spec "doc") ""))
     "fields" (into (if (= "text" kind)
                      [{"name" "text" "doc" "One string a line" "set" (boolean (seq text))
                        "pane" {"tag" "edit" "kind" "container" "edits" live "changed" ["design-set-text"] "value" words
                                "children" [{"tag" "field" "kind" "control"
                                             "gadget" (ui/gadget "text-area" :lines 4 :live live :value words)}]}}]
                      [])
                    (map field) (remove #(get % "common") ps))
     "common" (mapv field (filter #(get % "common") ps))}))

(defn problems-pane
  "The working copy's problems (its :problems rows) as a pane, each {\"path\" \"message\"}."
  [rows]
  {"tag" "design-problems" "kind" "control"
   "problems" (vec (for [[path message] rows] {"path" path "message" message}))})

(declare panes)

(def ^:private pane-symbols
  "The symbol each pane's tab is drawn with, as SF Symbols are named."
  {"node" "slider.horizontal.3" "sources" "tablecells" "dig" "scope" "state" "switch.2" "edn" "curlybraces"})

(defn tabs-pane
  "The choice of the pane the properties' side shows (`panes`, the browser's tabs), as
  a gadget: an option-pane whose value is the one shown, each option the symbol it is
  drawn with beside it, choosing one `design-pane`.
  `offered` are the names of those a port shows."
  [shown offered]
  {"tag" "design-tabs" "kind" "control"
   "gadget" (ui/gadget "option-pane" :value (or shown "node")
                       :options (vec (for [[n label] panes :when (some #{n} offered)]
                                       {"value" n "text" label "symbol" (pane-symbols n)}))
                       :value-changed ["design-pane"])})

(defn source-live
  "The live name a field of the Sources pane holds what is typed for an argument of
  design-source-apply under."
  [argument]
  (str "design-source/" argument))

(defn sources-pane
  "The Sources pane as a pane, from its rows (the working copy's :sources) and the name
  of the one shown (none, or one there is not: a new one is written), as the browser's
  `sources-html` draws it: \"doc\" what a source is; \"list\", an outline gadget of the sources, choosing one
  showing it (`design-source`); \"new\", the push-button that begins a new one; \"shown\",
  the name of the one shown; \"fields\", its name (none for one that is shown: a source
  is not renamed), query and inputs, each {\"name\" \"doc\" \"gadget\"}, a field holding
  what is typed under the live name `source-live` gives; \"apply\", the push-button that
  gives what they hold to design-source-apply (Add, for a new one) — each argument read
  under its live name, else as it was drawn (\"value\") — and clears them; \"remove\",
  the one that takes the source shown away."
  [rows shown]
  (let [[cname query inputs :as cur] (first (filter #(= shown (first %)) rows))
        args ["name" "query" "inputs"]
        drawn {"name" (or cname "") "query" (or query "") "inputs" (or inputs "")}]
    (cond-> {"tag" "design-sources" "kind" "control"
             "doc" "A source is a query that finds what the layout shows; a component names the source it shows."
             "list" (ui/gadget "outline" :rows (vec (for [[n] rows] {"id" n "title" n "symbol" "tablecells"}))
                               :value (when cur cname) :value-changed ["design-source"])
             "new" (ui/gadget "push-button" :label "New Source" :activate ["design-source" ""])
             "fields" (into (if cur
                              []
                              [{"name" "name" "doc" "What the layout calls it"
                                "gadget" (ui/gadget "text-field" :live (source-live "name") :value "" :placeholder "works")}])
                            [{"name" "query" "doc" "Datalog"
                              "gadget" (ui/gadget "text-area" :live (source-live "query") :value (drawn "query") :lines 7 :code true
                                                  :placeholder "[:find ?w ?year :where [?w :work/year ?year]]")}
                             {"name" "inputs"
                              "doc" "For its :in — e.g. [[:state :author]]; the source waits until each slot holds something, unless the input is [:optional [:state :venue]], which gives the query nil while the slot is empty"
                              "gadget" (ui/gadget "text-field" :live (source-live "inputs") :value (drawn "inputs") :code true)}])
             "apply" (ui/gadget "push-button" :label (if cur "Apply" "Add") :activate ["design-source-apply"]
                                :accept (vec (for [a args] {"arg" a "live" (source-live a) "value" (drawn a)}))
                                :clears (mapv source-live args))}
      cur (assoc "shown" cname
                 "remove" (ui/gadget "push-button" :label "Remove" :activate ["design-source-remove"])))))

(defn state-pane
  "The State pane as a pane, as the browser's `state-html` draws it: \"doc\" what a slot
  is; \"slots\", each
  {\"slot\" its name, \"value\" a field for what it starts with (`design-slot-value`),
  \"type\" a menu of what it holds (`design-slot-type`; the :types rows' names, marked
  plain values) — or, for a view's own object, whose type is fixed, \"holds\" its type —
  \"remove\" the push-button that takes it away, and where it is drawn on another object
  than the one it keeps, \"given\" {\"object\" that one, \"keep\" the push-button that keeps
  it (`design-slot-example`)}}; \"add\", a field for a new slot's name and the button
  that adds it; \"keys\", the parts of the interaction, each {\"key\" \"doc\" \"hint\" and a
  text-area of its EDN whose new text is `design-key`'s}."
  [slots keys types]
  (let [new-slot "design-slot/new"]
    {"tag" "design-state" "kind" "control"
     "doc" (str "A slot remembers a choice — which composer was clicked. What is written is what the screen "
                "starts with: empty for nothing chosen, or an object's id (as its address has it) to start with that one.")
     "slots" (vec (for [[s value held fixed on] slots
                        :let [held (not-empty held)]]
                    (cond-> {"slot" s
                             "value" (ui/gadget "text-field" :value value :code true
                                                :placeholder "starts empty — or an object's id, or a value"
                                                :value-changed ["design-slot-value" s])
                             "remove" (ui/gadget "push-button" :label "Remove" :activate ["design-slot-remove" s])}
                      fixed       (assoc "holds" (or held ""))
                      (not fixed) (assoc "type" (ui/gadget "option-pane" :value (str "=" (or held ""))
                                                           :options (vec (concat [{"value" "=" "text" "holds anything"}]
                                                                                 (for [t types] {"value" (str "=" t) "text" t})
                                                                                 (when (and held (str/starts-with? held "[") (not (some #{held} types)))
                                                                                   [{"value" (str "=" held) "text" (str "a path of " (subs held 1 (dec (count held))))}])))
                                                           :value-changed ["design-slot-type" s]))
                      (and on (not= (pr-str on) value))
                      (assoc "given" {"object" on
                                      "keep" (ui/gadget "push-button" :label "Keep It" :activate ["design-slot-example" s])}))))
     "add" {"field" (ui/gadget "text-field" :live new-slot :value "" :placeholder "a new slot's name")
            "button" (ui/gadget "push-button" :label "Add" :activate ["design-slot-add"]
                                :accept [{"arg" "slot" "live" new-slot "value" ""}] :clears [new-slot])}
     "keys" (vec (for [[k text] keys
                       :let [[what hint] (key-help k)]]
                   {"key" k "doc" what "hint" hint
                    "gadget" (ui/gadget "text-area" :value text :lines (if (= k "types") 2 6) :code true
                                        :value-changed ["design-key" k])}))}))

(defn edn-pane
  "The EDN pane as a pane, from its row (the working copy's :text), as the browser's
  `edn-html` draws it: \"gadget\", a text-area holding the working text, what is typed
  under a live name; \"apply\", the push-button that gives it to design-edn-apply (read
  under that name, else as it was drawn) and clears it. What the text comes to is the
  store's to check: a text that is no document is said, and changes nothing."
  [rows]
  (let [text (str (ffirst rows))
        live "design-edn/document"]
    {"tag" "design-edn" "kind" "control"
     "gadget" (ui/gadget "text-area" :live live :value text :lines 28 :code true)
     "apply" (ui/gadget "push-button" :label "Apply" :activate ["design-edn-apply"]
                        :accept [{"arg" "document" "live" live "value" text}] :clears [live])}))

;; ------------------------------------------------------------- the components
;;
;; What a document needs to be a designer's frame (the framework's own document
;; `designer`, co/fwoar/moldable/app/ui/designer.edn, which the designer draws
;; with the state it holds): the working copy as data and the frame of its parts
;; (:working-copy, providing the relations above — live: the browser's designer
;; publishes them — and the kinds of component), a follower of each relation,
;; drawn by the function above that draws it, here or on a server alike (an
;; element that says what it follows and how it is drawn: data-follows,
;; data-rows, drawn again from the rows by its difference from the last drawing —
;; co.fwoar.moldable.live), and the parts that show what the designer holds: the
;; proposal, the canvas, the tabs, the pane.

(def ^:private relation-docs
  {:outline    "the layout's nodes, each before what it holds: path, tag, a few words of what it is of, whether it is the one selected"
   :components "the components to place: tag, kind, what it is for"
   :problems   "the copy's problems: where each is, what it is"
   :sources    "the copy's sources: name, query and inputs, as written"
   :slots      "the copy's slots: what each starts with, the type it holds, whether that is fixed, the object it is drawn on"
   :keys       "the parts of the interaction edited as EDN: commands, translators, types, each with its text"
   :types      "the presentation types the copy's command table knows"
   :node       "the node selected: path, tag, kind, what its component is for, its text"
   :fields     "the selected node's properties: name, whether every component takes it, whether it is set, its row drawn through :edit"
   :text       "the working text"
   :dug        "what was dug to: where it began, its title and type, the types of what is shown, the steps taken, an error, whether there is anything to show"
   :attributes "what the store says of what was dug to: each attribute, out of it or into it, what it is, how many values, a few of them"})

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

(defn- held "What a slot's handle holds." [slot] (:value slot))

(ui/register! :working-copy
  {:kind :container
   :browser true
   :doc "a designer's working copy of a UI document, as data, and the frame of the parts that follow it (its children). It provides, live — kept current by the designer as the copy changes — :outline, :components, :problems, :sources, :slots, :keys, :types, :node, :fields, :text, :dug and :attributes (co.fwoar.moldable.designing/relations), and :kinds, the kinds of component in the palette's order. Named :designer, it is what the designer publishes (\"designer/outline\" …); the :design-* components follow it. Its slots say whether the designer shows only its prompt, and whether its sides are folded away"
   :props {:prompt-first {:type :slot :doc "the slot that says the designer shows only its prompt and the result (true)"}
           :left         {:type :slot :doc "the slot that says the left side (the outline, the components) is shown: false folds it away"}
           :right        {:type :slot :doc "the slot that says the right side (the panes) is shown: false folds it away"}}
   :provides (assoc (into {} (for [[r cols] columns]
                               [r {:doc (relation-docs r) :columns cols :live true :rows (fn [_ _ _] [])}]))
                    :kinds {:doc "the kinds of component, in the order the palette has them, and whether each is shown opened"
                            :columns ["kind" "open"]
                            :rows (fn [_ _ _] (mapv (fn [k] [k (contains? kinds-open k)]) kinds))})
   :pane (fn [_ {:keys [as]} _] (cond-> {} as (assoc "live" (ui/live-name as :outline))))
   :render (fn [{:keys [draw]} {:keys [as prompt-first left right]} children]
             (str "<div class=\"ud" (when (true? (held prompt-first)) " ud-prompt-first")
                  (when (false? (held left)) " ud-no-left") (when (false? (held right)) " ud-no-right") "\""
                  " data-behaviour=\"working-copy\""
                  (when as (str " data-live=\"" (esc (ui/live-name as :outline)) "\"")) ">"
                  (apply str (map draw children)) "</div>"))})

;; The head line the designer had is the toolbar's (facts#f8d3f2e8): what is designed
;; and how the working copy stands is the toolbar's presentation of the command
;; designer-about, and the request to a model that of design-ask — custom views of
;; commands (co.fwoar.moldable.command-views), drawn from what the designer's mode
;; holds: its frame's state. Where nothing is held (a bar drawn on a server) they
;; are drawn empty, the Ask button disabled.

(defn status-html
  "The toolbar's item for designer-about: what is designed and how the working copy
  stands (`held`: the frame's \"name\", \"status\", \"bad\")."
  [{:strs [command]} {:strs [name status bad]}]
  (str "<span class=\"ui-toolbar-item ud-about\" data-key=\"" (esc command) "\" data-view=\"design-status\" role=\"status\">"
       "<strong class=\"ud-name\">" (esc (or name "")) "</strong>"
       "<span id=\"ud-status\" class=\"mono" (when (true? bad) " ud-bad") "\">" (esc (or status "")) "</span>"
       "</span>"))

(defn ask-html
  "The toolbar's item for design-ask: the box, the model picker, Ask — a form that
  issues design-ask when it is submitted, what was typed its request and the model
  chosen its model (`held`: the frame's \"models\", as the store lists them —
  {\"models\" [{\"id\" \"label\" \"available\"} ...] \"default\" id} — \"can-ask\" and
  \"asking\")."
  [{:strs [command]} {:strs [models asking] can? "can-ask"}]
  (let [{listed "models" default "default"} models]
    (str "<form id=\"ud-ask\" class=\"ui-toolbar-item ud-ask\" data-key=\"" (esc command) "\" data-view=\"design-ask\""
         " data-submit-command=\"" (esc (json/write [command])) "\">"
         "<input id=\"ud-prompt\" autocomplete=\"off\" aria-label=\"Ask a model for a change\""
         " placeholder=\"Ask for a change — “add a timeline of people by birth year” (about the selected component)\" />"
         "<select id=\"ud-model\"" (held-as "model") " aria-label=\"Model\">"
         (apply str (for [{:strs [id label available]} listed :when (not (false? available))]
                      (str "<option value=\"" (esc id) "\"" (when (= id default) " selected") ">"
                           (esc (or label id)) "</option>")))
         "</select><button class=\"ud-primary\""
         (cond (not (true? can?))  " disabled title=\"this session may not ask a model (the 'ask' operation)\""
               (true? asking)      " disabled")
         ">Ask</button></form>")))

(command-views/view! "design-status"
                     {:doc  "what is designed, and how the working copy stands: the designer's name and status"
                      :data (fn [held] (select-keys held ["name" "status" "bad"]))
                      :html status-html})

(command-views/view! "design-ask"
                     {:doc  "a request to a model: the box, the model picker, Ask — submitted, it issues the command"
                      :data (fn [held] (select-keys held ["models" "can-ask" "asking"]))
                      :html ask-html})

(ui/register! :design-proposal
  {:kind :control
   :browser true
   :doc "a designer's proposal: what a model would do to the working copy, as the commands themselves, to accept or discard (design-accept, design-discard); nothing while there is none"
   :props {:proposal {:type :slot :doc "the slot that holds the proposal: {\"commands\" \"model\" \"problems\"}, or nil"}}
   :pane (fn [_ {:keys [proposal]} _] {"proposed" (some? (held proposal))})
   :render (fn [_ {:keys [proposal]} _]
             (if-let [{:strs [commands model problems]} (held proposal)]
               (str "<div id=\"ud-proposal\" class=\"ud-proposal\">"
                    "<div class=\"ud-proposal-head\"><strong>Proposed" (when (seq model) (str " by " (esc model))) "</strong> — "
                    (count commands) " command" (when (not= 1 (count commands)) "s")
                    (when (seq problems) (str ", leaving " (count problems) " problem" (when (> (count problems) 1) "s")))
                    ". The canvas shows the result."
                    "<span class=\"ud-spacer\"></span>"
                    "<button data-accept" (gadget ["design-accept"]) " class=\"ud-primary\">Accept</button>"
                    "<button data-discard" (gadget ["design-discard"]) ">Discard</button></div>"
                    "<ol class=\"ud-commands mono\">"
                    (apply str (for [c commands] (str "<li>" (esc (json/write c)) "</li>")))
                    "</ol></div>")
               "<div id=\"ud-proposal\" class=\"ud-proposal\" hidden></div>"))})

(ui/register! :design-body
  {:kind :container
   :browser true
   :doc "a designer's body: its sides and its canvas, side by side"
   :props {}
   :pane (fn [_ _ _] {})
   :render (fn [{:keys [draw]} _ children]
             (str "<div class=\"ud-body\">" (apply str (map draw children)) "</div>"))})

(ui/register! :design-side
  {:kind :container
   :browser true
   :doc "a side of a designer, which folds away: \"left\" (the outline and the components) or \"right\" (the panes)"
   :props {:side {:type :string :required true :doc "\"left\" or \"right\""}}
   :pane (fn [_ {:keys [side]} _] {"side" (str side)})
   :render (fn [{:keys [draw]} {:keys [side]} children]
             (str "<aside class=\"ud-" (esc side) "\">" (apply str (map draw children)) "</aside>"))})

(ui/register! :design-canvas
  {:kind :control
   :browser true
   :doc "a designer's canvas: where the working copy is drawn — a picture to select and move its nodes in, or, tried, the UI running. What it holds is the designer's drawing"
   :props {:trying   {:type :slot :doc "the slot that says the working copy is being tried (true)"}
           :proposal {:type :slot :doc "the slot that holds a model's proposal, which the canvas shows"}}
   :pane (fn [_ {:keys [trying]} _] {"trying" (true? (held trying))})
   :render (fn [_ {:keys [trying proposal]} _]
             (let [classes (cond-> [] (not (true? (held trying))) (conj "ud-designing") (some? (held proposal)) (conj "ud-proposed"))]
               (str "<section class=\"ud-canvas\"><div id=\"ud-canvas\""
                    (when (seq classes) (str " class=\"" (str/join " " classes) "\"")) "></div></section>")))})

(def panes
  "A designer's panes, in the order its tabs have them: [pane label]."
  [["node" "Component"] ["sources" "Sources"] ["dig" "Dig"] ["state" "State"] ["edn" "EDN"]])

(ui/register! :design-tabs
  {:kind :control
   :browser true
   :doc "a designer's tabs: one for each pane, a gadget that shows it (design-pane), the one shown marked"
   :props {:pane {:type :slot :doc "the slot that holds the pane shown"}}
   :pane (fn [_ {:keys [pane]} _] {"pane" (str (held pane))})
   :render (fn [_ {:keys [pane]} _]
             (str "<div class=\"ud-tabs\">"
                  (apply str (for [[p label] panes]
                               (str "<button data-pane=\"" p "\"" (gadget ["design-pane" p])
                                    (when (= p (held pane)) " class=\"active\"") ">" label "</button>")))
                  "</div>"))})

(defn pane-follows
  "What the pane shown follows, as its element says it ({attribute value}, its
  data-* without the prefix): `shown` the pane, `selected?` whether a node is
  selected, `source` the source shown in Sources, and `live` the live name of
  each relation."
  [shown selected? source live]
  (case shown
    "node"    (if selected?
                {"follows" (live :node) "rows" "design-node" "fields" (live :fields)}
                {"follows" (live :problems) "rows" "design-problems"})
    "sources" {"follows" (live :sources) "rows" "design-sources" "shown" source}
    "dig"     {"follows" (live :dug) "rows" "design-dig" "attributes" (live :attributes) "slots" (live :slots)}
    "state"   {"follows" (live :slots) "rows" "design-state" "keys" (live :keys) "types" (live :types)}
    "edn"     {"follows" (live :text) "rows" "design-edn"}
    {}))

(def ^:private pane-attributes ["follows" "rows" "shown" "keys" "types" "fields" "attributes" "slots"])

(ui/register! :design-pane
  {:kind :control
   :browser true
   :doc "a designer's pane: the one its tabs show, drawn from the relation of a :working-copy that it follows — the node selected (or the problems, where none is), the sources, what was dug, the slots and the interaction, the text. It is the follower of whichever it shows, itself: nothing is put around what it holds"
   :props {:pane     {:type :slot :doc "the slot that holds the pane shown"}
           :selected {:type :slot :doc "the slot that holds the path of the node selected, or nil"}
           :shown    {:type :slot :doc "the slot that holds the source shown in Sources, or nil (or the empty name: none)"}
           :designer {:type :string :required true :doc "the :working-copy's name (its :as), whose relations it follows"}}
   :pane (fn [_ {:keys [pane]} _] {"pane" (str (held pane))})
   :render (fn [_ {:keys [pane selected shown designer]} _]
             ;; (no source is called by the empty name: it is a new one's, none shown)
             (let [what (pane-follows (held pane) (some? (held selected)) (not-empty (held shown))
                                      #(ui/live-name designer %))]
               (str "<div id=\"ud-pane\""
                    (apply str (for [a pane-attributes :let [v (get what a)] :when (some? v)]
                                 (str " data-" a "=\"" (esc (str v)) "\"")))
                    "></div>")))})

(defn- follower!
  "Register a component that follows a relation of the working copy: drawn by
  `draw` ((fn [rows props] html)) from its :source's rows, the kind `kind`.
  With a :title it is headed by it (the node's :id is the hook's)."
  [tag kind doc draw & {:keys [props attrs]}]
  (ui/register! tag
    {:kind :control
     :browser true
     :doc doc
     :main "div"
     :props (merge {:source {:type :source :required true :doc "the relation it follows: a :working-copy's"}
                    :title  {:type :string :doc "a heading over it, as a designer's side has one"}}
                   props)
     :pane (fn [_ {:keys [source title]} _]
             (cond-> {} (:live source) (assoc "follows" (:live source) "rows" kind) title (assoc "title" title)))
     :render (fn [_ {:keys [source title] :as props} _]
               (str (when title (str "<h3>" (esc title) "</h3>"))
                    (follower-html {:live (:live source) :kind kind :attrs (when attrs (attrs props))}
                                   #(draw % props) (ui/rows-of source))))}))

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

(follower! :design-node "design-node"
  "a designer's Component pane of the node selected: what it is, its properties each drawn through :edit, and the gadgets that move, wrap and remove it; given a :working-copy's :node, and its :fields"
  (fn [rows {:keys [fields]}] (node-html (first rows) (ui/rows-of fields)))
  :props {:fields {:type :source :doc "the node's properties: a :working-copy's :fields"}}
  :attrs (fn [{:keys [fields]}] {:fields (:live fields)}))

(follower! :design-dig "design-dig"
  "a designer's Dig pane: what was dug to, what the store says of it, and the way back; given a :working-copy's :dug, its :attributes and its :slots"
  (fn [rows {:keys [attributes slots]}] (dig-html rows (ui/rows-of attributes) (ui/rows-of slots)))
  :props {:attributes {:type :source :doc "what the store says of what was dug to: a :working-copy's :attributes"}
          :slots      {:type :source :doc "the slots, for those that hold where digging began: a :working-copy's :slots"}}
  :attrs (fn [{:keys [attributes slots]}] {:attributes (:live attributes) :slots (:live slots)}))

(follower! :design-edn "design-edn"
  "a designer's EDN pane: the working text to edit whole; given a :working-copy's :text"
  (fn [rows _] (edn-html rows)))
