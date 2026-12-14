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
   :slots      ["slot" "value" "type"]})

(defn- bare [s] (let [s (str s)] (if (str/starts-with? s ":") (subs s 1) s)))

(defn- outline-rows
  "The outline's nodes, each before what it holds: [path tag hint selected]."
  [node selected]
  (when node
    (let [{:strs [path tag props text children]} node
          hint (str (or (get props "title") (get props "source") (get props "slot") (first text) ""))]
      (cons [(path-key path) (str tag) (subs hint 0 (min 40 (count hint))) (= selected path)]
            (mapcat #(outline-rows % selected) children)))))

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
  - :slots — each slot, what it starts with (as written) and the type it holds."
  [draft vocab selected]
  {:outline    (vec (outline-rows (get draft "outline") selected))
   :components (vec (for [{:strs [tag kind doc presents]} vocab :when (not presents)]
                      [(bare tag) (bare kind) (str (or doc ""))]))
   :problems   (vec (for [{:strs [path message]} (get draft "problems")]
                      [(str/join " " path) (str message)]))
   :sources    (vec (for [{:strs [name query inputs]} (get draft "sources")]
                      [(str name) (str query) (str inputs)]))
   :slots      (vec (for [[slot value] (sort-by key (get draft "slots"))]
                      [(str slot) (str value) (str (or (get (get draft "slot-types") slot) ""))]))})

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
