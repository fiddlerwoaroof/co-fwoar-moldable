;; (the drawing half of what was wiki.views)
(ns co.fwoar.moldable.views
  "A Datalog result drawn in one of the framework's views — table, graph,
  timeline, tree — as HTML that reads without JavaScript; a script only hydrates
  it (re-sorting a table, dragging a graph from the positions laid out here).

  The force layout is a deterministic port of d3-force's simulation: the same
  forces and constants, exact pairwise many-body instead of Barnes-Hut, no
  random jiggle.

  What an entity is called, where it lives and what kind of thing it is are the
  application's to say (co.fwoar.moldable.graph's host: :describe, :href,
  :primary-type, :colors). Portable."
  (:require [co.fwoar.moldable.json :as json]
            [clojure.string :as str]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.markdown-presentations :as markdown-presentations]
            [co.fwoar.moldable.routes :as routes]))

(defn href "An object's address, by its ref: the application's (the host's :href)." [ref] ((:href @g/host) ref))

(def max-rows "Table rows rendered (sorting sees all)." 500)
(def max-nodes "Nodes a graph draws." 400)
(def views ["table" "graph" "timeline" "tree"])
(def ^:private width "The SVG coordinate width; the SVG scales to its box." 720)

;; ----------------------------------------------------------------------- html

(defn esc
  "HTML-escape text, as the viewer's escapeHtml does."
  [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;") (str/replace "'" "&#39;")))

(def url-encode
  "A string as one component of an address, as encodeURIComponent writes it but with `:`
  left as it is (co.fwoar.moldable.routes/component; facts#bd34bce8): everything but
  letters, digits, `:` and - _ . ! ~ * ' ( ) escaped."
  routes/component)

(defn- ns-color
  "The colour a graph draws a node of this namespace in: the application's (the
  host's :colors, by the :ns it describes an object with), else a neutral one."
  [ns]
  (get ((:colors @g/host) ) ns "var(--ink-soft)"))

(defn- fmt-num [x]
  (if (and (number? x) (== x (Math/floor (double x))) (< (Math/abs (double x)) 1e15))
    (str (long x))
    (let [c (long (Math/round (* 100.0 (double x))))
          a (Math/abs c)
          q (quot a 100)
          r (rem a 100)]
      (str (when (neg? c) "-") q "." (when (< r 10) "0") r))))

;; ------------------------------------------------------------------- entities

(defn presentation-type
  "The presentation type of a described entity (the interaction model: what
  kind of thing an element stands for, which decides what a gesture on it does):
  its :entity/type where the LLM layer gives one, else `page` for an untyped wiki
  page, else its namespace (source, raw, wp, fact, ann, log, tx), else `entity`.
  Every type is a subtype of `entity`."
  [db {:keys [eid]}]
  (g/primary-type db eid))

(defn- presents
  "The attributes that make an element a presentation of an entity."
  [{:keys [pt also ref]}]
  (str " data-pt=\"" (esc pt) "\""
       ;; its computed types (author, classified, …), which no chain from pt reaches
       (when (seq also) (str " data-pisa=\"" (esc (str/join " " also)) "\""))
       (when ref (str " data-pobj=\"" (esc ref) "\""))))

(defn context
  "What the renderers share for one result: the db, the schema (for attribute
  docs), and a memoized describe."
  [db schema]
  (let [lattice (delay (g/type-lattice db))]
    {:db db :schema schema
     :info (memoize (fn [eid] (let [e  (g/describe db eid)
                                    pt (presentation-type db e)]
                                (assoc e :pt pt
                                       :also (g/extra-types db @lattice eid pt)))))}))

(defn- node-columns
  "Per column: :eid if the query binds it as an entity, :ref if every (sampled)
  value is a node's ref, else nil."
  [{:keys [db]} info rows]
  (let [cols (if info (:columns info) (map (constantly {}) (first rows)))]
    (vec (map-indexed
          (fn [i c]
            (if (:entity c)
              :eid
              (let [vals (take 200 (map #(nth % i nil) rows))]
                (when (and (seq vals) (every? #(and (string? %) (g/entid db %)) vals))
                  :ref))))
          cols))))

(defn- column-word
  "A column's name as a word: ?type is \"type\", (count ?e) is \"count\"."
  [c]
  (let [c (str c)]
    (cond (str/starts-with? c "?") (subs c 1)
          (str/starts-with? c "(") (first (str/split (subs c 1) #"[ )]"))
          :else c)))

(defn column-headings
  "What each column of a query's result is headed, where the view was told
  nothing: its variable's name as a word — but a variable of a letter or two is
  no name, and such a column is headed by what the query says it is: the
  subject of [?t :ticket/status _] is a \"ticket\", the value of
  [_ :recipe/ingredient ?i] an \"ingredient\" (`graph/find-columns`'s :said); a
  column `(field ?v \"verdict\")` is headed by its key.
  The query alone decides, so every side heads it alike."
  [info rows]
  (let [cols (if info (:columns info) (mapv (fn [i] {:name (str "col " (inc i))}) (range (count (first rows)))))]
    (mapv (fn [{:keys [name said field]}]
            (let [word (column-word name)]
              (cond
                ;; (field ?v "verdict") is headed by its key, "verdict"
                field field
                (and said (<= (count word) 2) (str/starts-with? (str name) "?")) said
                :else word)))
          cols)))

(defn- as-eid [{:keys [db]} v kind]
  (case kind
    :eid (when (integer? v) v)
    :ref (g/entid db v)
    nil))

(defn entity-link
  "An entity drawn as a link: a presentation of it, at its address."
  [{:keys [info]} eid]
  (let [{:keys [ref title ns exists] :as e} (info eid)
        title (or title (str "#" eid))]
    (if-not ref
      (str "<span class=\"g-ent mono\" data-eid=\"" eid "\" title=\"entity " eid "\"" (presents e) ">" (esc title) "</span>")
      (str "<a class=\"wl g-ent" (when (false? exists) " missing") "\" data-eid=\"" eid "\" href=\"" (esc (href ref))
           "\" title=\"" (esc ref) "\"" (presents e) "><span class=\"g-ns g-ns-" (esc (or ns "x")) "\">" (esc (or ns ""))
           "</span>" (esc title) "</a>"))))

;; Presentation views (CLIM's views — a textual view, a menu's): one way of drawing
;; any object, whatever its type, which a component asks for by name where it shows
;; objects that way. The object stays a presentation of itself (`p`: {"type"
;; "object" ...}, drawn as markdown-presentations/html-attributes makes one), so
;; what a gesture on it does is the translators' wherever it is drawn
;; (facts#9e3c514b).

(defmulti presentation-html
  "An object drawn in presentation view `view` -> HTML. `p` is its presentation;
  `opts` what the view draws it with, as the view says."
  (fn [view _p _opts] view))

(defmethod presentation-html :link
  ;; the link view: the object as a link to its address, under what it is called —
  ;; as the viewer's sidebar has always drawn its pages. opts: :href, :label, and
  ;; :attributes ([[name value] ...]) a component adds before the presentation's
  [_ p {:keys [href label attributes]}]
  (str "<a href=\"" (esc href) "\""
       (apply str (for [[k v] (concat attributes (markdown-presentations/html-attributes p))
                        :when (some? v)]
                    (str " " k "=\"" (esc v) "\"")))
       ">" (esc label) "</a>"))

(defn title-of
  "What an entity is called."
  [{:keys [info]} eid] (or (:title (info eid)) (str "#" eid)))

;; ---------------------------------------------------------------------- table

(defn- json-value
  "A result value as the browser saw it: keywords spelled \":ns/name\"."
  [x]
  (cond (keyword? x) (str x)
        (map? x) (into {} (for [[k v] x] [(if (keyword? k) (str k) k) (json-value v)]))
        (coll? x) (mapv json-value x)
        :else x))

(defn- cell-html [ctx v kind]
  (let [eid (when kind (as-eid ctx v kind))
        v   (json-value v)]
    (cond
      eid (entity-link ctx eid)
      (nil? v) "<span class=\"g-nil\">nil</span>"
      (coll? v) (str "<pre class=\"g-json\">" (esc (json/write v)) "</pre>")
      (and (string? v) (re-matches #"^:[\w.-]+/[\w*+!?<>=.-]+$" v))
      (str "<code class=\"g-attr\" title=\"" (esc (get-in (:schema ctx) [v ":graph/doc"] "")) "\">" (esc v) "</code>")
      (number? v) (esc (fmt-num v))
      :else (esc v))))

(defn value-presentation
  "Wrap a drawn value that is not an entity as a presentation of `type` (the framework's
  interaction model): the element carries the type and the value itself, and is
  marked a value, so it is never taken for the entity that happens to share its
  name."
  [type v html]
  (str "<span class=\"g-val\" data-pt=\"" (esc (if (keyword? type) (name type) (str type))) "\""
       " data-pobj=\"" (esc (if (keyword? v) (str v) (str v))) "\" data-pvalue=\"1\">" html "</span>"))

(defn- typed-cell
  "A cell; one that holds a plain value in a column given a presentation type is a
  presentation of that type."
  [ctx v kind type]
  (let [html (cell-html ctx v kind)]
    (if (and type (some? v) (not (coll? v)) (not (and kind (as-eid ctx v kind))))
      (value-presentation type v html)
      html)))

(defn- sort-key [ctx v kind]
  (if-let [eid (when kind (as-eid ctx v kind))]
    (str/lower-case (title-of ctx eid))
    v))

(defn- compare-keys [a b]
  (if (and (number? a) (number? b))
    (compare (double a) (double b))
    (compare (str/lower-case (str (json-value a))) (str/lower-case (str (json-value b))))))

(defn- ordered
  "A result's rows in the order a table shows them -> {:col :desc :rows}: by
  column `sort` where it names one of the `width` there are (else the last),
  `desc` where that is said (else: a column of numbers begins with the largest)."
  [ctx kinds width rows sort desc]
  (let [scol  (if (and (integer? sort) (< -1 sort width)) sort (dec width))
        desc? (if (some? desc) (boolean desc) (boolean (and (seq rows) (number? (nth (first rows) scol nil)))))]
    {:col scol :desc desc?
     :rows (sort-by #(sort-key ctx (nth % scol nil) (nth kinds scol nil))
                    (fn [a b] (cond-> (compare-keys a b) desc? -))
                    rows)}))

(defn- table
  "A result as a table: its first `max-rows` rows, sorted. Where there are more,
  a line under it says so and carries how many are shown and how many there are
  (data-shown, data-total), so that a script can ask for the next rows as the
  table is scrolled — `:offset n` draws only those: rows n … n+max-rows, as
  <tr>s to add to the table.

  A caller that draws the table for a component may take over these (the
  graph API passes none of them, so a table it draws is as it always was):
  `:cell` (fn [column ref]) -> the HTML of an entity's cell in place of its
  link, or nil to leave the link; `:value-cell` (fn [column value type]) -> the
  same for a plain value in a column given a presentation type (`types`);
  `:limit`, how many rows are drawn (else
  `max-rows`); and `:order` (fn [m]) -> {:head :more}, told how the table stands
  ({:col the column sorted by, :desc, :shown rows drawn, :total rows}) and
  answering what it draws for it — `:head` (fn [column]) -> attributes for that
  column's heading (already escaped; nil for none), and `:more`, the line under
  a table that has more rows than it shows. With `:order` the headings carry no
  data-col and the line no data-total: nothing asks the graph API to draw the
  table again, since it could not draw the cells.

  `:chosen` (fn [cell]) -> whether a row holds what is chosen from the table (a
  list-detail's detail shows it): asked of each cell, {:ref ref} for an entity,
  {:value v} for a plain value in a column given a presentation type; such a row
  is drawn aria-current=\"true\"."
  [ctx info rows {:keys [sort desc types offset headings cell value-cell limit order chosen]}]
  (let [kinds (node-columns ctx info rows)
        cols  (if info (mapv :name (:columns info)) (mapv #(str "col " (inc %)) (range (count (first rows)))))
        ;; what a column is headed: what the view was told (`headings`), else its
        ;; variable's name as a word — ?type is "type", (count ?e) is "count"
        words (column-headings info rows)
        head  (fn [i _] (or (nth headings i nil) (nth words i nil)))
        {scol :col desc? :desc keyed :rows} (ordered ctx kinds (count cols) rows sort desc)
        offset (when (and (integer? offset) (pos? offset)) offset)
        limit (if (and (integer? limit) (pos? limit)) limit max-rows)
        shown (take limit (drop (or offset 0) keyed))
        ;; an entity's cell as the caller draws it (a view of it), else its link
        ;; (and a plain value's, in a column given a presentation type: a view of that type)
        drawn (fn [i v]
                (let [kind (nth kinds i nil)
                      type (nth types i nil)
                      eid  (when kind (as-eid ctx v kind))]
                  (or (cond
                        eid  (when cell
                               (when-let [ref (:ref ((:info ctx) eid))]
                                 (cell i ref)))
                        (and value-cell type (some? v) (not (coll? v)))
                        (value-cell i (json-value v) type))
                      (typed-cell ctx v kind type))))
        ;; a row that holds what is chosen from the table
        chosen? (fn [r]
                  (and chosen
                       (some (fn [[i v]]
                               (let [kind (nth kinds i nil)
                                     type (nth types i nil)
                                     eid  (when kind (as-eid ctx v kind))]
                                 (cond
                                   eid (when-let [ref (:ref ((:info ctx) eid))] (chosen {:ref ref}))
                                   (and type (some? v) (not (coll? v))) (chosen {:value (json-value v)}))))
                             (map-indexed vector r))))
        body  (apply str (for [r shown]
                           (str "<tr" (when (chosen? r) " aria-current=\"true\"") ">"
                                (apply str (map-indexed (fn [i v] (str "<td>" (drawn i v) "</td>")) r))
                                "</tr>")))
        {:keys [head-attrs more]}
        (when order
          (let [{:keys [head more]} (order {:col scol :desc desc? :shown (count shown) :total (count rows)})]
            {:head-attrs (or head (constantly nil)) :more more}))]
   (if offset
    body
    (str "<table class=\"g-table\"><thead><tr>"
         (apply str (map-indexed (fn [i c]
                                   (str "<th" (if order (head-attrs i) (str " data-col=\"" i "\""))
                                        " class=\"" (when (= i scol) (if desc? "desc" "asc")) "\""
                                        " title=\"" (esc c) "\">" (esc (head i c)) "</th>"))
                                 cols))
         "</tr></thead><tbody>"
         body
         "</tbody></table>"
         (cond
           order more
           (> (count rows) max-rows)
           (str "<p class=\"g-more mono\" data-shown=\"" max-rows "\" data-total=\"" (count rows) "\">showing "
                max-rows " of " (count rows) " rows</p>"))))))

;; ------------------------------------------------------------------- timeline

(defn- year-fmt [y] (if (neg? y) (str (- (long y)) " BC") (str (long y))))

(def ^:private timeline-needs
  "A timeline needs an entity column and a numeric (year) column — e.g. [:find ?p ?born ?died …].")

(defn- timeline-plan
  "Rows as a timeline -> {:items [{:eid :start :end} ...] (by start, then end) :lo :hi
  :mn :mx :ticks [year ...]}, or {:problem text} where the rows cannot be one."
  [ctx info rows]
  (let [kinds (node-columns ctx info rows)
        ic    (or (first (keep-indexed (fn [i k] (when k i)) kinds)) -1)
        nums  (filterv (fn [i] (and (not= i ic) (some #(number? (nth % i nil)) rows)))
                       (range (count (first rows))))]
    (if (or (neg? ic) (empty? nums))
      {:problem timeline-needs}
      (let [[sc ec] nums
            items (->> rows
                       (keep (fn [r]
                               (let [start (when (number? (nth r sc)) (nth r sc))
                                     end   (if (and ec (number? (nth r ec))) (nth r ec) start)
                                     eid   (as-eid ctx (nth r ic) (nth kinds ic))]
                                 (when (and start eid) {:eid eid :start start :end end}))))
                       (sort-by (juxt :start :end)))]
        (if (empty? items)
          {:problem "No rows with a year."}
          (let [mn   (apply min (map :start items))
                mx   (apply max (map :end items))
                pad  (max 5 (Math/round (* (- mx mn) 0.04)))
                lo   (- mn pad) hi (+ mx pad)
                step (or (first (filter #(<= (/ (- hi lo) %) 10) [1 5 10 25 50 100 250 500])) 1000)]
            {:items items :mn mn :mx mx :lo lo :hi hi
             :ticks (vec (range (* (Math/ceil (/ lo (double step))) step) (inc hi) step))}))))))

(defn- span-text [start end] (if (not= end start) (str (year-fmt start) "–" (year-fmt end)) (year-fmt start)))

(defn- timeline [ctx info rows]
  (let [{:keys [problem items mn mx lo hi ticks]} (timeline-plan ctx info rows)]
    (cond
      (= problem timeline-needs)
      ["<p class=\"g-empty\">A timeline needs an entity column and a numeric (year) column — e.g. <code>[:find ?p ?born ?died …]</code>.</p>" ""]
      problem [(str "<p class=\"g-empty\">" (esc problem) "</p>") ""]
      :else
          (let [W     width
                label (min 240 (* W 0.34))
                row   22
                H     (+ 30 (* (count items) row))
                x     (fn [y] (+ label (* (/ (- y lo) (double (if (zero? (- hi lo)) 1 (- hi lo)))) (- W label 12))))]
            [(str "<svg class=\"g-timeline\" viewBox=\"0 0 " W " " H "\" width=\"100%\" height=\"" H "\" role=\"img\" aria-label=\"timeline\">"
                  (apply str (for [t ticks]
                               (str "<line class=\"tl-grid\" x1=\"" (fmt-num (x t)) "\" x2=\"" (fmt-num (x t)) "\" y1=\"18\" y2=\"" H "\"/>"
                                    "<text class=\"tl-tick\" x=\"" (fmt-num (x t)) "\" y=\"12\">" (year-fmt t) "</text>")))
                  (apply str (map-indexed
                              (fn [i {:keys [eid start end]}]
                                (let [{:keys [ref] :as e} ((:info ctx) eid)
                                      title (title-of ctx eid)
                                      y  (+ 26 (* i row))
                                      x0 (x start)
                                      x1 (max (x end) (+ x0 3))
                                      span (span-text start end)
                                      lbl (if (> (count title) 34) (str (subs title 0 32) "…") title)]
                                  (str "<a data-eid=\"" eid "\" href=\"" (if ref (esc (href ref)) "#") "\"" (presents e) "><title>" (esc title) " · " span "</title>"
                                       "<text class=\"tl-label\" x=\"" (fmt-num (- label 8)) "\" y=\"" (+ y 11) "\">" (esc lbl) "</text>"
                                       "<rect class=\"tl-bar" (when (= end start) " tl-point") "\" x=\"" (fmt-num x0) "\" y=\"" (+ y 2)
                                       "\" width=\"" (fmt-num (- x1 x0)) "\" height=\"12\" rx=\"2\"/></a>")))
                              items))
                  "</svg>")
             (str " · " (count items) " on the timeline, " (year-fmt mn) "–" (year-fmt mx))]))))

;; ----------------------------------------------------------------------- tree

(defn- tree [ctx info rows]
  (let [kinds (node-columns ctx info rows)
        cols  (vec (keep-indexed (fn [i k] (when k i)) kinds))]
    (if (< (count cols) 2)
      ["<p class=\"g-empty\">A tree needs two node columns: child then parent (e.g. <code>[:find ?narrow ?broad :where [?narrow :rel/broader ?broad]]</code>).</p>" ""]
      (let [[cc pc] cols
            pairs (keep (fn [r] (let [c (as-eid ctx (nth r cc) (nth kinds cc))
                                      p (as-eid ctx (nth r pc) (nth kinds pc))]
                                  (when (and c p) [c p])))
                        rows)
            kids  (reduce (fn [m [c p]] (update m p (fnil conj #{}) c)) {} pairs)
            child? (set (map first pairs))
            by-title (fn [es] (sort-by #(str/lower-case (title-of ctx %)) es))
            roots (by-title (remove child? (keys kids)))
            seen  (volatile! #{})
            li    (fn li [e depth]
                    (if (or (@seen e) (> depth 12))
                      (str "<li>" (entity-link ctx e) " <span class=\"g-nil\">(cycle)</span></li>")
                      (do (vswap! seen conj e)
                          (let [ch (by-title (get kids e))]
                            (str "<li>" (entity-link ctx e)
                                 (when (seq ch) (str "<ul>" (apply str (map #(li % (inc depth)) ch)) "</ul>"))
                                 "</li>")))))]
        [(str "<ul class=\"g-tree\">" (apply str (map #(li % 0) roots)) "</ul>")
         (str " · " (count roots) " root" (when (not= 1 (count roots)) "s") ", " (count child?) " child node(s)")]))))

;; ---------------------------------------------------------------------- graph

(defn- rows->graph
  "Node-valued columns become nodes. Two or more: each row is an edge from the
  first node column to the second, labelled by the first string column between or
  after them. One: the nodes plus the links among them (the host's :link-attr)."
  [ctx info rows]
  (let [kinds (node-columns ctx info rows)
        ncols (vec (keep-indexed (fn [i k] (when k i)) kinds))
        order (volatile! [])
        add!  (fn [eid] (when (and eid (not (some #{eid} @order)) (< (count @order) (inc max-nodes)))
                          (vswap! order conj eid))
                eid)
        edges
        (cond
          (>= (count ncols) 2)
          (let [[a b] ncols
                lc (first (keep-indexed (fn [i k] (when (and (nil? k) (not= i a) (not= i b)
                                                             (some #(string? (nth % i nil)) rows))
                                                    i))
                                        kinds))]
            (vec (keep (fn [r]
                         (when (<= (count @order) max-nodes)
                           (let [s (add! (as-eid ctx (nth r a) (nth kinds a)))
                                 t (add! (as-eid ctx (nth r b) (nth kinds b)))]
                             (when (and s t (not= s t))
                               {:s s :t t :label (if lc (str (json-value (nth r lc))) "")}))))
                       rows)))
          (= 1 (count ncols))
          (let [c (first ncols)]
            (doseq [r (take max-nodes rows)] (add! (as-eid ctx (nth r c) (nth kinds c))))
            (let [ids @order]
              (vec (for [[s t] (when-let [link (:link-attr @g/host)]
                                  (d/q '[:find ?s ?t :in $ ?link [?s ...] [?t ...] :where [?s ?link ?t]]
                                       (:db ctx) link ids ids))]
                     {:s s :t t :label ""}))))
          :else [])
        ids   (set @order)
        edges (filterv #(and (ids (:s %)) (ids (:t %))) edges)
        deg   (frequencies (mapcat (juxt :s :t) edges))]
    {:nodes (mapv (fn [eid] (assoc ((:info ctx) eid) :id eid :deg (get deg eid 0))) @order)
     :edges edges}))

(defn- radius [n] (+ 4 (min 10 (* (Math/sqrt (:deg n)) 1.6))))

(defn layout
  "Positions for `nodes` (each with :deg) and `edges` ({:s :t} by node index), as
  d3-force would settle them: link (distance, strength 0.4), many-body, center,
  x/y pull and collide forces, alpha decaying from 1 to 0.001 over ~300 ticks.
  -> [[x y] ...]."
  [n-count edges {:keys [w h distance radii charge]}]
  (let [n     n-count
        xs    (double-array n) ys (double-array n)
        vx    (double-array n) vy (double-array n)
        _     (loop [i 0 cx 1.0 sy 0.0] ; d3's phyllotaxis start, by rotation so JVM and JS agree to the last bit
                (when (< i n)
                  (let [r (* 10.0 (Math/sqrt (+ 0.5 i)))]
                    (aset xs i (* r cx)) (aset ys i (* r sy))
                    (recur (inc i)
                           (- (* cx -0.7373688780783198) (* sy 0.6754902942615237))
                           (+ (* sy -0.7373688780783198) (* cx 0.6754902942615237))))))
        cnt   (let [c (int-array n)]
                (doseq [{:keys [s t]} edges] (aset c s (inc (aget c s))) (aset c t (inc (aget c t))))
                c)
        decay 0.02276277904418933 ; 1 - 0.001^(1/300)
        cx (/ w 2.0) cy (/ h 2.0)
        jig   1e-6]
    (loop [alpha 1.0]
      (when (>= alpha 0.001)
        (let [alpha (+ alpha (* (- 0 alpha) decay))]
          ;; link
          (doseq [{:keys [s t]} edges]
            (let [dx (- (+ (aget xs t) (aget vx t)) (+ (aget xs s) (aget vx s)))
                  dy (- (+ (aget ys t) (aget vy t)) (+ (aget ys s) (aget vy s)))
                  dx (if (zero? dx) jig dx) dy (if (zero? dy) jig dy)
                  l  (Math/sqrt (+ (* dx dx) (* dy dy)))
                  k  (* (/ (- l distance) l) alpha 0.4) ; d3-force's .strength(0.4)
                  fx (* dx k) fy (* dy k)
                  b  (/ (double (aget cnt s)) (+ (aget cnt s) (aget cnt t)))]
              (aset vx t (- (aget vx t) (* fx b))) (aset vy t (- (aget vy t) (* fy b)))
              (aset vx s (+ (aget vx s) (* fx (- 1 b)))) (aset vy s (+ (aget vy s) (* fy (- 1 b))))))
          ;; many-body (exact)
          (dotimes [i n]
            (dotimes [j n]
              (when (not= i j)
                (let [dx (- (aget xs j) (aget xs i)) dy (- (aget ys j) (aget ys i))
                      dx (if (zero? dx) jig dx)
                      l  (+ (* dx dx) (* dy dy))
                      l  (if (< l 1) (Math/sqrt l) l)
                      k  (/ (* charge alpha) l)]
                  (aset vx i (+ (aget vx i) (* dx k))) (aset vy i (+ (aget vy i) (* dy k)))))))
          ;; center
          (when (pos? n)
            (let [mx (- (/ (areduce xs i s 0.0 (+ s (aget xs i))) n) cx)
                  my (- (/ (areduce ys i s 0.0 (+ s (aget ys i))) n) cy)]
              (dotimes [i n] (aset xs i (- (aget xs i) mx)) (aset ys i (- (aget ys i) my)))))
          ;; x / y
          (dotimes [i n]
            (aset vx i (+ (aget vx i) (* (- cx (aget xs i)) 0.04 alpha)))
            (aset vy i (+ (aget vy i) (* (- cy (aget ys i)) 0.06 alpha))))
          ;; collide
          (dotimes [i n]
            (let [ri (+ (nth radii i) 2) xi (+ (aget xs i) (aget vx i)) yi (+ (aget ys i) (aget vy i))]
              (doseq [j (range (inc i) n)]
                (let [rj (+ (nth radii j) 2) r (+ ri rj)
                      dx (- xi (+ (aget xs j) (aget vx j))) dy (- yi (+ (aget ys j) (aget vy j)))
                      dx (if (zero? dx) jig dx)
                      l  (+ (* dx dx) (* dy dy))]
                  (when (< l (* r r))
                    (let [l (Math/sqrt l) k (/ (- r l) l)
                          fx (* dx k) fy (* dy k)
                          w  (/ (* rj rj) (+ (* ri ri) (* rj rj)))]
                      (aset vx i (+ (aget vx i) (* fx w))) (aset vy i (+ (aget vy i) (* fy w)))
                      (aset vx j (- (aget vx j) (* fx (- 1 w)))) (aset vy j (- (aget vy j) (* fy (- 1 w))))))))))
          ;; velocity
          (dotimes [i n]
            (aset vx i (* (aget vx i) 0.6)) (aset vy i (* (aget vy i) 0.6))
            (aset xs i (+ (aget xs i) (aget vx i))) (aset ys i (+ (aget ys i) (aget vy i))))
          (recur alpha))))
    (mapv (fn [i] [(aget xs i) (aget ys i)]) (range n))))

(defn- graph-plan
  "A graph laid out -> {:W :H :edges (by node index) :radii :pos [[x y] ...] :label?}."
  [{:keys [nodes edges]} {:keys [height focus labels distance]}]
  (let [W     width
        H     (or height (max 420 (min 720 (+ 160 (* (count nodes) 6)))))
        idx   (into {} (map-indexed (fn [i n] [(:id n) i]) nodes))
        ie    (mapv (fn [e] (assoc e :s (idx (:s e)) :t (idx (:t e)))) edges)
        radii (mapv radius nodes)
        pos   (layout (count nodes) ie {:w W :h H :distance (or distance 70) :radii radii
                                        :charge (if (> (count nodes) 150) -60 -160)})
        hub   (if (<= (count nodes) 120) 0 (inc (or (nth (sort > (map :deg nodes)) 40 nil) 0)))]
    {:W W :H H :edges ie :radii radii :pos pos
     :label? (fn [n] (or (= focus (:id n)) (and (if (some? labels) labels true) (>= (:deg n) hub))))}))

(def ^:private graph-needs
  "No node-valued columns to draw — return entities (e.g. ?e from [?e :node/ref]) or node refs.")

(defn- force-graph [{:keys [nodes edges] :as g} {:keys [focus distance] :as opts}]
  (if (empty? nodes)
    ["<p class=\"g-empty\">No node-valued columns to draw — return entities (e.g. <code>?e</code> from <code>[?e :node/ref]</code>) or node refs.</p>" ""]
    (let [{:keys [W H radii pos label?] ie :edges} (graph-plan g opts)]
      [(str "<svg class=\"g-svg\" viewBox=\"0 0 " W " " H "\" height=\"" H "\" data-w=\"" W "\" data-h=\"" H "\""
            " data-distance=\"" (or distance 70) "\">"
            "<defs><marker id=\"g-arrow\" viewBox=\"0 -4 8 8\" refX=\"8\" refY=\"0\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto\"><path d=\"M0,-4L8,0L0,4\" fill=\"var(--ink-faint)\"/></marker></defs>"
            "<g>"
            (apply str (for [{:keys [s t label]} ie
                             :let [[x1 y1] (pos s) [x2 y2] (pos t)
                                   dx (- x2 x1) dy (- y2 y1)
                                   len (let [l (Math/sqrt (+ (* dx dx) (* dy dy)))] (if (zero? l) 1 l))
                                   r (+ (radii t) 1)]]
                         (str "<line class=\"g-link\" marker-end=\"url(#g-arrow)\" data-s=\"" s "\" data-t=\"" t "\""
                              " x1=\"" (fmt-num x1) "\" y1=\"" (fmt-num y1) "\" x2=\"" (fmt-num (- x2 (* (/ dx len) r))) "\" y2=\"" (fmt-num (- y2 (* (/ dy len) r))) "\">"
                              (when (seq label) (str "<title>" (esc label) "</title>")) "</line>")))
            (apply str (map-indexed
                        (fn [i {:keys [id ref title ns exists] :as n}]
                          (let [[x y] (pos i) title (or title (str "#" id))]
                            (str "<g class=\"g-node" (when (false? exists) " missing") (when (= focus id) " focus") "\""
                                 " data-eid=\"" id "\"" (presents n) " data-r=\"" (fmt-num (radii i)) "\" transform=\"translate(" (fmt-num x) "," (fmt-num y) ")\">"
                                 (if ref (str "<a href=\"" (esc (href ref)) "\">") "")
                                 "<title>" (esc title) (when (and ref (not= ref title)) (str "  ·  " (esc ref))) "</title>"
                                 "<circle r=\"" (fmt-num (radii i)) "\" fill=\"" (ns-color ns) "\"/>"
                                 (when (label? n)
                                   (str "<text x=\"" (fmt-num (+ (radii i) 3)) "\" y=\"4\">"
                                        (esc (if (> (count title) 38) (str (subs title 0 36) "…") title)) "</text>"))
                                 (if ref "</a>" "")
                                 "</g>")))
                        nodes))
            "</g></svg><div class=\"g-tip mono\" hidden></div>")
       (str " · " (count nodes) " nodes, " (count edges) " edges")])))

;; --------------------------------------------------------------------- render

(defn present
  "An entity (an id, or a node's ref) drawn as a presentation: the link a table
  cell would hold. nil if there is no such entity."
  [{:keys [db schema]} x]
  (when-let [eid (if (integer? x) x (g/entid db x))]
    (entity-link (context db schema) eid)))

(defn first-column
  "Run a query once and read its first column -> {:values [v ...] :entities
  [{:eid :ref :title :pt} ...] :strings [text ...]}:
  - `:values`: distinct non-nil scalar values in column 0, in order;
  - `:entities`: distinct entities in column 0 (bound as entity ids or node refs);
  - `:strings`: distinct strings for text components — an entity bound by id
    (`:eid`) as its title (or ref), any other value (including a ref string asked
    for explicitly) as itself."
  [{:keys [db schema]} src inputs]
  (let [{:keys [info rows]} (g/execute db src (or inputs []))
        ctx    (context db schema)
        kind   (first (node-columns ctx info rows))
        vals   (vec (distinct (remove #(or (nil? %) (coll? %)) (map first rows))))
        ents   (vec (distinct (for [r rows
                                    :let [eid (when kind (as-eid ctx (first r) kind))]
                                    :when eid]
                                (select-keys ((:info ctx) eid) [:eid :ref :title :pt]))))
        by-eid (when (= :eid kind)
                 (into {} (for [{:keys [eid ref title]} ents :when eid] [eid (or title ref)])))]
    {:values   vals
     :entities ents
     :strings  (vec (distinct (for [v vals] (str (if (and by-eid (integer? v)) (get by-eid v v) v)))))}))

(defn entities
  "The entities in a result's first column, in order, each once -> [{:eid :ref
  :title :pt} ...] (for components that offer a choice among them)."
  [snapshot src inputs]
  (:entities (first-column snapshot src inputs)))

(defn cells
  "A query's result as HTML cells -> {:columns [name ...] :rows [[html ...] ...]},
  entities drawn as links like a table's (for components that lay a result out
  themselves: the framework's list and stat). `types` gives a presentation type per
  column (nil for none): a plain value in such a column is drawn as a presentation
  of that type. Throws on a bad query."
  ([snapshot src inputs] (cells snapshot src inputs nil))
  ([{:keys [db schema]} src inputs types]
   (let [{:keys [info rows]} (g/execute db src (or inputs []))
         ctx   (context db schema)
         kinds (node-columns ctx info rows)]
     {:columns (if info (mapv :name (:columns info)) [])
      :rows    (mapv (fn [r] (vec (map-indexed (fn [i v] (typed-cell ctx v (nth kinds i nil) (nth types i nil))) r))) rows)})))

(defn records
  "A query's result as plain data -> {:columns [name ...] :rows [[value ...] ...]},
  an entity as {:eid :ref :title :pt} (for components that lay a result out
  themselves and need more of a row than its drawn cells)."
  [{:keys [db schema]} src inputs]
  (let [{:keys [info rows]} (g/execute db src (or inputs []))
        ctx   (context db schema)
        kinds (node-columns ctx info rows)
        ;; (not the context's info: an entity's computed types are not asked for
        ;; here, and finding them for every row of a long result is most of its cost)
        brief (memoize (fn [eid] (let [e (g/describe db eid)]
                                   (assoc (select-keys e [:eid :ref :title]) :pt (presentation-type db e)))))]
    {:columns (if info (mapv :name (:columns info)) [])
     :rows    (mapv (fn [r]
                      (vec (map-indexed
                            (fn [i v]
                              (if-let [eid (when-let [kind (nth kinds i nil)] (as-eid ctx v kind))]
                                (brief eid)
                                (json-value v)))
                            r)))
                    rows)}))

(defn row-options
  "What a field or a menu offers, from a result's rows as `records` gives them
  -> [{\"value\" \"text\"} ...]: the first column is the value (an entity gives
  its ref), the second what it is called (an entity's title where there is none).
  In the order of what they are called: found as they are read."
  [rows]
  (vec (sort-by (juxt #(str/lower-case (get % "text")) #(get % "value"))
                (for [[v shown] rows
                      :let [value (if (map? v) (:ref v) v)]
                      :when (some? value)]
                  {"value" (str value)
                   "text"  (str (cond (some? shown) (if (map? shown) (or (:title shown) (:ref shown)) shown)
                                      (map? v)      (or (:title v) (:ref v))
                                      :else         v))}))))

(defn options
  "What a query's result offers a field that completes to it (`row-options` of
  its `records`) — none where the query cannot run."
  [snapshot src inputs]
  (row-options (try (:rows (records snapshot src inputs))
                    (catch #?(:clj Exception :cljs :default) _ nil))))

(defn- entity-presentation
  "An entity as a port draws and points at it: the presentation the browser's
  command loop knows (\"object\" \"type\" \"eid\", \"also\" its computed types), with
  the title to show and \"missing\" where its page does not exist."
  [{:keys [info]} eid]
  (let [{:keys [ref title ns exists pt also]} (info eid)]
    (cond-> {"eid" eid "type" pt "title" (or title (str "#" eid))}
      ref            (assoc "object" ref)
      ns             (assoc "ns" ns)
      (seq also)     (assoc "also" (vec also))
      (false? exists) (assoc "missing" true))))

(defn presentation
  "An entity (an id, or a node's ref) as data for a port (see `entity-presentation`);
  nil if there is no such entity. The data `present` draws as HTML."
  [{:keys [db schema]} x]
  (when-let [eid (if (integer? x) x (g/entid db x))]
    (entity-presentation (context db schema) eid)))

(defn presentation-in
  "An entity's presentation (see `presentation`) in a `context` already made: what
  the context has found of the entity (for its title, say) is not found again."
  [ctx eid]
  (entity-presentation ctx eid))

(defn data-cells
  "A query's result as data for a port -> {:columns [name ...] :rows [[cell ...] ...]},
  in the order `cells` draws it. A cell is an entity's presentation (see
  `presentation`); a plain value in a column given a presentation type (`types`)
  is {\"object\" (the value as text) \"type\" \"value\" true \"text\" (the value)};
  any other value is itself, as JSON would carry it. Throws on a bad query.

  With `order` ({:sort column :desc :limit rows}, each as `render` takes it for a
  table) the rows are those a table so sorted shows, in its order — the first
  :limit of them where one is given — and the answer says how it stands:
  :order {:col :desc :shown :total}."
  ([snapshot src inputs] (data-cells snapshot src inputs nil))
  ([snapshot src inputs types] (data-cells snapshot src inputs types nil))
  ([{:keys [db schema]} src inputs types order]
   (let [{:keys [info rows]} (g/execute db src (or inputs []))
         ctx   (context db schema)
         kinds (node-columns ctx info rows)
         cols  (if info (mapv :name (:columns info)) [])
         total (count rows)
         stands (when order
                  (let [{:keys [limit]} order
                        {:keys [col desc] sorted :rows} (ordered ctx kinds (count cols) rows (:sort order) (:desc order))
                        shown (if (and (integer? limit) (pos? limit)) (take limit sorted) sorted)]
                    {:col col :desc desc :rows (vec shown)}))
         rows  (if stands (:rows stands) rows)]
     (cond->
     {:columns cols
      :headings (column-headings info rows)
      :rows    (mapv (fn [r]
                       (vec (map-indexed
                             (fn [i v]
                               (let [kind (nth kinds i nil)
                                     type (nth types i nil)
                                     eid  (when kind (as-eid ctx v kind))
                                     v'   (json-value v)]
                                 (cond
                                   eid (entity-presentation ctx eid)
                                   (and type (some? v') (not (coll? v')))
                                   {"object" (str v') "type" (if (keyword? type) (name type) (str type))
                                    "value" true "text" v'}
                                   :else v')))
                             r)))
                     rows)}
       stands (assoc :order {:col (:col stands) :desc (:desc stands) :shown (count rows) :total total})))))

(defn- round2 [x] (/ (Math/round (* 100.0 (double x))) 100.0))

(defn view-data
  "A query's result in `view` (\"graph\" or \"timeline\") as data a port draws -> for a
  graph {\"width\" \"height\" \"nodes\" [{\"item\" (its presentation) \"x\" \"y\" \"r\"
  \"color\" (the application's, as CSS gives it) \"label\" (whether its name is shown)
  \"degree\"} ...] \"edges\" [{\"s\" \"t\" (node indexes) \"label\"} ...]}, laid out as the
  browser's is; for a timeline {\"items\" [{\"item\" \"start\" \"end\" \"span\"} ...] (by
  start) \"ticks\" [{\"year\" \"text\"} ...] \"lo\" \"hi\"}; either {\"problem\" text} where the
  rows cannot be drawn so. `opts` as for `render`. Throws on a bad query."
  [{:keys [db schema]} src inputs view opts]
  (let [{:keys [info rows]} (g/execute db src (or inputs []))
        ctx (context db schema)]
    (case (when (seq rows) view)
      ;; no rows: nothing to draw, as the browser's "no results" says
      nil (if (= view "graph") {"nodes" [] "edges" []} {"items" []})
      "graph"
      (let [{:keys [nodes] :as gr} (rows->graph ctx info rows)]
        (if (empty? nodes)
          {"problem" graph-needs}
          (let [{:keys [W H radii pos label? edges]} (graph-plan gr opts)]
            {"width" W "height" H
             "nodes" (vec (map-indexed
                           (fn [i {:keys [id ns deg] :as n}]
                             (let [[x y] (pos i)]
                               {"item" (entity-presentation ctx id) "x" (round2 x) "y" (round2 y)
                                "r" (round2 (radii i)) "color" (ns-color ns) "label" (boolean (label? n))
                                "degree" deg}))
                           nodes))
             "edges" (mapv (fn [{:keys [s t label]}] {"s" s "t" t "label" (str label)}) edges)})))
      "timeline"
      (let [{:keys [problem items lo hi ticks]} (timeline-plan ctx info rows)]
        (if problem
          {"problem" problem}
          {"lo" lo "hi" hi
           "ticks" (mapv (fn [t] {"year" t "text" (year-fmt t)}) ticks)
           "items" (mapv (fn [{:keys [eid start end]}]
                           {"item" (entity-presentation ctx eid) "start" start "end" end "span" (span-text start end)})
                         items)})))))

(defn first-values
  "The plain values in a result's first column, in order, each once (for
  components that offer a choice among values that are not entities)."
  [snapshot src inputs]
  (:values (first-column snapshot src inputs)))

(defn render
  "A query's result in `view` -> {:html :status :rows}. `opts`: :sort (column),
  :desc and :types (a presentation type per column, for plain values) for a table, :height :focus (an entity id) :labels :distance for a
  graph. Throws on a bad query (the caller reports it)."
  [{:keys [db schema]} src inputs view opts]
  (let [{:keys [info rows]} (g/execute db src (or inputs []))
        ctx  (context db schema)
        view (if (some #{view} views) view "table")
        [html status] (case view
                        "graph"    (force-graph (rows->graph ctx info rows) opts)
                        "timeline" (timeline ctx info rows)
                        "tree"     (tree ctx info rows)
                        [(table ctx info rows opts) ""])]
    {:html html :status status :rows (count rows)}))

(defn query-view
  "The view a block's fence names (```datalog graph, ```tree, ...), else table."
  [lang]
  (or (some #(when (re-find (re-pattern (str "\\b" % "\\b")) (or lang "")) %) views) "table"))

(defn page-inputs
  "A block whose :in clause is exactly `$ ?page` runs against the current page."
  [src page-ref]
  (let [ins (g/query-inputs src)]
    (if (and (= ins ["$" "?page"]) page-ref) [page-ref] [])))

(defn explorer-href
  "Where a query is explored — written out, to change and run again: the
  application's (the host's :explorer-href, (fn [src inputs view])), else an
  explorer at /graph whose state is the :query component's: the query (q), what
  it is given (in, one vector, a plain value: \"=[...]\") and its view."
  [src inputs view]
  (if-let [f (:explorer-href @g/host)]
    (f src inputs view)
    (str "/graph?q=" (url-encode src)
         (when (seq inputs) (str "&in=" (url-encode (str "=" (g/print-form (vec inputs))))))
         (when (not= view "table") (str "&view=" view)))))

(defn block
  "A whole ```datalog block, rendered: the figure a datalog block is drawn as and
  filled, marked data-ssr so the viewer adopts it instead of querying again.
  `snapshot` nil (no graph authority) leaves a note in place of the result."
  [snapshot src lang page-ref]
  (let [view   (query-view lang)
        inputs (page-inputs src page-ref)
        out    (if-not snapshot
                 "<span class=\"mono g-status\">the graph is not available here</span>"
                 (try (:html (render snapshot src inputs view
                                     (cond-> {:height 380}
                                       page-ref (assoc :focus (g/entid (:db snapshot) page-ref)))))
                      (catch #?(:clj Exception :cljs :default) e
                        (str "<span class=\"g-err mono\">query error: " (esc (or (ex-message e) (str e))) "</span>"))))]
    (str "<figure class=\"dl-block\" data-view=\"" view "\" data-q=\"" (esc src) "\" data-ssr=\"1\">"
         "<div class=\"dl-out\">" out "</div>"
         "<figcaption class=\"mono\"><details><summary>datalog</summary><pre><code>" (esc src) "</code></pre></details>"
         "<a class=\"dl-open\" href=\"" (esc (explorer-href src inputs view)) "\">open in explorer →</a></figcaption>"
         "</figure>")))
