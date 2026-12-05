(ns co.fwoar.moldable.interact
  "The interaction model of a moldable UI as pure functions of data: the type
  lattice, the translator applicability test, and what follows from it (the
  menu, the pointer documentation, a drill-down's path). After CLIM: a gesture
  on a presentation is resolved by types and the current input context, never
  by which element was hit.

  Shared by the server (co.fwoar.moldable.ui walks the lattice with `chain`) and the browser
  (the client runs the test on every hover and click), and tested on the
  JVM. The command table is the JSON-shaped one co.fwoar.moldable.ui/table makes: string
  keys throughout. A presentation is {:type :object [:value? :eid :el :view]};
  one of a plain value (`:value?`: an ingredient's name, a year) belongs to the
  lattice under the table's \"value-root\", not under \"root\" (entity), so what
  applies to any entity does not apply to it."
  (:require [clojure.string :as str]))

(defn chain-from
  "Several types (the first the most specific) and their supertypes, nearest
  first, ending at `root`. `supers` gives a type's declared supertypes."
  [supers root types]
  (loop [out (vec (distinct types)) i 0]
    (if (< i (count out))
      (recur (into out (distinct (remove (set out) (supers (out i))))) (inc i))
      (cond-> out (not (some #{root} out)) (conj root)))))

(defn chain
  "A type and its supertypes, nearest first, ending at `root`."
  [supers root type]
  (chain-from supers root [type]))

(defn ancestors-of
  "A presentation type's chain in a command table: an entity's type up to the
  root, a plain value's (`value?`) up to the value root."
  ([table type] (ancestors-of table type false nil))
  ([table type value?] (ancestors-of table type value? nil))
  ([table type value? also]
   ;; `also`: the entity's computed types (author, classified, …), after its own
   (chain-from #(get-in table ["types" %])
               (if value? (get table "value-root" "value") (get table "root"))
               (cons type also))))

(defn path-query
  "The query a path of attributes stands for, for a designer who dug from an
  object to something worth showing. `steps` are [{\"attr\" \":wine/appellation\"
  \"dir\" \"out\"} {\"attr\" \":place/in\" \"dir\" \"out\"}]: \"out\" follows the attribute
  from the thing, \"in\" comes back along it (what points at the thing). With a
  `slot` the query starts from the object that slot holds (`:in $ ?x`, fed from
  the state); without one, from every entity of `type`, the thing in the first
  column. -> {:name :query :inputs}, the three as a source is written (EDN text)."
  [{:keys [steps slot type]}]
  (let [n     (count steps)
        at    (fn [i] (cond (zero? i) "?x" (= i n) "?v" :else (str "?e" i)))
        where (map-indexed (fn [i {:strs [attr dir]}]
                             (if (= dir "in")
                               (str "[" (at (inc i)) " " attr " " (at i) "]")
                               (str "[" (at i) " " attr " " (at (inc i)) "]")))
                           steps)
        word  (fn [{:strs [attr dir]}]
                (let [[_ ns nm] (re-matches #":?([^/]+)/(.+)" (str attr))]
                  (if (= dir "in") (str ns "-" nm "-of") nm)))]
    {:name   (str/join "-" (map word steps))
     :query  (if slot
               (str "[:find ?v :in $ ?x :where " (str/join " " where) "]")
               (str "[:find ?x ?v :where [?x :entity/isa " (pr-str (str type)) "] " (str/join " " where) "]"))
     :inputs (if slot (str "[[:state :" slot "]]") "")}))

(defn object-key
  "How a presentation's object is written where it must not be confused with
  another's: a ref for an entity, the value with a mark in front (\"=egg\") for
  a plain value. It is what a slot holds, and what the server is asked about."
  [{:keys [object value?]}]
  (if value? (str "=" object) object))

(def gesture-labels
  "How each gesture is made, for the pointer documentation and the menu: the
  browser's words. A port gives its own in the env's :labels (a tap, a long press)."
  {"select" "click" "describe" "alt-click" "menu" "right-click" "drop" "drag"})

(defn- labels-of [env] (or (:labels env) gesture-labels))

(defn applicable
  "The translators that apply to presentation `p` for a gesture (nil: any) ->
  [{:t translator :result presentation-or-nil} ...], best first: higher
  priority, then the document's own before the global table's, then the more
  specific `from` type, then the table's order.

  `env` is {:table :context :tested}. The context is \"command\" at the top
  level, where a translator to a command applies; while an argument is being
  accepted it is the wanted type, and then a presentation of that type supplies
  itself, and a value translator whose `to` is that type (or a subtype)
  supplies what its query found. A tested translator (a :when or :value query,
  answered by the server per object in :tested) applies only where its answer
  is there; `:result` is the presentation a value translator yields."
  [{:keys [table context tested]} {:keys [type value? also] :as p} gesture]
  (let [anc      (ancestors-of table type value? also)
        depth-of (fn [t] (first (keep-indexed (fn [i a] (when (= a t) i)) anc)))
        command? (= context "command")
        self     (when (and (not command?) (some #{context} anc) (contains? #{nil "select"} gesture))
                   [{:t {"id" -1 "from" type "to" context "gesture" "select" "priority" 1000000 "doc" "Choose this"}
                     :depth 0
                     :result p}])
        others   (for [t (get table "translators")
                       :let [depth   (depth-of (get t "from"))
                             answers (if command?
                                       (= "command" (get t "to"))
                                       (and (get t "value")
                                            (some #{context} (ancestors-of table (get t "to")))))
                             found   (when (get t "tested") (get-in tested [(str (get t "id")) (object-key p)]))]
                       :when (and depth answers
                                  (or (nil? gesture) (= gesture (get t "gesture")))
                                  (or (not (get t "tested")) found))]
                   {:t t
                    :depth depth
                    :result (when (and (get t "value") (map? found))
                              (cond-> {:type (get found "type") :object (get found "object") :eid (get found "eid")}
                                (seq (get found "also")) (assoc :also (get found "also"))))})]
    (->> (concat self others)
         (sort-by (fn [{:keys [t depth]}] [(- (get t "priority" 0)) (if (get t "global") 1 0) depth]))
         (mapv #(dissoc % :depth)))))

(defn drops
  "What dropping presentation `dragged` on presentation `target` would run: the
  translators of the :drop gesture that apply to what is dragged (as `applicable`
  finds them, at the top level) and whose `onto` is a type of the target ->
  [{:t translator} ...], best first — the more specific `onto` breaking a tie the
  dragged object's own order leaves. None: the target is no place to drop it."
  [env dragged {:keys [type value? also]}]
  (let [onto (ancestors-of (:table env) type value? also)
        at   (fn [t] (first (keep-indexed (fn [i a] (when (= a (get t "onto")) i)) onto)))]
    (->> (applicable (assoc env :context "command") dragged "drop")
         (keep-indexed (fn [i {:keys [t] :as hit}] (when-let [d (at t)] [i d hit])))
         (sort-by (fn [[i d]] [i d]))
         (mapv #(nth % 2)))))

(defn drop-target?
  "Could something be dropped on presentation `target`: does a translator of the
  :drop gesture name one of its types as `onto`? (What is dragged is known only
  when it is dropped; this says where to offer a drop at all.)"
  [table {:keys [type value? also]}]
  (let [onto (set (ancestors-of table type value? also))]
    (boolean (some #(and (= "drop" (get % "gesture")) (onto (get % "onto"))) (get table "translators")))))

(defn label
  "What a translator does, in words."
  [t]
  (or (get t "doc") (first (get t "command")) (str "its " (get t "to"))))

(defn menu-items
  "The menu for a presentation: one entry per command some translator offers
  (whatever its gesture) -> [{:t :result :label :gesture-label} ...]. A gesture
  is shown only beside the translator that gesture actually runs: one shadowed
  by a more specific or earlier translator is reachable from the menu alone."
  [env p]
  (let [winner (memoize (fn [gesture] (:t (first (applicable env p gesture)))))]
    (->> (applicable env p nil)
         (reduce (fn [[seen out] {:keys [t] :as hit}]
                   (let [k (or (first (get t "command")) (get t "id"))]
                     (if (seen k) [seen out] [(conj seen k) (conj out hit)])))
                 [#{} []])
         second
         (mapv (fn [{:keys [t] :as hit}]
                 (assoc hit
                        :label (label t)
                        :gesture-label (when (and (not= "menu" (get t "gesture")) (= t (winner (get t "gesture"))))
                                         ((labels-of env) (get t "gesture")))))))))

(defn pointer-doc
  "The line under a UI while the pointer is on a sensitive presentation: its
  type and what each gesture would do; nil when nothing applies (the
  presentation is not sensitive)."
  [env p accepting?]
  (when (seq (applicable env p nil))
    (let [labels (labels-of env)]
      (str/join "  ·  "
                (concat [(:type p)]
                        (for [g ["select" "describe"]
                              :let [{:keys [t result]} (first (applicable env p g))]
                              :when (and t (labels g))]
                          (str (labels g) ": " (label t)
                               (when (and result (not= (:object result) (:object p)))
                                 (str " (" (:object result) ")"))))
                        (when-not accepting? [(str (labels "menu") ": menu")]))))))

(defn accept-prompt
  "What to say while an argument is wanted."
  [prompt type]
  (str prompt " — point at a " type " (Esc cancels)"))

(defn drill
  "A path slot's value (refs joined by |) extended with `object` after the pane
  at `depth` (nil: not in a pane, so the path starts over) -> the new value, or
  nil when that changes nothing. An object already open in that pane or one to
  its left is not opened again: the path rewinds to it."
  [value depth object]
  (let [path (vec (remove str/blank? (str/split (or value "") #"\|")))
        kept (vec (take (if depth (inc depth) 0) path))
        at   (first (keep-indexed (fn [i r] (when (= r object) i)) kept))
        path' (if at (vec (take (inc at) kept)) (conj kept object))]
    (when (not= path' path)
      (str/join "|" path'))))

(defn bind-effect
  "An effect's arguments with a command's argument names replaced by their
  values. The slot an effect names literally (set, clear, drill) is never an
  argument, even when one shares its name; the gadgets' effects (assign,
  unassign, tab, sort) take every position from the arguments."
  [[effect & xs] args]
  (let [from (if (#{"set" "clear" "drill"} effect) 1 0)]
    (into [effect]
          (map-indexed (fn [i x] (if (and (>= i from) (string? x) (contains? args x)) (get args x) x)) xs))))

;; ---------------------------------------------------------------- the designer

(defn drop-zone
  "Where in a node a pointer is, as a drop means it: :before or :after the node,
  or :into it. `fraction` is how far along the node the pointer is (0 to 1) in
  the direction its siblings run. Only a container can be dropped into — its
  middle half — and the root can only be dropped into."
  [fraction container? root?]
  (cond
    root?      :into
    container? (cond (< fraction 0.25) :before (> fraction 0.75) :after :else :into)
    :else      (if (< fraction 0.5) :before :after)))

(defn drop-place
  "A drop on the node at `path` in `zone` -> [parent-path index] for add-node or
  move-node (the index is among the siblings as they stand; nil appends)."
  [path zone]
  (case zone
    :into   [path nil]
    :before [(vec (butlast path)) (peek path)]
    :after  [(vec (butlast path)) (inc (peek path))]))

(defn drop-command
  "The command a drop makes: a component from the palette is placed, a node of
  the layout is moved. nil for a drop that would do nothing or cannot be (a node
  onto itself or into its own inside)."
  [{:keys [add move]} path zone]
  (let [[parent index] (drop-place path zone)]
    (cond
      add ["add-node" parent index add]
      (and move
           (not= move (vec (take (count move) path)))     ; not onto or into itself
           (not (and (= parent (vec (butlast move)))       ; not where it already is
                     (#{(peek move) (inc (peek move))} index))))
      ["move-node" move parent index])))
