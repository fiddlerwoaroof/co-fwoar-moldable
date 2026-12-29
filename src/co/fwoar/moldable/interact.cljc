(ns co.fwoar.moldable.interact
  "The interaction model of a moldable UI as pure functions of data: the type
  lattice, the translator applicability test, and what follows from it (the
  menu, the pointer documentation, a drill-down's path). After CLIM: a gesture
  on a presentation is resolved by types and the current input context, never
  by which element was hit.

  Shared by the server (co.fwoar.moldable.ui walks the lattice with `chain`) and the browser
  (the client runs the test on every hover and click), and tested on the
  JVM. The command table is the JSON-shaped one co.fwoar.moldable.ui/table makes: string
  keys throughout. A presentation is {:type :object [:value? :eid :el :view
  :views]}; `:views` names the views with a table of their own (composites that
  say `:commands` or `:translators`) it is drawn inside, the innermost first.
  One of a plain value (`:value?`: an ingredient's name, a year) belongs to the
  lattice under the table's \"value-root\", not under \"root\" (entity), so what
  applies to any entity does not apply to it."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.routes :as routes]))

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
   (let [root  (if value? (get table "value-root" "value") (get table "root"))
         seeds (remove nil? (cons type also))]
     (chain-from #(get-in table ["types" %])
                 root
                 (if (seq seeds) seeds [root])))))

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
  {"select" "click" "describe" "alt-click" "menu" "right-click" "drop" "drag" "hover" "hover"})

(defn- labels-of [env] (or (:labels env) gesture-labels))

;; An argument taken from a slot. A command's argument may say the slot it is
;; taken from where the command is run without it ([name type {"slot" slot}] in
;; the table; `[:ticket :ticket {:slot :ticket}]` as a document writes it): a key,
;; a toolbar's item and the palette run a command with nothing given, and what
;; such a command is about is what the document is showing. Every port fills the
;; arguments by `slot-args` before it asks for what is still lacking, so an empty
;; slot leaves the argument to be asked for as any other is.

(defn arg-slot
  "The slot an argument's spec says it is taken from where it is lacking, or nil."
  [spec]
  (let [kind (nth spec 2 nil)]
    (when (map? kind) (get kind "slot"))))

(defn arg-kind
  "The kind of value an argument's spec says it is ([name \"any\" kind], or
  {\"of\" argument}: a value of the attribute another argument names), or nil:
  what its sheet's field is found by. (The slot it is taken from is no kind.)"
  [spec]
  (let [kind (nth spec 2 nil)]
    (when-not (and (map? kind) (contains? kind "slot")) kind)))

(defn held-arg
  "What a slot holds (`v`: an object's ref, a value with its mark — \"=egg\" —
  or nothing) as an argument of `type`: a value as {\"value\" text}, an object
  as the presentation {\"object\" ref \"type\" type} — given as itself, so a
  ref is never read as a name of what a gesture gave. nil where the slot is empty."
  [type v]
  (let [v (when (some? v) (str v))]
    (cond
      (str/blank? v)            nil
      (str/starts-with? v "=")  {"value" (subs v 1)}
      (= "any" type)            {"value" v}
      :else                     {"object" v "type" type})))

(defn slot-args
  "A command's arguments as supplied, with each it lacks that says a slot
  (`arg-slot`) taken from the state ({slot value}) -> the arguments, a vector as
  long as `specs` at least. One whose slot is empty is still lacking (nil)."
  [specs supplied state]
  (let [supplied (vec supplied)]
    (into (vec (map-indexed (fn [i [_ type :as spec]]
                              (let [v (nth supplied i nil)]
                                (if (some? v)
                                  v
                                  (when-let [slot (arg-slot spec)]
                                    (held-arg type (get state slot))))))
                            specs))
          (drop (count specs) supplied))))

;; Enablement. A command says when it applies, in two ways, and every port asks
;; here: the operations the session must hold ("ops": the capability's, which the
;; application gives the table as its own "ops", or a host as the env's :ops), and
;; a query over the state (its :when, which stays on the server: "tested" says it
;; has one, and the answer is in the tested answers under "commands", by name).
;;
;; A :when may ask about an object the command is given, in place of the state
;; alone ("about": the argument it reads — `[:arg name]` among its inputs). Then
;; the answer is one for each object ({name {object-key true}}), and whether the
;; command is enabled is asked of the command as it is written — with what it is
;; given — so a view's button is enabled by the object the view presents, and a
;; translator applies by the presentation the gesture is on.

(declare presentation)

(defn- given-key
  "An argument as supplied (a name in `given`, an object or value given as
  itself, a ref) -> how its object is written (`object-key`), or nil where it is
  not known yet (a name whose presentation is not at hand)."
  [given v]
  (not-empty
   (cond
     (and (string? v) (contains? given v)) (when-let [p (get given v)] (str (object-key (presentation p))))
     (map? v) (cond (contains? v :object)  (str (object-key v))
                    (contains? v "object") (str (object-key (presentation v)))
                    (contains? v "value")  (str "=" (get v "value")))
     (string? v) v)))

(defn held-key
  "What a slot holds (`v`), as the key of the object an argument of `type` taken
  from it is (`held-arg`, `object-key`); nil where the slot is empty."
  [type v]
  (given-key nil (held-arg type v)))

(defn about
  "The object a command's :when asks about (\"about\": one of its arguments), as
  the command is run — `supplied` its arguments as written, `given` what their
  names stand for, `state` what the slots hold: the argument it was supplied, else
  what the slot it says holds (`arg-slot`) -> the object's key (`object-key`), or
  nil where it is not known yet (it will be asked for)."
  [cmd supplied given state]
  (when-let [arg (get cmd "about")]
    (let [specs (vec (get cmd "args"))
          i     (first (keep-indexed (fn [i [a]] (when (= a arg) i)) specs))
          v     (when i (nth supplied i nil))]
      (cond
        (nil? i)  nil
        (some? v) (given-key given v)
        :else     (when-let [slot (arg-slot (specs i))]
                    (held-key (second (specs i)) (get state slot)))))))

(defn enabled?
  "May the command called `name` be run now? `env` is {:table :tested [:ops]
  [:state]}. A command that names operations (\"ops\") needs every one of them
  among the session's — the env's :ops where the host says them, else the table's
  \"ops\"; where neither says what the session may do, nothing is held back on
  that account. A command with a :when (\"tested\") is enabled only where the
  answers say so (`tested`'s \"commands\": {name true}), so until it is answered
  it is not. A name the table does not have is no command of it: enabled, and
  running it says it is unknown.

  A command whose :when asks about an object it is given (\"about\") is answered
  for each object ({name {object-key true}}): asked with the command's arguments
  as written (`supplied`, and `given`: what their names stand for) it is enabled
  where the answer for that object (`about`) says so. Where the object is not
  known yet — nothing supplied and no slot holding one — it is not held back:
  the object is asked for, and the command is asked about again with it."
  ([env name] (enabled? env name nil nil))
  ([{:keys [table tested ops state]} name supplied given]
   (let [cmd  (get-in table ["commands" name])
         held (or ops (get table "ops"))]
     (boolean
      (or (not (map? cmd))
          (and (or (nil? held) (every? (set held) (get cmd "ops")))
               (or (not (get cmd "tested"))
                   (let [answer (get-in tested ["commands" name])]
                     (if (get cmd "about")
                       (if-let [k (about cmd supplied given state)]
                         (true? (get answer k))
                         true)
                       (true? answer))))))))))

(defn- lacking
  "The operations a command needs that the session lacks (none where nobody says what it may do)."
  [{:keys [table ops]} cmd]
  (let [held (or ops (get table "ops"))]
    (when (and held (map? cmd)) (seq (remove (set held) (get cmd "ops"))))))

(defn- lacks-words [lacks]
  (str "Not allowed here: it needs " (str/join " and " (map #(str "“" % "”") lacks))
       ", which this connection was not given."))

(defn hint
  "Why the command called `name` may not be run now, in words a reader can act on, or
  nil where it may (facts#1c19c138: every disabled command says what would enable it):
  the operations this session lacks, else — its :when not holding — the command's own
  :hint (what would make it apply). Asked as `enabled?` is (`supplied`, `given`)."
  ([env name] (hint env name nil nil))
  ([env name supplied given]
   (when-not (enabled? env name supplied given)
     (let [cmd (get-in env [:table "commands" name])]
       (if-let [lacks (lacking env cmd)]
         (lacks-words lacks)
         (or (not-empty (str (get cmd "hint")))
             (str (or (not-empty (str (get cmd "doc"))) name) ": not available here")))))))

(declare withheld)

(defn hidden
  "Of a table's commands, those what is drawn for a command's sake alone (a
  toolbar's item, data-when-command) is hidden for, given the names of those that
  may not be run now (`off`): the ones the session was not given the operations for
  (`withheld`), and those of `tools` that do not apply — the toggles
  (co.fwoar.moldable.command-views/toggles: one state of a switch that is two
  commands, whose twin stands in its place). Every other is drawn disabled, saying
  what would enable it — a tool's own commands included (facts#6caa95e8,
  facts#80164612, facts#b8c91b0a)."
  ([env off] (hidden env off nil))
  ([env off tools]
   (into (set (keys (withheld env)))
         (filter (set off))
         tools)))

(defn hints
  "Every command of the table that may not be run now -> {name why} (`hint`): what a
  port says where it draws one disabled — a gadget's title, a menu's or a toolbar's
  help — and when one is run all the same."
  [{:keys [table] :as env}]
  (into {} (for [n (keys (get table "commands"))
                 :let [h (hint env n)]
                 :when h]
             [n h])))

(defn disabled
  "The commands of the table that may not be run now, by name, sorted: what a
  port draws disabled or not at all (a gadget, a menu's entry, a toolbar's item)."
  [{:keys [table] :as env}]
  (vec (sort (remove #(enabled? env %) (keys (get table "commands"))))))

(defn withheld
  "The commands of the table this session may not run for want of an operation ->
  {name why}, in words: what a control that stays in its place though disabled (a menu's
  entry) says of itself. One whose :when does not hold just now is not among them."
  [{:keys [table ops]}]
  (into {}
        (for [[n cmd] (get table "commands")
              :let [lacks (lacking {:table table :ops ops} cmd)]
              :when lacks]
          [n (lacks-words lacks)])))

(defn tests-commands?
  "Does a command of the table have a :when for the server to answer?"
  [table]
  (boolean (some #(get % "tested") (vals (get table "commands")))))

(defn asks-about
  "The types of object the table's translators could give a command that asks
  about it (\"about\": the type of the argument such a command's :when reads,
  for the commands a translator names) -> a set; empty where there is none. A
  port asks the server about the objects on a page only where one could be of
  such a type. (What a gadget gives such a command is written in the gadget:
  `about`.)"
  [table]
  (let [named (set (keep #(first (get % "command")) (get table "translators")))]
    (set (for [[n cmd] (get table "commands")
               :when (and (map? cmd) (get cmd "about") (named n))
               [arg type] (get cmd "args")
               :when (= arg (get cmd "about"))]
           type))))

(defn applicable
  "The translators that apply to presentation `p` for a gesture (nil: any) ->
  [{:t translator :result presentation-or-nil} ...], best first: higher
  priority, then a view's own (the innermost view's first) before the
  document's, the document's before the global table's, then the more specific
  `from` type, then the table's order.

  A translator that names a \"view\" is that view's own: it applies only to a
  presentation drawn inside the view (`:views` of the presentation names it),
  and there it outranks the document's.

  `env` is {:table :context :tested}. The context is \"command\" at the top
  level, where a translator to a command applies; while an argument is being
  accepted it is the wanted type, and then a presentation of that type supplies
  itself, and a value translator whose `to` is that type (or a subtype)
  supplies what its query found. A tested translator (a :when or :value query,
  answered by the server per object in :tested) applies only where its answer
  is there; `:result` is the presentation a value translator yields. A translator
  to a command that is not enabled (`enabled?`, asked of its command as written
  with the presentation as \"object\") does not apply: nothing lights up for
  it, and it is in no menu; nor does one whose command's argument is of a type the
  presentation is not."
  [{:keys [table context tested] :as env} {:keys [type value? also views] :as p} gesture]
  (let [anc      (ancestors-of table type value? also)
        ;; (asked of the command as written: one whose :when is about the object
        ;; it is given is answered for this presentation; an argument a gesture
        ;; names that is not at hand here — a drop's target — is not known yet)
        runs?    (memoize (fn [[name & supplied]]
                            (or (nil? name) (enabled? env name supplied {"object" p "target" nil}))))
        ;; the presentation is of the type the command's argument wants, where the
        ;; translator gives it as one (a translator from a type to a command applies
        ;; only to what the command can be given: an application narrows a command
        ;; of the framework's by its argument's type, and the translators follow)
        fits?    (memoize (fn [[name & supplied]]
                            (let [specs (vec (get-in table ["commands" name "args"]))]
                              (every? (fn [[i a]]
                                        (let [want (second (nth specs i nil))]
                                          (or (not= "object" a) (not (string? want)) (= "any" want)
                                              (boolean (some #{want} anc)))))
                                      (map-indexed vector supplied)))))
        depth-of (fn [t] (first (keep-indexed (fn [i a] (when (= a t) i)) anc)))
        ;; how far out the translator's view is from the presentation (0: the
        ;; innermost); one of no view comes after every view's; nil: a view the
        ;; presentation is not in
        scope-of (fn [t] (if-let [v (get t "view")]
                           (first (keep-indexed (fn [i x] (when (= x v) i)) views))
                           (count views)))
        command? (= context "command")
        self     (when (and (not command?) (some #{context} anc) (contains? #{nil "select"} gesture))
                   [{:t {"id" -1 "from" type "to" context "gesture" "select" "priority" 1000000 "doc" "Choose this"}
                     :depth 0
                     :scope 0
                     :result p}])
        others   (for [t (get table "translators")
                       :let [depth   (depth-of (get t "from"))
                             scope   (scope-of t)
                             answers (if command?
                                       (= "command" (get t "to"))
                                       (and (get t "value")
                                            (some #{context} (ancestors-of table (get t "to")))))
                             found   (when (get t "tested") (get-in tested [(str (get t "id")) (object-key p)]))]
                       :when (and depth scope answers
                                  (or (nil? gesture) (= gesture (get t "gesture")))
                                  ;; one whose command may not be run now does not apply
                                  (runs? (get t "command"))
                                  (fits? (get t "command"))
                                  (or (not (get t "tested")) found))]
                   {:t t
                    :depth depth
                    :scope scope
                    :result (when (and (get t "value") (map? found))
                              (cond-> {:type (get found "type") :object (get found "object") :eid (get found "eid")}
                                (seq (get found "also")) (assoc :also (get found "also"))))})]
    (->> (concat self others)
         (sort-by (fn [{:keys [t depth scope]}] [(- (get t "priority" 0)) scope (if (get t "global") 1 0) depth]))
         (mapv #(dissoc % :depth :scope)))))

(defn made-by
  "Of what applies to a presentation whatever the gesture (`applicable` with none: best
  first), what `gesture` runs: the first that is of it, as `applicable` would put first
  asked for that gesture alone."
  [hits gesture]
  (first (filter (fn [{:keys [t]}] (= gesture (get t "gesture"))) hits)))

(defn drops
  "What dropping presentation `dragged` on presentation `target` would run: the
  translators of the :drop gesture that apply to what is dragged (as `applicable`
  finds them, at the top level) and whose `onto` is a type of the target ->
  [{:t translator} ...], best first — the more specific `onto` breaking a tie the
  dragged object's own order leaves. None: the target is no place to drop it."
  [env dragged {:keys [type value? also views]}]
  (let [onto (ancestors-of (:table env) type value? also)
        at   (fn [t] (first (keep-indexed (fn [i a] (when (= a (get t "onto")) i)) onto)))
        ;; a view's own applies inside the view: where it is let go as where it came from
        in?  (fn [t] (or (nil? (get t "view")) (some #{(get t "view")} views)))]
    (->> (applicable (assoc env :context "command") dragged "drop")
         (filter (fn [{:keys [t]}] (in? t)))
         (keep-indexed (fn [i {:keys [t] :as hit}] (when-let [d (at t)] [i d hit])))
         (sort-by (fn [[i d]] [i d]))
         (mapv #(nth % 2)))))

(defn drop-target?
  "Could something be dropped on presentation `target`: does a translator of the
  :drop gesture name one of its types as `onto`? (What is dragged is known only
  when it is dropped; this says where to offer a drop at all.)"
  [table {:keys [type value? also views]}]
  (let [onto (set (ancestors-of table type value? also))]
    (boolean (some #(and (= "drop" (get % "gesture")) (onto (get % "onto"))
                         ;; a view's own: only a target drawn inside the view
                         (or (nil? (get % "view")) (some #{(get % "view")} views)))
                   (get table "translators")))))

(defn label
  "What a translator does, in words."
  [t]
  (or (get t "doc") (first (get t "command")) (str "its " (get t "to"))))

(defn menu-items
  "The menu for a presentation: one entry per command some translator offers
  (whatever its gesture) -> [{:t :result :label :gesture-label} ...]. A gesture
  is shown only beside the translator that gesture actually runs: one shadowed
  by a more specific or earlier translator is reachable from the menu alone.
  `hits`: what applies to it, where whoever asks has it (`applicable`, no gesture).
  What a hover runs is not in it: a hover is a mouse's convenience, what it shows
  lasts while the pointer rests there, and a menu (a finger's, held) has no pointer
  resting (facts#3dd5fc81)."
  ([env p] (menu-items env p (applicable env p nil)))
  ([env _p hits]
   (let [hits   (remove #(= "hover" (get-in % [:t "gesture"])) hits)
         winner (memoize (fn [gesture] (:t (made-by hits gesture))))]
     (->> hits
          (reduce (fn [[seen out] {:keys [t] :as hit}]
                    (let [k (or (first (get t "command")) (get t "id"))]
                      (if (seen k) [seen out] [(conj seen k) (conj out hit)])))
                  [#{} []])
          second
          (mapv (fn [{:keys [t] :as hit}]
                  (assoc hit
                         :label (label t)
                         :gesture-label (when (and (not= "menu" (get t "gesture")) (= t (winner (get t "gesture"))))
                                          ((labels-of env) (get t "gesture"))))))))))

(defn pointer-doc
  "The line under a UI while the pointer is on a sensitive presentation: its
  type and what each gesture would do; nil when nothing applies (the
  presentation is not sensitive). `hits`: what applies to it, where whoever asks
  has it (`applicable`, no gesture)."
  ([env p accepting?] (pointer-doc env p accepting? (applicable env p nil)))
  ([env p accepting? hits]
   (when (seq hits)
     (let [labels (labels-of env)]
       (str/join "  ·  "
                 (concat [(:type p)]
                         (for [g ["select" "describe"]
                               :let [{:keys [t result]} (made-by hits g)]
                               :when (and t (labels g))]
                           (str (labels g) ": " (label t)
                                (when (and result (not= (:object result) (:object p)))
                                  (str " (" (:object result) ")"))))
                         (when-not accepting? [(str (labels "menu") ": menu")])))))))

(defn accept-prompt
  "What to say while an argument is wanted."
  [prompt type]
  (str prompt " — point at a " type " (Esc cancels)"))

(defn naming
  "An argument that is pointed at, asked for by name instead: what to ask in a
  sheet of one field (as the command loop's \"asking\": {\"command\" \"doc\"
  \"args\"}). It names no command, so no view that accepts the command is its
  sheet: the field is the one the argument's type has (the view that accepts the
  type, else one completing among its objects). `doc` is what the command does."
  [doc arg type]
  {"command" "" "doc" (str doc ": " arg) "args" [{"arg" arg "type" type}]})

(defn named
  "What such a sheet gave for the argument (`text`: the object's ref, as its field
  holds it) -> the object as a presentation ({\"object\" \"type\"}) that answers
  the argument as one pointed at does, or nil where the field was left empty."
  [type text]
  (let [ref (str/trim (str text))]
    (when (seq ref) {"object" ref "type" type})))

(defn path-refs
  "A sequence slot's value -> the refs it holds, a vector. In the state it is a
  vector already; in an address — and in a slot that was put there as text — it is
  written by one rule: the refs joined by `|`, a `|` inside a ref written `\\|`
  and a `\\` written `\\\\`. So a ref that holds a `|` is one ref, and an address
  written before the rule (`a|b|c`) reads as it did (a `\\` before anything else
  is itself). Empty pieces are left out."
  [v]
  (cond
    (sequential? v) (vec (remove str/blank? (map str v)))
    (string? v)
    (let [n (count v)]
      (loop [i 0, piece "", out []]
        (if (>= i n)
          (vec (remove str/blank? (conj out piece)))
          (let [c    (subs v i (inc i))
                nxt  (when (< (inc i) n) (subs v (inc i) (+ i 2)))]
            (cond
              (and (= c "\\") (or (= nxt "|") (= nxt "\\"))) (recur (+ i 2) (str piece nxt) out)
              (= c "|") (recur (inc i) "" (conj out piece))
              :else     (recur (inc i) (str piece c) out))))))
    :else []))

(defn path-text
  "Refs as an address holds them: the one rule `path-refs` reads."
  [refs]
  (str/join "|" (map #(-> (str %) (str/replace "\\" "\\\\") (str/replace "|" "\\|")) refs)))

(defn drill
  "A path slot's value (a vector of refs; or the text of one, as an address
  holds it) extended with `object` after the pane at `depth` (nil: not in a pane,
  so the path starts over) -> the new value, a vector, or nil when that changes
  nothing. An object already open in that pane or one to its left is not opened
  again: the path rewinds to it."
  [value depth object]
  (let [path (path-refs value)
        kept (vec (take (if depth (inc depth) 0) path))
        at   (first (keep-indexed (fn [i r] (when (= r object) i)) kept))
        path' (if at (vec (take (inc at) kept)) (conj kept object))]
    (when (not= path' path)
      path')))

(defn bind-effect
  "An effect's arguments with a command's argument names replaced by their
  values. The slot an effect names literally (set, clear, drill) is never an
  argument, even when one shares its name; the gadgets' effects (assign,
  unassign, tab, sort) take every position from the arguments."
  [[effect & xs] args]
  (let [from (if (#{"set" "clear" "drill"} effect) 1 0)]
    (into [effect]
          (map-indexed (fn [i x] (if (and (>= i from) (string? x) (contains? args x)) (get args x) x)) xs))))

(defn presentation
  "A presentation map as the interaction model sees it: browser presentations
  (with keyword `:object`) are returned unchanged (preserving `:el`), while
  JSON-shaped maps are keywordized into `{:type :object :value? :eid :also :views
  :json}` (\"views\": the views with a table of their own it is drawn inside, as a
  pane tree says them)."
  [p]
  (if (and (map? p) (contains? p :object))
    p
    (cond-> {:type (get p "type") :object (get p "object") :json p}
      (get p "value")      (assoc :value? true)
      (get p "eid")        (assoc :eid (get p "eid"))
      (seq (get p "also")) (assoc :also (vec (get p "also")))
      (seq (get p "views")) (assoc :views (vec (get p "views"))))))

(defn plain-value
  "Unwrap a tagged value (`{\"value\" text}`) or marked string (`\"=text\"`) to its
  plain text, leaving any other value unchanged."
  [v]
  (cond (and (map? v) (contains? v "value")) (str (get v "value"))
        (and (string? v) (str/starts-with? v "=")) (subs v 1)
        :else v))

(defn bound-arg
  "Turn a supplied command argument `v` for spec `type` into the interaction
  model's representation:
  - a name in `given` -> `(presentation (get given v))`
  - an object/presentation map (`:object` or `\"object\"`) -> `(presentation ...)`
  - a tagged value `{\"value\" text}` -> `{:object text :value? true :eid nil}`
  - a marked string `\"=text\"` -> `{:object \"text\" :value? true :eid nil}`
  - any other value -> `{:object v :type (when (not= \"any\" type) type) :eid nil}`"
  [given type v]
  (cond
    (and (string? v) (contains? given v))
    (presentation (get given v))

    (and (map? v) (or (contains? v "object") (contains? v :object)))
    (if (contains? v :object)
      v
      (presentation (cond-> v (and (nil? (get v "type")) (some? type) (not= "any" type)) (assoc "type" type))))

    (and (map? v) (contains? v "value"))
    {:object (str (get v "value")) :value? true :eid nil}

    (and (string? v) (str/starts-with? v "="))
    {:object (subs v 1) :value? true :eid nil}

    :else
    (cond-> {:object v :eid nil}
      (and (some? type) (not= "any" type)) (assoc :type type))))

(defn shown-value
  "An argument as the command has it, as a sheet or confirmation shows it: a name
  in `given` as its presentation's object, a tagged or marked value as its plain text."
  [given type v]
  (when (some? v) (:object (bound-arg given type v))))

;; A command that runs the command it is given ("runs": the argument that holds it) —
;; what a menu of commands names, its choice the command an option stands for, as JSON
;; ([name arg ...]: the :moves gadget drawn as a menu). Every port asks here first and
;; runs what it is told in its place, as a gadget naming that command would run it.

(defn runs?
  "Does `cmd` run the command it is given in its place (\"runs\")?"
  [cmd]
  (boolean (and (map? cmd) (get cmd "runs"))))

(defn chosen
  "What a command that `runs?` runs, given `supplied`: the command its argument holds
  -> [name arg ...] (JSON text of one, or one as it is), or nil where that is none —
  a menu's option that stands for what is held, which runs nothing."
  [cmd supplied]
  (when (runs? cmd)
    (let [arg (str (get cmd "runs"))
          i   (first (keep-indexed (fn [i [a]] (when (= (str a) arg) i)) (get cmd "args")))
          v   (when i (plain-value (nth (vec supplied) i nil)))
          c   (cond (sequential? v) (vec v)
                    (and (string? v) (str/starts-with? v "["))
                    (try (platform/read-json v) (catch #?(:clj Exception :cljs :default) _ nil)))]
      (when (and (sequential? c) (string? (first c)) (seq (first c)))
        (vec c)))))

(defn needs-sheet?
  "Whether running `cmd` with `supplied` arguments should open a sheet: true when
  `cmd` has arguments and either declares `:sheet` or lacks an `:any` value arg."
  [cmd supplied]
  (let [specs (vec (get cmd "args"))]
    (boolean (and (seq specs)
                  (or (get cmd "sheet")
                      (some (fn [[i [_ type]]] (and (= "any" type) (nil? (nth supplied i nil))))
                            (map-indexed vector specs)))))))

(defn named-args
  "The arguments a command was given with each name in `given` (\"object\", \"target\":
  what a translator's command says) as what it stands for: what a sheet that asks for
  the rest shows as held."
  [given supplied]
  (mapv (fn [v]
          (if (and (string? v) (contains? given v))
            (let [{:keys [object value?]} (presentation (get given v))]
              (if value? {"value" (str object)} object))
            v))
        supplied))

(defn supplied-args
  "The arguments already held for a command as `{arg v}` (strings or tagged
  values) to pass to `/api/ui-accept`. An object given as itself ({\"object\"
  ref}: what a slot held, `slot-args`) is its ref."
  [specs supplied]
  (into {} (for [[i [arg _]] (map-indexed vector specs)
                 :let [v (nth supplied i nil)
                       v (if (and (map? v) (string? (get v "object")))
                           (if (get v "value") {"value" (get v "object")} (get v "object"))
                           v)]
                 :when (or (string? v) (and (map? v) (contains? v "value")))]
             [arg v])))

;; Keys. A command is bound to the keyboard in one of two ways, and every port
;; honours both, by these functions: `:key`, one character typed with no modifier
;; (\"r\": while nothing is being typed into) or one of the keys named in
;; `named-keys` (\"PageDown\"), and `:keys`, a chord of modifiers and one
;; character (\"cmd+shift+h\"). \"cmd\" is the platform's own command modifier:
;; ⌘ on Apple's, Ctrl elsewhere.

(def named-keys
  "The keys a `:key` may name that type no character, each by its name in the
  web's KeyboardEvent.key (what a port calls the key pressed), with how Apple's
  keyboards sign it: the keys that move through what is shown."
  {"Home" "↖" "End" "↘" "PageUp" "⇞" "PageDown" "⇟"})

(defn bare-key?
  "Can `k` be a command's `:key`: one character, or a key of `named-keys`?"
  [k]
  (and (string? k) (or (= 1 (count k)) (contains? named-keys k))))

(def ^:private modifier-aliases
  {"cmd" "cmd" "command" "cmd"
   "shift" "shift"
   "opt" "opt" "option" "opt" "alt" "opt"
   "ctrl" "ctrl" "control" "ctrl"})

(defn normalize-keys
  "Canonical chord string for a `:keys` shortcut (\"Shift+Cmd+H\" -> \"cmd+shift+h\"),
  or nil when it is not one or more modifiers plus a single-character key."
  [s]
  (when (string? s)
    (let [parts (str/split (str/lower-case s) #"\+" -1)
          mods  (butlast parts)
          k     (last parts)]
      (when (and (seq mods)
                 (= 1 (count k))
                 (every? #(contains? modifier-aliases %) mods))
        (let [canon (sort (distinct (map modifier-aliases mods)))]
          (when (= (count canon) (count mods))
            (str (str/join "+" canon) "+" k)))))))

(defn chords
  "The chords a command is bound to, each as `normalize-keys` writes it: its
  \"keys\" is one chord or several (a vector — the first is the one a menu or the
  palette shows; another is for where a browser keeps the first for itself)."
  [cmd]
  (let [k (get cmd "keys")]
    (vec (keep normalize-keys (if (sequential? k) k [k])))))

(defn key-chord
  "A key pressed, as a chord: `key` the character and `mods` the modifiers held
  (of \"cmd\" \"shift\" \"opt\" \"ctrl\") -> \"cmd+shift+h\", or nil where no
  modifier is held or the key is not one character."
  [key mods]
  (when (and (string? key) (= 1 (count key)) (seq mods))
    (normalize-keys (str (str/join "+" mods) "+" key))))

(defn keyed-command
  "The command of `table` a key press runs, by name, or nil: `key` the character,
  `mods` the modifiers held, `typing?` whether something is being typed into. A
  chord that holds more than Shift runs its command (`:keys`) wherever the focus
  is; a bare character (`:key`) or one with only Shift (`:keys` \"shift+h\") runs
  its command only while nothing is being typed into. Of two commands on one
  binding, the first by name. Given the interaction's `env` ({:table :tested
  :ops}) in place of the table, a command that is not enabled has no key."
  [table-or-env key mods typing?]
  (let [env      (if (contains? table-or-env :table) table-or-env {:table table-or-env})
        commands (->> (sort-by first (get-in env [:table "commands"]))
                      (filter (fn [[n _]] (enabled? env n))))
        mods     (set mods)
        chord    (key-chord key (sort mods))
        named    (fn [pred] (some (fn [[n c]] (when (and (map? c) (pred c)) n)) commands))]
    (cond
      (some mods ["cmd" "opt" "ctrl"])
      (when chord (named #(some #{chord} (chords %))))

      typing? nil

      (seq mods) ; Shift alone
      (when chord (named #(some #{chord} (chords %))))

      :else
      (when (bare-key? key)
        (named #(= key (get % "key")))))))

(defn bare-keys
  "Every key of `named-keys` or character a press with no modifier runs a command
  by, while nothing is being typed into -> {key command-name}: what
  `keyed-command` answers for each, worked out at once for a port that must say
  whether a press is its own before it can ask (a native port's key monitor).
  Given the interaction's `env`, a command that is not enabled has no key."
  [table-or-env]
  (let [env (if (contains? table-or-env :table) table-or-env {:table table-or-env})]
    (into {}
          (for [k (sort (distinct (keep (fn [[_ c]] (when (map? c) (get c "key")))
                                        (get-in env [:table "commands"]))))
                :when (bare-key? k)
                :let [n (keyed-command env k [] false)]
                :when n]
            [k n]))))

;; The command palette: every command by name. What it lists, in what order and
;; with what words is decided here, so every port's palette is the same one; the
;; port draws the list and, when one is chosen, runs it as it runs any command.

(defn key-label
  "How a command's binding reads beside its name: its chord (`:keys`) in the
  platform's own signs — ⌃⌥⇧⌘ on Apple's (`apple?`), Ctrl+Alt+Shift elsewhere,
  where \"cmd\" is Ctrl — else its bare `:key`; nil where it has neither. Of
  several chords (`chords`), the first."
  [cmd apple?]
  (if-let [chord (first (chords cmd))]
    (let [parts (str/split chord #"\+" -1)
          held  (set (butlast parts))
          k     (str/upper-case (last parts))]
      (if apple?
        (str (apply str (for [[m sign] [["ctrl" "⌃"] ["opt" "⌥"] ["shift" "⇧"] ["cmd" "⌘"]] :when (held m)] sign)) k)
        (str/join "+" (concat (when (or (held "cmd") (held "ctrl")) ["Ctrl"])
                              (when (held "opt") ["Alt"])
                              (when (held "shift") ["Shift"])
                              [k]))))
    (let [k (get cmd "key")]
      (when (and (string? k) (seq k))
        (if apple? (get named-keys k k) k)))))

(defn of-view?
  "Is a command of the table a view's own (\"view\": the composite that says it)?
  It is run only inside its view, so it takes no place in the frame: no name in
  the palette (`listed?`), no item in a toolbar (co.fwoar.moldable.toolbar/rows)."
  [cmd]
  (boolean (and (map? cmd) (get cmd "view"))))

(defn listed?
  "Is a command of the table offered by name? Not one that says it is not
  (\"unlisted\": a gadget's own, which acts on the element that names it), nor a
  view's own (`of-view?`: it is run only inside its view, and there is no view a
  name is typed in)."
  [cmd]
  (and (map? cmd) (not (get cmd "unlisted")) (not (of-view? cmd))))

(defn palette
  "The commands of `table` offered by name, narrowed to what was typed (`text`:
  every word of it is in the command's name, what it does, or its label; case
  ignored) -> [{\"command\" name \"doc\" what-it-does [\"key\" its binding, as
  `key-label` reads it] \"args\" [[name type] ...]} ...]. Those whose name, doc or
  label begins with what was typed come first; then by what they do, then by
  name. The first is what accepting the text as it stands runs. Given the
  interaction's `env` ({:table :tested :ops}) in place of the table, a command
  that is not enabled (`enabled?`) is not offered: its name would run nothing."
  ([table] (palette table "" false))
  ([table text] (palette table text false))
  ([table-or-env text apple?]
   (let [env   (if (contains? table-or-env :table) table-or-env nil)
         table (if env (:table env) table-or-env)
         typed (str/lower-case (str/trim (str text)))
         words (remove str/blank? (str/split typed #"\s+"))]
     (->> (for [[n cmd] (get table "commands")
                :when (and (listed? cmd) (or (nil? env) (enabled? env n)))
                :let [doc   (str (or (get cmd "doc") n))
                      hay   (mapv str/lower-case (remove nil? [(str n) doc (get cmd "label")]))
                      all   (str/join "\n" hay)]
                :when (every? #(str/includes? all %) words)]
            [[(if (or (empty? typed) (some #(str/starts-with? % typed) hay)) 0 1) (str/lower-case doc) (str n)]
             (let [k (key-label cmd apple?)]
               (cond-> {"command" (str n) "doc" doc "args" (mapv #(vec (take 2 %)) (get cmd "args"))}
                 k (assoc "key" k)
                 ;; (the view it is presented in there, where it names one:
                 ;; co.fwoar.moldable.command-views)
                 (seq (str (get-in cmd ["views" "palette"]))) (assoc "view" (str (get-in cmd ["views" "palette"])))))])
          (sort-by first)
          (mapv second)))))

(defn palette-step
  "The row of the palette's list that is selected after a step through it: `n`
  rows, `selected` the one selected now (an index, or nil: none yet), `by` +1
  (down) or -1 (up) -> an index, or nil where there are no rows. From none, down
  selects the first and up the last; past either end it goes round."
  [n selected by]
  (when (pos? n)
    (cond
      (nil? selected) (if (neg? by) (dec n) 0)
      :else           (mod (+ selected by) n))))

;; The history of presentations. What was last pointed at — a presentation a
;; gesture ran a command on, or one that answered an argument — is kept by the
;; loop, the newest first, and an argument that wants an object is offered the
;; last of them that can be one of its type (CLIM's presentation histories, as
;; the default of an accept). It is offered, never taken: the person says so.

(def history-limit "How many presentations a history keeps." 32)

(defn remember
  "`history` (presentations, the newest first) with `p` just pointed at: put
  first, an earlier mention of the same object taken out, the oldest dropped
  past `history-limit`. A presentation is as either side holds it (the browser's
  map, or JSON-shaped); one with no object is not kept."
  [history p]
  (let [k (fn [x] (let [x (presentation x)] [(boolean (:value? x)) (str (:object x))]))]
    (if (and (map? p) (seq (str (:object (presentation p)))))
      (vec (take history-limit (cons p (remove #(= (k %) (k p)) history))))
      (vec history))))

(defn default-object
  "The presentation last pointed at that can be a `type` (it is one, or of a
  subtype, in `table`'s lattice) -> as `history` holds it, or nil: none, or the
  argument is a value (\"any\"). `taken`: presentations the command already has
  for its other arguments, which are not proposed again."
  ([table history type] (default-object table history type nil))
  ([table history type taken]
   (when (and (string? type) (not= "any" type))
     (let [k     (fn [x] (let [x (presentation x)] [(boolean (:value? x)) (str (:object x))]))
           taken (set (map k (filter map? taken)))]
       (some (fn [h]
               (let [{t :type :keys [value? also]} (presentation h)]
                 (when (and t (not (taken (k h))) (some #{type} (ancestors-of table t value? also))) h)))
             history)))))

(defn default-args
  "For a command asked for in a sheet: the object arguments it lacks (`supplied`
  holds none) that the history can propose -> {argument ref}, each the last
  pointed at that fits the argument's type. An entity only: a value is typed."
  [table history specs supplied]
  (into {} (for [[i [arg type]] (map-indexed vector specs)
                 :when (nil? (nth supplied i nil))
                 :let [p (some-> (default-object table history type) presentation)]
                 :when (and p (not (:value? p)))]
             [arg (str (:object p))])))

(defn resolve-option
  "What a field that completes holds, given what was typed in it (`text`) and
  what it offers (`options`: [{\"value\" \"text\"} ...]) -> the value of the option
  typed — by its value exactly, else by what it is called where exactly one is
  called that (case ignored) — or nil where it is none of them."
  [options text]
  (let [text (str/trim (str text))
        low  (str/lower-case text)]
    (when (seq text)
      (or (some #(when (= text (str (get % "value"))) (str (get % "value"))) options)
          (let [named (filter #(= low (str/lower-case (str (get % "text")))) options)]
            (when (= 1 (count named)) (str (get (first named) "value"))))))))

(def completion-limit
  "How many of what a field completes to are sent with it, and how many a search
  for more answers with: a field whose source holds more asks for those that fit
  what is typed (`matching-options`) rather than holding them all."
  50)

(defn matching-options
  "Of what a field offers (`options`: [{\"value\" \"text\"} ...], in the order
  they are offered), those that fit what was typed (`text`): every word of it is
  in the option's value or in what it is called, case ignored. One that is what
  was typed comes first, then those that begin with it, then the rest, each in
  the order given. Nothing typed: all of them."
  [options text]
  (let [typed (str/lower-case (str/trim (str text)))
        words (remove str/blank? (str/split typed #"\s+"))]
    (if (empty? words)
      (vec options)
      (->> options
           (keep (fn [o]
                   (let [v (str/lower-case (str (get o "value")))
                         t (str/lower-case (str (get o "text")))]
                     (when (every? #(or (str/includes? v %) (str/includes? t %)) words)
                       [(cond (or (= v typed) (= t typed))                             0
                              (or (str/starts-with? v typed) (str/starts-with? t typed)) 1
                              :else                                                    2)
                        o]))))
           (sort-by first) ; (stable: the order given, within each)
           (mapv second)))))

(defn accepted-command
  "Turn a command's sheet `values` (`{argument text}`) into `[name arg ...]`: a
  value (type `\"any\"`) is tagged `{\"value\" text}`; an object is the trimmed ref
  typed, or what the command already had (`supplied`) if left empty."
  [specs name supplied values]
  (into [name]
        (map-indexed (fn [i [arg type]]
                       (let [had (nth supplied i nil)]
                         (if (contains? values arg)
                           (let [v (str (get values arg))]
                             (if (= "any" type)
                               {"value" v}
                               (or (not-empty (str/trim v)) had)))
                           (or had (when (= "any" type) {"value" ""})))))
                     specs)))

(defn prepare-sheet
  "Prepare a sheet's title, argument->live-source map (`reads`), and initial
  gadget live values (`live`) from `asking` (`{\"command\" \"doc\" \"args\"}`) and
  the accepting view pane tree `view` (or nil when no view accepts the command).

  A gadget that says \"remember\" begins on what the port kept under that name
  (`remembered`: {name value}) where it is still one of its options, and `remember`
  ({live-name name}) says what the port is to keep when the sheet is accepted."
  ([asking view] (prepare-sheet asking view nil))
  ([asking view remembered]
  (let [doc    (or (get asking "doc") (get asking "command") "")
        fields (get asking "args")
        as-text (fn [v]
                  (cond (nil? v)     ""
                        (boolean? v) (if v "true" "false")
                        (number? v)  (let [d (double v)
                                           fl (Math/floor d)
                                           ab (Math/abs d)]
                                       (if (and (== d fl) (< ab 1e15))
                                         (str (long d))
                                         (str v)))
                        (string? v)  v
                        :else        (str v)))]
    (if (map? view)
      (let [gadgets (for [x (tree-seq coll? #(if (map? %) (vals %) %) (get view "root"))
                          :let [g (and (map? x) (get x "gadget"))]
                          :when (and g (get g "live"))]
                      g)
            kept    (fn [g]
                      (when-let [v (some->> (get g "remember") (get remembered))]
                        (when (some #(= (str v) (str (get % "value"))) (get g "options")) (str v))))]
        {"title" (or (get view "title") doc)
         "reads" (into {} (for [[k v] (get view "args") :when (string? v)] [(str k) v]))
         "live"  (into {} (for [g gadgets] [(get g "live") (or (kept g) (as-text (get g "value")))]))
         "remember" (into {} (for [g gadgets :when (get g "remember")] [(get g "live") (get g "remember")]))})
      {"title" doc
       "reads" (into {} (for [{:strs [arg]} fields :when (string? arg)] [arg arg]))
       "live"  (into {} (for [{:strs [arg value]} fields :when (string? arg)] [arg (or value "")]))
       "remember" {}}))))

(defn decode-component
  "The text one URL component writes; one that cannot be read is returned as it is."
  [s]
  (try
    (platform/decode-component s)
    (catch #?(:clj Exception :cljs :default) _ s)))

(def ^:private encode-query-component
  "A query's name or value as an address writes it (`co.fwoar.moldable.routes/component`:
  `:` left as it is)."
  routes/component)

(defn parse-query
  "Decode a URL query string (`a=1&b=two+words`, without leading `?`) into
  `{name value}`, matching `URLSearchParams` (`+` or `%20` as space; last value wins)."
  [raw]
  (if (str/blank? raw)
    {}
    (let [spaced (fn [s] (decode-component (str/replace s "+" " ")))]
      (reduce (fn [acc pair]
                (if (str/blank? pair)
                  acc
                  (let [eq (str/index-of pair "=")
                        k  (if eq (subs pair 0 eq) pair)
                        v  (if eq (subs pair (inc eq)) "")]
                    (assoc acc (spaced k) (spaced v)))))
              {}
              (str/split raw #"&")))))

(defn state-query
  "Encode non-nil state slots (`{slot value}`) as a canonical query string sorted
  by slot name, or `\"\"` when empty. A slot that holds a sequence is written by
  the one rule (`path-text`)."
  [state]
  (->> (sort-by (comp str key) state)
       (keep (fn [[k v]]
               (when (some? v)
                 ;; a sequence (a drill-down's path) by its one rule; an empty one is no value
                 (when-not (and (sequential? v) (empty? v))
                   (str (encode-query-component (if (keyword? k) (name k) (str k)))
                        "="
                        (encode-query-component (if (sequential? v) (path-text v) v)))))))
       (str/join "&")))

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

;; ------------------------------------------------- a view that accepted its command

(defn accepted-clears
  "What of a view that accepts a command where it stands is cleared
  (facts#edff91d5): its state is cleared when it is shown afresh and when the
  command is done, and at no other time. `outcome` says which: \"shown\" (drawn
  afresh: arriving on its page, come back to), \"done\" (its command was done),
  anything else nothing (refused, not run, asked for in a sheet, not available).
  `clears` are the live names of the view's acceptors and fields (its button's
  `\"clears\"`); `held` what its files views hold ({live [file name ...]}) — as the
  command began, where it was done, so what was given meanwhile stays. -> {\"release\"
  {live [name ...]} (the files to let go of) \"clear\" [live ...] (the values to empty:
  the rest)}. Every port asks this and does what it says."
  [outcome clears held]
  (if-not (contains? #{"shown" "done"} outcome)
    {"release" {} "clear" []}
    ;; (any collection of names: in JavaScript `distinct` takes its first by position,
    ;; which a set has not — so the names are made a set, then sorted)
    (let [lives   (vec (sort (set clears)))
          release (into (sorted-map) (for [l lives :let [fs (get held l)] :when (seq fs)] [l (vec fs)]))]
      {"release" release "clear" (vec (remove #(contains? release %) lives))})))

;; ------------------------------------------------- what is shown, changed underneath

(def changed-note
  "What a port says where what it shows has changed underneath and it keeps what it
  drew (`underneath`): the words, and the command a gadget beside them names — the
  global table's `reload`, which shows it as it now is — and that gadget's label."
  {"text" "This page has changed." "command" "reload" "label" "Reload"})

(defn underneath
  "A newer drawing of what is being shown has come that the reader did not ask for —
  the server's after the device's own, or after a rebuild of the graph has ended
  (facts#8d71877c) -> what a port does with it:

    \"keep\"  it is the same drawing (`same` true): nothing is drawn again;
    \"draw\"  nothing whole of it is shown yet — nothing (`shown` false), or a drawing
            made without what it needed (`whole` false: a page drawn without its
            text, waiting on the server) — so it is drawn: that is no reload; or
            it is the session's own doing (`own` true: the rebuild a command of
            this session's that wrote began, `rebuilt`), drawn again whole as it now
            is (facts#fb0046ce); or what is shown follows a source (`follows`
            true: a UI showing work that goes on in the background, which says so by
            a source it follows, `:follow` — co.fwoar.moldable.progress), which is
            watched, not read, and so is drawn as it goes on (facts#7ac442e1,
            facts#e90bbcd2);
    \"note\"  what is drawn stays — and with it what is being typed or has been
            selected — and a discreet note says it has changed (`changed-note`),
            beside a gadget for the command that shows it: a change from another
            session, an agent, a file edited on disk. What is read (a page) keeps
            its place: the reader is told, not moved.

  `same` nil is not known (no newer drawing was asked for to compare): it is taken to
  differ. Every port asks this and does what it says, never deciding itself."
  [{:strs [shown whole same own follows]}]
  (cond (true? same)             "keep"
        (true? own)              "draw"
        (true? follows)          "draw"
        (not (and shown whole))  "draw"
        :else                    "note"))

;; What the session wrote itself (facts#fb0046ce). A port remembers each write a command
;; of its own made — keyed by what was shown when it was made (a page, a UI: whatever key
;; the port gives what it shows, compared as a value) — until the rebuild that follows it
;; has ended and been drawn. A change from elsewhere that comes in that same rebuild is
;; drawn with it: that rebuild is the one the reader's write asked for.

(defn wrote
  "A command of this session's own that writes has succeeded while `key` was shown ->
  the writes the port holds (`written`, a vector of keys) with it, until the rebuild
  that follows them has ended (`rebuilt`)."
  [written key]
  (let [held (vec written)]
    (if (some #(= key %) held) held (conj held key))))

(defn rebuilt
  "A rebuild of the graph has ended with `key` shown, and the port holds `written`
  (`wrote`) -> {\"own\" whether what is shown is the session's own doing (what
  `underneath` is told) \"written\" what the port holds after: nothing — the rebuild
  that followed every write held has ended, and what came after it is not the
  reader's}. Asked at each end of a rebuild, whether one was under way or not."
  [written key]
  {"own" (boolean (some #(= key %) written)) "written" []})
