(ns co.fwoar.moldable.value-types
  "Presentation types of values that have a structure, and what is made of one
  declaration: the JSON Schema a model generates by, the check of a value against it,
  the values of each type found inside one, and its drawing as Markdown
  (facts#e9a72cb3, facts#585341c7, facts#32d0d086).

  A type of a value (one under `value`) may say what it holds:

    base     a JSON primitive: string, integer, number or boolean (inherited)
    choices  the few values it may be, each with a label, in order
    fields   an object's fields, each by name with the type expression of what it
             holds, in order; one is optional or not

  A type expression names a type, `page-link`, or a list of them, `[page-link]`.

  Everything here is a pure function of `types`, the declarations as data — read from
  the graph by `queries`, so a view's sources and a program ask the same — and is
  portable. Nothing made here is stored: a type's schema is a view of the type."
  (:require [clojure.string :as str]))

(def queries
  "What `types` is made from: each relation's Datalog query. A view that needs the
  types has these as its sources."
  {:types   '[:find ?name ?base ?doc :where [?t :type/name ?name]
              [(get-else $ ?t :type/base "") ?base] [(get-else $ ?t :type/doc "") ?doc]]
   :isa     '[:find ?name ?super :where [?t :type/name ?name] [?t :type/isa ?super]]
   :fields  '[:find ?of ?order ?name ?type ?optional ?doc
              :where [?f :field/of ?t] [?t :type/name ?of] [?f :field/order ?order] [?f :field/name ?name]
              [?f :field/type ?type] [(get-else $ ?f :field/optional false) ?optional] [(get-else $ ?f :field/doc "") ?doc]]
   :choices '[:find ?of ?order ?value ?label
              :where [?c :choice/of ?t] [?t :type/name ?of] [?c :choice/order ?order] [?c :choice/value ?value]
              [(get-else $ ?c :choice/label "") ?label]]})

(defn types-of
  "The declarations as data, from the rows of `queries` -> {name {:name :doc :isa [name]
  :base :fields [{:name :type :optional :doc}] :choices [{:value :label}]}}."
  [{:keys [types isa fields choices]}]
  (let [said   (fn [s] (when (seq (str s)) (str s)))
        supers (reduce (fn [m [n p]] (update m n (fnil conj []) p)) {} (sort isa))
        by     (fn [rows f] (reduce (fn [m r] (update m (first r) (fnil conj []) (f r))) {} (sort-by (juxt first second) rows)))
        fs     (by fields (fn [[_ _ n t o d]] {:name n :type t :optional (true? o) :doc (said d)}))
        cs     (by choices (fn [[_ _ v l]] {:value v :label (said l)}))]
    (into {} (for [[n base doc] types]
               [n {:name n :doc (said doc) :base (said base) :isa (get supers n []) :fields (get fs n) :choices (get cs n)}]))))

(defn expression
  "A type expression read -> {:type name :list? boolean}, or nil where it is none."
  [s]
  (let [s (str/trim (str s)) n (count s)]
    (cond
      (= "" s) nil
      (and (> n 2) (= "[" (subs s 0 1)) (= "]" (subs s (dec n)))) {:type (str/trim (subs s 1 (dec n))) :list? true}
      :else {:type s :list? false})))

(defn supertypes
  "The type `n` and every type above it, nearest first."
  [types n]
  (loop [[t & more] [n] seen []]
    (cond (nil? t) seen
          (some #{t} seen) (recur more seen)
          :else (recur (concat more (:isa (get types t))) (conj seen t)))))

(defn under? "Is the type `n` `super`, or under it?" [types n super] (boolean (some #{super} (supertypes types n))))

(defn- inherited [types n k] (some #(not-empty (get-in types [% k])) (supertypes types n)))

(defn declared?
  "Does the expression name a type that says what it holds (itself or by inheritance)?"
  [types expr]
  (let [{t :type} (expression expr)]
    (boolean (and t (some #(inherited types t %) [:base :fields :choices])))))

(defn- ordered [kvs] (apply array-map (mapcat identity kvs)))

;; ------------------------------------------------------------------ JSON Schema

(defn json-schema
  "The JSON Schema of a type expression: objects closed (additionalProperties false),
  every field that is not optional required, a choice an enum. Types nest as they are
  declared; one that holds itself is cut to its base (an object). nil where the
  expression's type says nothing of what it holds."
  ([types expr] (json-schema types expr #{}))
  ([types expr above]
   (when (declared? types expr)
     (let [{t :type list? :list?} (expression expr)
           doc     (:doc (get types t))
           fields  (inherited types t :fields)
           choices (inherited types t :choices)
           one (cond
                 (contains? above t) {"type" "object"}
                 fields
                 (ordered
                  (concat [["type" "object"]]
                          (when doc [["description" doc]])
                          [["properties" (ordered (for [{n :name ft :type fdoc :doc} fields]
                                                    [n (let [s (or (json-schema types ft (conj above t)) {"type" "string"})]
                                                         (if fdoc (ordered (concat (remove #(= "description" (first %)) s) [["description" fdoc]])) s))]))]
                           ["required" (vec (for [f fields :when (not (:optional f))] (:name f)))]
                           ["additionalProperties" false]]))
                 choices (ordered (concat [["type" "string"] ["enum" (mapv :value choices)]] (when doc [["description" doc]])))
                 :else (ordered (concat [["type" (inherited types t :base)]] (when doc [["description" doc]]))))]
       (if list? (ordered [["type" "array"] ["items" one]]) one)))))

;; ------------------------------------------------------------------ a value of a type

(defn- at [path k] (if (number? k) (str path "[" (inc k) "]") (if (= "" path) (str k) (str path "." k))))

(defn- whole? [v] (and (number? v) (zero? (mod v 1))))

(defn problems
  "What keeps `value` (JSON read as data) from being of the type expression `expr` -> [{:path
  :says}], a list's items counted from 1; none where the type says nothing of what it
  holds. An optional field may be left out or null."
  ([types expr value] (if (declared? types expr) (vec (problems types expr value "")) []))
  ([types expr value path]
   (let [{t :type list? :list?} (expression expr)
         bad (fn [& s] [{:path path :says (apply str s)}])]
     (if list?
       (if (sequential? value)
         (mapcat (fn [i v] (problems types t v (at path i))) (range) value)
         (bad "is a list"))
       (let [fields (inherited types t :fields) choices (inherited types t :choices)]
         (cond
           fields
           (if-not (map? value)
             (bad "is an object with " (str/join ", " (map :name fields)))
             (concat
              (mapcat (fn [{n :name ft :type o :optional}]
                        (let [v (get value n)]
                          (cond (some? v) (problems types ft v (at path n))
                                o nil
                                :else [{:path (at path n) :says "is missing"}])))
                      fields)
              (let [known (set (map :name fields))]
                (for [k (sort (map str (keys value))) :when (not (known k))]
                  {:path (at path k) :says (str "is no field of " t)}))))
           choices (when-not (some #(= value (:value %)) choices)
                     (bad "is one of " (str/join ", " (map :value choices))))
           :else (case (inherited types t :base)
                   "string"  (when-not (string? value) (bad "is text"))
                   "integer" (when-not (whole? value) (bad "is a whole number"))
                   "number"  (when-not (number? value) (bad "is a number"))
                   "boolean" (when-not (boolean? value) (bad "is true or false"))
                   nil)))))))

(defn parts
  "Every value inside `value` with the type it is declared to be, itself included ->
  [{:path :type :value}]: what each type's own validators are run on."
  ([types expr value] (vec (parts types expr value "")))
  ([types expr value path]
   (let [{t :type list? :list?} (expression expr)]
     (cond
       (nil? value) nil
       list? (when (sequential? value) (mapcat (fn [i v] (parts types t v (at path i))) (range) value))
       :else (cons {:path path :type t :value value}
                   (when (map? value)
                     (mapcat (fn [{n :name ft :type}] (parts types ft (get value n) (at path n)))
                             (inherited types t :fields))))))))

;; ------------------------------------------------------------------ drawn

(defn- words [n] (str/replace (str/replace (str n) "_" " ") "-" " "))

(defn- capital [s] (if (= "" s) s (str (str/upper-case (subs s 0 1)) (subs s 1))))

(defn in-words "A field's or a slot's name as it is read: planned_pages, Planned pages." [n] (capital (words n)))

(defn- indented [s] (str/replace s "\n" "\n  "))

(defn- empty-value? [v] (or (nil? v) (= "" v) (and (coll? v) (empty? v))))

(defn- scalar? [types expr v]
  (let [{t :type list? :list?} (expression expr)]
    (not (or list? (coll? v) (and t (under? types t "markdown"))))))

(defn as-markdown
  "`value` drawn as Markdown, by its type where `expr` names one and by its own structure
  where it names none: an object its fields in the order the type gives them, each
  under its name; a choice its label; a list a list, or a line where its items are
  links. `opts`: :link, (fn [ref] Markdown) for a value under `reference`; :escape,
  (fn [text] Markdown) for plain text. Fields that hold nothing are left out."
  [types expr value {:keys [link escape] :as opts}]
  (let [{t :type list? :list?} (expression expr)
        choices (when t (inherited types t :choices))
        fields  (when t (inherited types t :fields))]
    (cond
      (empty-value? value) "*none*"
      (sequential? value)
      (let [item (when list? t)]
        (if (and item (under? types item "reference"))
          (str/join ", " (map link value))
          (str/join "\n" (map #(str "- " (indented (as-markdown types item % opts))) value))))
      (map? value)
      (let [known (map :name fields)
            names (concat known (sort (remove (set known) (keys value))))
            type-of (into {} (map (juxt :name :type)) fields)
            shown (for [n names :let [v (get value n)] :when (not (empty-value? v))]
                    (str "**" (escape (in-words n)) "**"
                         (if (or (scalar? types (type-of n) v)
                                 (and (sequential? v) (some-> (expression (type-of n)) :type (->> (#(under? types % "reference"))))))
                           ": " "\n\n")
                         (as-markdown types (type-of n) v opts)))]
        (if (seq shown) (str/join "\n\n" shown) "*none*"))
      choices (escape (or (some #(when (= value (:value %)) (:label %)) choices) (str value)))
      (and t (under? types t "reference")) (link (str value))
      (and t (under? types t "markdown")) (str value)
      :else (escape (str value)))))
