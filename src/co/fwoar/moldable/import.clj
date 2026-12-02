;; (the mapping of rows to entities of what was wiki.graph.records)
(ns co.fwoar.moldable.import
  "Importing data: the rows of a table — a CSV file, a JSON array of objects — as
  entities of the graph, by a *mapping* that says how. No code per kind of data:
  a new table is a new mapping.

      {\"tables\": [
        {\"file\": \"data/cellar.csv\",
         \"blank\": [\"\", \"Unknown\"],                 values that mean nothing
         \"replace\": {\"Vintage\": {\"1001\": \"NV\"}},     per column, before anything else
         \"entities\": [
           {\"ns\": \"wine\",                            its namespace, which is its type
            \"id\": \"{iWine}\",                         with ns, the ref: wine:5410065
            \"title\": \"{Vintage} {Wine}\",
            \"attrs\": {\":wine/producer\": \"Producer\",
                      \":wine/vintage\": {\"column\": \"Vintage\", \"as\": \"long\"},
                      \":drink/date\": {\"column\": \"Consumed\", \"as\": \"date\", \"format\": \"M/d/yyyy\"},
                      \":drink/wine\": {\"ref\": \"wine:{iWine}\"}}}]}]}

  Where the thing a row mentions has no id of its own — a producer, a region —
  its name is one: `\"slug\": true` on an entity slugs its id, and on a `ref`
  what follows the namespace, so `\"producer:{Producer}\"` is
  producer:stag-s-leap-wine-cellars from every row that names it. `{#}` is the
  row's number, for a table with nothing better to name a row by.

  A row may make several entities (a purchase and the wine bought). Tables are
  read in order and an entity met again is added to: a later table's value for an
  attribute replaces an earlier one's, so the most authoritative table goes last.
  A value that is blank, or cannot be read as what `as` says (long, double, bool,
  date -> ISO), is left out.

  What an entity is *written as* is the application's (`shape`): the attribute
  that names it, how a namespace and an id make a ref, what every entity of a
  namespace is given, the attribute of its title, and how it records where it
  came from. `suggest` proposes a mapping for a table nobody has mapped yet,
  for a person to correct."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import (java.text Normalizer Normalizer$Form)
           (java.time LocalDate)
           (java.time.format DateTimeFormatter)))

;; ------------------------------------------------------------------ reading

(defn parse-csv
  "CSV text (RFC 4180: quoted fields, doubled quotes, line breaks inside quotes)
  -> a vector of rows, each a vector of strings."
  [^String text]
  (let [n (count text)]
    (loop [i 0, field (StringBuilder.), row [], rows [], quoted? false, any? false]
      (if (>= i n)
        (if (or any? (seq row)) (conj rows (conj row (str field))) rows)
        (let [c (.charAt text i)]
          (cond
            quoted?
            (cond
              (and (= c \") (< (inc i) n) (= \" (.charAt text (inc i))))
              (recur (+ i 2) (.append field \") row rows true true)
              (= c \") (recur (inc i) field row rows false true)
              :else    (recur (inc i) (.append field c) row rows true true))
            (= c \")       (recur (inc i) field row rows true true)
            (= c \,)       (recur (inc i) (StringBuilder.) (conj row (str field)) rows false true)
            (= c \return)  (recur (inc i) field row rows false any?)
            (= c \newline) (recur (inc i) (StringBuilder.) []
                                  (if (or any? (seq row)) (conj rows (conj row (str field))) rows)
                                  false false)
            :else          (recur (inc i) (.append field c) row rows false true)))))))

(defn- cell
  "A JSON value as a cell's text, or nil for nothing: a nested value is its JSON."
  [v]
  (cond (nil? v)     nil
        (string? v)  v
        (boolean? v) (str v)
        (integer? v) (str v)
        (number? v)  (let [d (double v)] (if (== d (Math/rint d)) (str (long d)) (str d)))
        :else        (json/write-str v :escape-slash false :escape-unicode false)))

(defn- json-objects
  "The rows a JSON document holds: an array of objects, or — in an object — the
  first value that is one; a lone object is one row."
  [doc]
  (cond
    (sequential? doc) (filter map? doc)
    (map? doc)        (or (some (fn [[_ v]] (when (and (sequential? v) (seq v) (every? map? v)) v)) doc)
                          [doc])
    :else             []))

(defn table
  "A file's text as a table -> {:columns [name ...] :rows [{column text} ...]}:
  CSV (its first row the columns) or JSON (`kind` \"json\": an array of objects,
  the columns their keys in the order first met). opts: :blank (values that
  mean nothing; default [\"\"]) and :replace ({column {value value}}, applied
  first). A blank value is left out of its row; every row has `#`, its number."
  ([text kind] (table text kind nil))
  ([text kind {:keys [blank replace]}]
   (let [blank? (set (or blank [""]))
         clean  (fn [n pairs]
                  (into {"#" (str n)}
                        (for [[col v] pairs
                              :let [v (get-in replace [col v] v)]
                              :when (and (some? v) (not (blank? (str/trim v))))]
                          [col v])))]
     (if (= "json" kind)
       (let [objects (vec (json-objects (json/read-str text)))
             columns (vec (distinct (mapcat keys objects)))]
         {:columns columns
          :rows (vec (map-indexed (fn [i o] (clean (inc i) (for [c columns] [c (cell (get o c))]))) objects))})
       (let [[header & rows] (parse-csv text)
             header (mapv #(str/replace % "﻿" "") header)]
         {:columns header
          :rows (vec (map-indexed (fn [i r] (clean (inc i) (map vector header r))) rows))})))))

(defn kind-of "What a file is, by its name: \"json\" or \"csv\"." [file-name]
  (if (str/ends-with? (str/lower-case (str file-name)) ".json") "json" "csv"))

;; ------------------------------------------------------------------ mapping

(defn slug
  "Text as a ref's id: lower case, accents dropped, anything else a hyphen
  (\"Côtes du Rhône\" -> \"cotes-du-rhone\")."
  [s]
  (-> (Normalizer/normalize (str s) Normalizer$Form/NFD)
      (str/replace #"\p{M}+" "")
      str/lower-case
      (str/replace #"[^a-z0-9]+" "-")
      (str/replace #"^-+|-+$" "")))

(defn- fill
  "A template with {Column} places filled from a row -> text, or nil when a
  column it names has nothing."
  [template row]
  (let [missing (volatile! false)
        out (str/replace template #"\{([^}]+)\}"
                         (fn [[_ col]] (or (get row col) (do (vreset! missing true) ""))))]
    (when-not @missing (str/trim (str/replace out #"\s+" " ")))))

(defn- fill-ref
  "A reference template, ns:{Column}…, filled -> the ref, or nil; with `slug?`
  what follows the namespace is slugged, as the entity's own id is."
  [template row slug?]
  (when-let [filled (fill template row)]
    (if slug?
      (let [[_ ns id] (re-matches #"(?s)([^:]+):(.*)" filled)]
        (when (and ns (seq (slug id))) (str ns ":" (slug id))))
      filled)))

(defn- convert
  "A cell read as its attribute says, or nil where it cannot be."
  [{:strs [as format]} ^String v]
  (try
    (case (or as "string")
      "string" v
      "long"   (Long/parseLong (str/trim v))
      "double" (let [d (Double/parseDouble (str/trim v))]
                 (when-not (or (Double/isNaN d) (Double/isInfinite d)) d))
      "bool"   (case (str/lower-case (str/trim v)) ("true" "yes" "1") true ("false" "no" "0") false nil)
      "date"   (str (LocalDate/parse (str/trim v) (DateTimeFormatter/ofPattern (or format "yyyy-MM-dd")))))
    (catch Exception _ nil)))

(defn- value
  "An attribute's value for a row: a column's cell (a bare string names the
  column), a template, or a reference to another entity (a lookup by `ident`)."
  [spec row ident]
  (cond
    (string? spec)        (get row spec)
    (get spec "ref")      (when-let [ref (fill-ref (get spec "ref") row (get spec "slug"))] [ident ref])
    (get spec "template") (fill (get spec "template") row)
    (get spec "column")   (when-let [v (get row (get spec "column"))] (convert spec v))))

(defn entities
  "The entities of tables that have been read -> [entity ...], JSON-shaped
  transaction data (string keys, in a stable order), one per ref, in the order
  first met. `tables` is [{:rows [{column text} ...] :entities [mapping ...]
  :from x} ...] (a mapping's table with its rows; :from, what it was read
  from). `shape` says what an entity is written as:

    :ident   the attribute that names it (\":node/ref\")
    :ref     (fn [ns id]) -> its ref (default ns:id)
    :always  (fn [ns]) -> [[attr value] ...] every entity of a namespace is given
    :title   the attribute of its title
    :from    (fn [froms]) -> [attr value] recording where it came from (a sorted
             set of the tables' :from), or nil"
  [tables {:keys [ident ref always title from]}]
  (let [ref   (or ref (fn [ns id] (str ns ":" id)))
        order (volatile! [])
        found (volatile! {})  ; ref -> {:keys [attr ...] :vals {attr v} :from #{x}}
        put!  (fn [r kvs src]
                (when-not (contains? @found r) (vswap! order conj r))
                (vswap! found update r
                        (fn [e]
                          (reduce (fn [e [k v]]
                                    (-> e
                                        (update :keys #(if (some #{k} %) % (conj (or % []) k)))
                                        (assoc-in [:vals k] v)))
                                  (cond-> e (some? src) (update :from (fnil conj (sorted-set)) src))
                                  kvs))))]
    (doseq [{:keys [rows] src :from mapped :entities} tables
            row rows
            {:strs [ns id attrs] title-template "title" slug? "slug"} mapped
            :let [row-id (when-let [v (fill id row)] (if slug? (slug v) v))]
            :when (seq row-id)]
      (put! (ref ns row-id)
            (concat (when always (always ns))
                    (when-let [t (and title title-template (fill title-template row))] [[title t]])
                    (for [[a spec] (sort-by key attrs) :let [v (value spec row ident)] :when (some? v)] [a v]))
            src))
    (vec (for [r @order :let [{:keys [keys vals] froms :from} (@found r)]]
           (apply array-map ident r
                  (concat (mapcat (fn [k] [k (vals k)]) keys)
                          (when from (from (or froms (sorted-set))))))))))

(defn attributes
  "The attributes a mapping asserts -> {\":attr\" \"ref\"|\"value\"}."
  [mapping]
  (into (sorted-map)
        (for [t (get mapping "tables")
              e (get t "entities")
              [a spec] (get e "attrs")]
          [a (if (and (map? spec) (get spec "ref")) "ref" "value")])))

;; --------------------------------------------------------------- suggesting

(defn- kind-of-values
  "What a column's values all read as: \"long\", \"double\", \"bool\", \"date\" (ISO), else \"string\"."
  [vals]
  (let [all? (fn [re] (every? #(re-matches re (str/trim %)) vals))]
    (cond (empty? vals)                              "string"
          (all? #"-?\d{1,18}")                       "long"
          (all? #"-?(\d+\.\d*|\.\d+|\d+)([eE][-+]?\d+)?") "double"
          (all? #"(?i)true|false")                   "bool"
          (all? #"\d{4}-\d{2}-\d{2}")                "date"
          :else                                      "string")))

(defn suggest
  "A mapping to start from, for a table (`table`'s) read from `file` -> {\"type\"
  \"id\" (the column that names a row; \"#\", its number, where none does) \"title\"
  (a column, or \"\") \"columns\" [{\"column\" \"attr\" \"as\" \"use\"} ...]}: the type
  from the file's name, the id a column whose values are all there and all
  different (one called id first), the title a column called name, title or
  label, each attribute :<type>/<column>, read as what its values all are."
  [{:keys [columns rows]} file]
  (let [base   (-> (str file) (str/replace #"^.*/" "") (str/replace #"\.[A-Za-z0-9]+$" ""))
        type   (let [s (slug base)] (if (seq s) s "thing"))
        values (fn [c] (keep #(get % c) rows))
        key?   (fn [c] (let [vs (values c)] (and (seq vs) (= (count vs) (count rows)) (apply distinct? vs))))
        named  (fn [names] (first (filter #(contains? names (slug %)) columns)))
        id     (or (when-let [c (named #{"id"})] (when (key? c) c))
                   (first (filter #(and (str/ends-with? (slug %) "id") (key? %)) columns))
                   (first (filter key? columns))
                   "#")
        title  (or (named #{"name" "title" "label"}) "")]
    {"type"    type
     "id"      id
     "title"   title
     "columns" (vec (for [c columns
                          :let [s (slug c)]]
                      {"column" c
                       "attr"   (str ":" type "/" (if (seq s) s "value"))
                       "as"     (kind-of-values (values c))
                       "use"    (not (#{id} c))}))}))

(defn mapping-of
  "What a person settled on (the shape `suggest` gives, corrected) as a mapping
  of `file`: one kind of entity, its id the chosen column's value, slugged."
  [file {:strs [type id title columns]}]
  {"tables"
   [{"file" file
     "entities"
     [(cond-> {"ns"    (let [s (slug type)] (if (seq s) s "thing"))
               "id"    (str "{" (if (seq (str id)) id "#") "}")
               "slug"  true
               "attrs" (into (sorted-map)
                             (for [{:strs [column attr as use]} columns
                                   :when (and use (seq (str attr)))
                                   :let [attr (if (str/starts-with? attr ":") attr (str ":" attr))]]
                               [attr (if (or (nil? as) (= "string" as))
                                       column
                                       {"column" column "as" as})]))}
        (seq (str title)) (assoc "title" (str "{" title "}")))]}]})
