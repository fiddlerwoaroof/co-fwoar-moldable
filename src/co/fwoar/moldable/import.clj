;; (the mapping of rows to entities of what was wiki.graph.records)
(ns co.fwoar.moldable.import
  "Importing data: the rows of a table — a CSV file, a JSON array of objects (or
  JSON Lines: an object a line), or
  whatever a plugin's reader makes rows of (`reader!`: the events of a calendar
  file) — as entities of the graph, by a *mapping* that says how. No code per kind of data:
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

  **Several values in one cell.** A cell may hold a list — the composers of a
  concert: a property an iCalendar event repeats, or a comma-separated column.
  `\"each\": \"Column\"` on an attribute's spec makes one value of each (with
  `\"sep\": \",\"` the cell is split there too), so the attribute has many; on
  an entity it makes one entity of each:

      {\"ns\": \"composer\", \"each\": \"Composers\", \"id\": \"{Composers}\", \"slug\": true,
       \"title\": \"{Composers}\"}
      \":concert/composer\": {\"ref\": \"composer:{Composers}\", \"slug\": true, \"each\": \"Composers\"}

  **Lists in JSON.** A JSON value that is a list is such a cell: one value of each
  of its elements. Where the elements are objects, `each` gives each one's fields
  to the spec, named `Column.field`:

      \":issue/blocked-by\": {\"each\": \"dependencies\", \"where\": {\"dependencies.type\": \"blocks\"},
                           \"ref\": \"issue:{dependencies.depends_on_id}\"}

  **Only some rows.** `\"where\": {\"Column\": \"value\"}` (or a list of values; every
  column named must match) on an entity makes it only of the rows that match — a
  file that holds several kinds of thing — and on a spec with `each`, a value only
  of the elements that match.

  A row may make several entities (a purchase and the wine bought). Tables are
  read in order and an entity met again is added to: a later table's value for an
  attribute replaces an earlier one's, so the most authoritative table goes last.
  A value that is blank, or cannot be read as what `as` says (long, double, bool,
  date -> ISO, datetime -> ISO), is left out.

  What an entity is *written as* is the application's (`shape`): the attribute
  that names it, how a namespace and an id make a ref, what every entity of a
  namespace is given, the attribute of its title, and how it records where it
  came from. `suggest` proposes a mapping for a table nobody has mapped yet,
  for a person to correct."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [co.fwoar.moldable.plugin :as plugin])
  (:import (java.text Normalizer Normalizer$Form)
           (java.time LocalDate LocalDateTime OffsetDateTime)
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

(declare many-sep)

(defn- cell
  "A JSON value as a cell's text, or nil for nothing: a list is a cell of several
  values (one of each element), an object its JSON."
  [v]
  (cond (nil? v)        nil
        (string? v)     v
        (boolean? v)    (str v)
        (integer? v)    (str v)
        (number? v)     (let [d (double v)] (if (== d (Math/rint d)) (str (long d)) (str d)))
        (sequential? v) (when-let [vs (seq (keep cell v))] (str/join many-sep vs))
        :else           (json/write-str v :escape-slash false :escape-unicode false)))

(defn- json-documents
  "Every JSON document a text holds, one after another: one, for a JSON file;
  one a line, for JSON Lines."
  [^String text]
  (let [rdr (java.io.PushbackReader. (java.io.StringReader. text) 64)]
    (loop [docs []]
      (let [doc (json/read rdr :eof-error? false :eof-value ::end)]
        (if (= ::end doc) docs (recur (conj docs doc)))))))

(defn- json-objects
  "The rows a JSON document holds: an array of objects, or — in an object — the
  first value that is one; a lone object is one row."
  [doc]
  (cond
    (sequential? doc) (filter map? doc)
    (map? doc)        (or (some (fn [[_ v]] (when (and (sequential? v) (seq v) (every? map? v)) v)) doc)
                          [doc])
    :else             []))

(defn- json-rows
  "The rows a JSON text holds: those of its one document, or — where it holds
  several (JSON Lines) — each document that is an object."
  [text]
  (let [docs (json-documents text)]
    (if (= 1 (count docs))
      (json-objects (first docs))
      (filter map? docs))))

;; A cell that holds several values holds them joined by this (a character no
;; text has): what a file repeats, or lists, is one cell of its row.
(def many-sep "The separator of a cell's several values." "\u001f")

(defn reader!
  "Register a reader for a kind of file, named by its extension (\"ics\"): what a
  plugin does to add a format (co.fwoar.moldable.plugin). `spec`: {:doc and :read
  (fn [text]) -> {:columns [name ...] :rows [[[column text] ...] ...]}} — a row
  its cells in order, a cell of several values holding them joined by `many-sep`."
  [ext {:keys [read] :as spec}]
  (when-not (and (string? ext) (re-matches #"[a-z0-9]+" ext)) (throw (ex-info "a reader is for an extension: letters and digits" {})))
  (when-not (ifn? read) (throw (ex-info (str "the reader for ." ext " has no :read function") {})))
  (plugin/register! :reader ext spec "reader"))

(defn readers "The readers plugins have registered: extension -> spec." []
  (into {} (map (juxt :id identity)) (plugin/registered :reader)))

(defn kinds "The kinds of file there are to import: csv, json, and what plugins read." []
  (into ["csv" "json"] (sort (keys (readers)))))

(defn table
  "A file's text as a table -> {:columns [name ...] :rows [{column text} ...]}:
  CSV (its first row the columns), JSON (`kind` \"json\": an array of objects,
  the columns their keys in the order first met), or what a plugin's reader
  makes of it (`kind` its extension: `reader!`). opts: :blank (values that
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
     (cond
       (contains? (readers) kind)
       (let [{:keys [columns rows]} ((:read ((readers) kind)) text)]
         {:columns (vec columns)
          :rows (vec (map-indexed (fn [i pairs] (clean (inc i) pairs)) rows))})
       (= "json" kind)
       (let [objects (vec (json-rows text))
             columns (vec (distinct (mapcat keys objects)))]
         {:columns columns
          :rows (vec (map-indexed (fn [i o] (clean (inc i) (for [c columns] [c (cell (get o c))]))) objects))})
       :else
       (let [[header & rows] (parse-csv text)
             header (mapv #(str/replace % "﻿" "") header)]
         {:columns header
          :rows (vec (map-indexed (fn [i r] (clean (inc i) (map vector header r))) rows))})))))

(defn kind-of
  "What a file is, by its name: its extension where there is a reader for it
  (\"json\" — and \"jsonl\" or \"ndjson\", which are read as JSON is — or one a
  plugin registered), else \"csv\"."
  [file-name]
  (let [ext (second (re-matches #"(?s).*\.([A-Za-z0-9]+)" (str file-name)))
        ext (some-> ext str/lower-case)]
    (cond (contains? (readers) ext)          ext
          (#{"json" "jsonl" "ndjson"} ext) "json"
          :else                              "csv")))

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

(defn- one
  "A cell as one value: where it holds several, they are read as a list in words."
  [v]
  (when v (str/replace v many-sep ", ")))

(defn- parts
  "The values a cell holds: those a file repeated or listed, each split at `sep` too."
  [row col sep]
  (when-let [v (get row col)]
    (->> (str/split v (re-pattern (str many-sep (when (seq (str sep)) (str "|" (java.util.regex.Pattern/quote (str sep)))))))
         (map str/trim)
         (remove str/blank?)
         distinct)))

(defn- with-part
  "A row with one of the values its cell `col` holds in that cell's place; and,
  where the value is an object (a JSON list of objects), its fields too, each as
  the column `col.field`."
  [row col part]
  (let [fields (when (str/starts-with? part "{")
                 (try (let [o (json/read-str part)] (when (map? o) o)) (catch Exception _ nil)))]
    (into (assoc row col part)
          (for [[k v] fields :let [c (cell v)] :when (some? c)] [(str col "." k) c]))))

(defn- holds?
  "Whether a row is one a `where` asks for: every column it names holds the
  value (or one of the values) it gives. No `where` asks for every row."
  [where row]
  (every? (fn [[col want]]
            (let [v (get row col)]
              (if (sequential? want) (boolean (some #{v} want)) (= v want))))
          where))

(defn- fill
  "A template with {Column} places filled from a row -> text, or nil when a
  column it names has nothing."
  [template row]
  (let [missing (volatile! false)
        out (str/replace template #"\{([^}]+)\}"
                         (fn [[_ col]] (or (one (get row col)) (do (vreset! missing true) ""))))]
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
      "date"   (str (LocalDate/parse (str/trim v) (DateTimeFormatter/ofPattern (or format "yyyy-MM-dd"))))
      ;; a date and time, kept as ISO text: with an offset (or Z) if it has one, local if not
      "datetime" (let [t (str/trim v)]
                   ;; (always with its seconds, so that the text sorts as the times do)
                   (if format
                     (.format DateTimeFormatter/ISO_LOCAL_DATE_TIME (LocalDateTime/parse t (DateTimeFormatter/ofPattern format)))
                     (try (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME (OffsetDateTime/parse t))
                          (catch Exception _
                            (try (.format DateTimeFormatter/ISO_LOCAL_DATE_TIME (LocalDateTime/parse t))
                                 ;; a day with no time (an all-day event among timed ones) is the day
                                 (catch Exception _ (str (LocalDate/parse t)))))))))
    (catch Exception _ nil)))

(defn- value
  "An attribute's value for a row: a column's cell (a bare string names the
  column), a template, or a reference to another entity (a lookup by `ident`)."
  [spec row ident]
  (cond
    (string? spec)        (one (get row spec))
    ;; one value of each the cell holds: the attribute has many
    (get spec "each")     (let [{:strs [each sep where]} spec
                                spec (dissoc spec "each" "sep" "where")
                                vs   (->> (parts row each sep)
                                          (map #(with-part row each %))
                                          (filter #(holds? where %))
                                          (keep #(value spec % ident))
                                          distinct
                                          vec)]
                            (when (seq vs) vs))
    (get spec "ref")      (when-let [ref (fill-ref (get spec "ref") row (get spec "slug"))] [ident ref])
    (get spec "template") (fill (get spec "template") row)
    (get spec "column")   (when-let [v (one (get row (get spec "column")))] (convert spec v))))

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
            {:strs [ns id attrs each sep where] title-template "title" slug? "slug"} mapped
            ;; an entity of each value a cell holds (a composer of each a concert names)
            row (if each (map #(with-part row each %) (parts row each sep)) [row])
            :when (holds? where row)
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

(defn many
  "The attributes a mapping gives several values to (those read with `each`) -> #{\":attr\"}."
  [mapping]
  (into (sorted-set)
        (for [t (get mapping "tables")
              e (get t "entities")
              [a spec] (get e "attrs")
              :when (and (map? spec) (get spec "each"))]
          a)))

;; --------------------------------------------------------------- suggesting

(defn- kind-of-values
  "What a column's values all read as: \"long\", \"double\", \"bool\", \"date\" (ISO),
  \"datetime\" (ISO), else \"string\"."
  [vals]
  (let [vals (mapcat #(str/split % (re-pattern many-sep)) vals)
        all? (fn [re] (every? #(re-matches re (str/trim %)) vals))]
    (cond (empty? vals)                              "string"
          (all? #"-?\d{1,18}")                       "long"
          (all? #"-?(\d+\.\d*|\.\d+|\d+)([eE][-+]?\d+)?") "double"
          (all? #"(?i)true|false")                   "bool"
          (all? #"\d{4}-\d{2}-\d{2}")                "date"
          ;; (days with no time among them — all-day events — are still dates and times)
          (all? #"\d{4}-\d{2}-\d{2}(T\d{2}:\d{2}(:\d{2})?(Z|[-+]\d{2}:\d{2})?)?") "datetime"
          :else                                      "string")))

(defn suggest
  "A mapping to start from, for a table (`table`'s) read from `file` -> {\"type\"
  \"id\" (the column that names a row; \"#\", its number, where none does) \"title\"
  (a column, or \"\") \"columns\" [{\"column\" \"attr\" \"as\" \"of\" \"many\" \"use\"} ...]}:
  the type from the file's name, the id a column whose values are all there and
  all different (one called id or uid first), the title a column called name,
  title, label or summary, each attribute :<type>/<column>, read as what its
  values all are. A column some row has several values in is `many`, and — a
  list of names being a list of things — read as a reference (`as` \"ref\") to
  objects of a type of its own (`of`, from the column's name). An extension
  column (X-CONCERT-VENUE) is named without what all of them begin with (venue).
  What says only how a calendar file was made (DTSTAMP, SEQUENCE, TRANSP) is
  not kept unless asked for."
  [{:keys [columns rows]} file]
  (let [base   (-> (str file) (str/replace #"^.*/" "") (str/replace #"\.[A-Za-z0-9]+$" ""))
        type   (let [s (slug base)] (if (seq s) s "thing"))
        values (fn [c] (keep #(get % c) rows))
        key?   (fn [c] (let [vs (values c)] (and (seq vs) (= (count vs) (count rows)) (apply distinct? vs))))
        named  (fn [names] (first (filter #(contains? names (slug %)) columns)))
        id     (or (when-let [c (named #{"id" "uid"})] (when (key? c) c))
                   (first (filter #(and (str/ends-with? (slug %) "id") (key? %)) columns))
                   (first (filter key? columns))
                   "#")
        title  (or (named #{"name" "title" "label" "summary"}) "")
        ;; what the extension columns (x-…) all begin with, after the x-: left out of their names
        exts   (for [c columns :let [s (slug c)] :when (str/starts-with? s "x-")] (str/split (subs s 2) #"-"))
        common (if (< (count exts) 2)
                 0
                 (count (take-while true? (apply map (fn [& segs] (apply = segs)) (map butlast exts)))))
        short  (fn [c]
                 (let [s (slug c)]
                   (cond (str/starts-with? s "x-") (str/join "-" (drop common (str/split (subs s 2) #"-")))
                         :else s)))
        made?  #{"dtstamp" "sequence" "transp" "created" "last-modified"}]
    {"type"    type
     "id"      id
     "title"   title
     "columns" (vec (for [c columns
                          :let [s     (let [s (short c)] (if (seq s) s "value"))
                                many? (boolean (some #(str/includes? % many-sep) (values c)))
                                as    (kind-of-values (values c))]]
                      {"column" c
                       "attr"   (str ":" type "/" s)
                       "as"     (if (and many? (= "string" as)) "ref" as)
                       "of"     (last (str/split s #"[-.]"))
                       "many"   many?
                       "use"    (not (or (#{id} c) (made? (slug c))))}))}))

(defn mapping-of
  "What a person settled on (the shape `suggest` gives, corrected) as a mapping
  of `file`: one kind of entity, its id the chosen column's value, slugged — and,
  for each column read as a reference (`as` \"ref\"), the kind of entity it
  names (`of`), one made of each name met, called by it. A column marked `many`
  gives its attribute a value of each the cell holds."
  [file {:strs [type id title columns]}]
  (let [kept   (for [{:strs [attr use] :as c} columns
                     :when (and use (seq (str attr)))]
                 (assoc c "attr" (if (str/starts-with? attr ":") attr (str ":" attr))))
        target (fn [{:strs [column of]}] (let [s (slug (if (seq (str of)) of column))] (if (seq s) s "thing")))
        each   (fn [{:strs [column many]} spec] (cond-> spec many (assoc "each" column)))]
    {"tables"
     [{"file" file
       "entities"
       (into
        [(cond-> {"ns"    (let [s (slug type)] (if (seq s) s "thing"))
                  "id"    (str "{" (if (seq (str id)) id "#") "}")
                  "slug"  true
                  "attrs" (into (sorted-map)
                                (for [{:strs [column attr as many] :as c} kept]
                                  [attr (cond
                                          (= "ref" as) (each c {"ref" (str (target c) ":{" column "}") "slug" true})
                                          (and (not many) (or (nil? as) (= "string" as))) column
                                          :else (each c (cond-> {"column" column} (and as (not= "string" as)) (assoc "as" as))))]))}
           (seq (str title)) (assoc "title" (str "{" title "}")))]
        ;; what the references name: an object of each, called by the name
        (for [{:strs [column as] :as c} kept :when (= "ref" as)]
          (each c {"ns" (target c) "id" (str "{" column "}") "slug" true "title" (str "{" column "}")})))}]}))
