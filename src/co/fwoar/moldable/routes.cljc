(ns co.fwoar.moldable.routes
  "The route table, read: which address shows what, and where a command is shown.
  Portable — the browser reads the table to run a command when the address
  changes (co.fwoar.moldable.route), and **the server reads the same table** to
  know what an address is for before any script runs, so a route changed in the
  designer changes what the server answers too, with nothing else to edit.

  The table is the :router component's :routes, in the application's frame
  (ui/shell.edn): rows of [pattern command extra],

    [\"/\"             \"show-home\"]
    [\"/ui/{name*}\"   \"show-ui\"]
    [\"/{page*}\"      \"show-page\"]

  A pattern is text with {name} for what is caught up to the next slash and
  {name*} for the rest of the path; `extra` gives arguments the row fixes
  ({:page \"index\"}) and :history \"replace\".

  A row is chosen by its specificity, both ways (after routedux; facts#71a7880d,
  facts#e641ca8b: \"the point of specificity is to pick the least surprising
  route\"): segment by segment, left to right, an exact segment over a
  parameter, a parameter over the rest of the path ({x*}) — and, of a command's
  arguments, one the row fixes over one it catches. The order rows are written in
  decides only between rows equally specific (`specificity`).

    (match (compile-routes routes) \"/ui/browse\")
    ;=> {:command \"show-ui\" :params {\"name\" \"browse\"}}
    (path-for (compile-routes routes) \"show-ui\" {\"name\" \"browse\"})
    ;=> {:path \"/ui/browse\" :history nil}"
  (:require [clojure.string :as str]
            [co.fwoar.moldable.platform :as platform]))

(defn- index-of [s x from]
  (or (str/index-of s x from) -1))

;; ---------------------------------------------------------------- the table

(defn compile-pattern
  "A pattern -> its parts: text, and {:param name :rest? bool}."
  [pattern]
  (loop [s pattern out []]
    (if (= s "")
      out
      (let [i (index-of s "{" 0)]
        (if (neg? i)
          (conj out s)
          (let [j     (index-of s "}" i)
                inner (subs s (inc i) j)
                rest? (str/ends-with? inner "*")
                out   (cond-> out (pos? i) (conj (subs s 0 i)))]
            (recur (subs s (inc j))
                   (conj out {:param (if rest? (subs inner 0 (dec (count inner))) inner) :rest? rest?}))))))))

(defn- segments
  "What each segment of a pattern (between its slashes, left to right) is:
  :exact (text alone), :param (one {name} in it) or :rest (a {name*})."
  [pattern]
  (vec (for [segment (rest (str/split (str pattern) #"/"))]
         (cond (str/includes? segment "*}") :rest
               (str/includes? segment "{")  :param
               :else                        :exact))))

(defn compile-routes
  "[[pattern command extra] ...] -> the table ready to read."
  [routes]
  (vec (for [[i [pattern command extra]] (map-indexed vector routes)]
         {:parts    (compile-pattern pattern)
          :segments (segments pattern)
          :order    i
          :command  command
          :fixed    (into {} (for [[k v] (dissoc extra :history)] [(name k) v]))
          :history  (:history extra)})))

;; ------------------------------------------------------------ specificity
;;
;; One measure, both ways. What a row decides is a sequence of marks: of an
;; address, its segments left to right; of a command's arguments, each argument —
;; fixed by the row, caught by a {name}, caught by a {name*}, or not carried at
;; all — the most decided first. Two sequences are compared mark by mark, the
;; first that differs deciding; where one ends, its end counts between an exact
;; mark and a parameter (routedux's \"/user/me/update\", \"/user/me\",
;; \"/user/me/:view\", \"/user/:id/update\", \"/user/:id/:view\").

(def ^:private rank {:exact 0 :end 1 :param 2 :rest 3 :absent 4})

(defn- compare-marks
  "Negative where marks `a` are the more specific, positive where `b` are, 0 where
  they are as specific."
  [a b]
  (loop [[x & xs] (conj (vec a) :end) [y & ys] (conj (vec b) :end)]
    (let [c (compare (rank x) (rank y))]
      (if (or (not (zero? c)) (= :end x)) c (recur xs ys)))))

(defn- arguments
  "What a row does with each of these arguments, the most decided first: :exact
  where it fixes it, :param or :rest where its pattern catches it, :absent where
  the address it gives does not carry it."
  [{:keys [parts fixed]} names]
  (let [caught (into {} (for [part parts :when (map? part)] [(:param part) (if (:rest? part) :rest :param)]))]
    (sort-by rank (for [n names]
                    (cond (contains? fixed n) :exact
                          (contains? caught n) (caught n)
                          :else :absent)))))

(defn specificity
  "How specific a row is, for what is read: an address (`:address`, its segments
  compared first, then what it does with the arguments it gives) or a command's
  arguments, by their names (`:arguments`, what it does with them first, then its
  segments) -> a comparator's key; of two rows, the lesser by `compare-specificity`
  is the more specific, and of rows equally specific the one written first."
  [row reading names]
  (let [address   (:segments row)
        arguments (arguments row names)]
    {:marks (if (= :address reading) [address arguments] [arguments address])
     :order (:order row 0)}))

(defn compare-specificity
  "Negative where specificity `a` is the greater (the row to take), positive where `b` is."
  [a b]
  (let [[a1 a2] (:marks a) [b1 b2] (:marks b)
        c (compare-marks a1 b1)]
    (if (zero? c)
      (let [c (compare-marks a2 b2)] (if (zero? c) (compare (:order a) (:order b)) c))
      c)))

(defn- most-specific
  "Of candidates [specificity x], the x of the most specific; nil where there are none."
  [candidates]
  (when (seq candidates)
    (second (first (sort-by first compare-specificity candidates)))))

(defn- fits
  "What a route's pattern catches of a path -> {name text}, or nil."
  [parts path]
  (loop [parts parts at 0 caught {}]
    (if-let [part (first parts)]
      (if (string? part)
        (when (str/starts-with? (subs path at) part)
          (recur (rest parts) (+ at (count part)) caught))
        (let [end (if (:rest? part)
                    (count path)
                    (let [i (index-of path "/" at)] (if (neg? i) (count path) i)))]
          (when (> end at)
            (recur (rest parts) end (assoc caught (:param part) (subs path at end))))))
      (when (= at (count path)) caught))))

(defn- own-key
  "What a route at a fixed address is called among what is being shown: for a
  pattern that catches nothing (no {…} part), \"route:<its last segment>\" —
  \"/m/ingest\" is \"route:ingest\" — and nil for any other, and for one with no
  segment to be called by (\"/\")."
  [parts]
  (when (every? string? parts)
    (let [segment (last (remove #(= "" %) (str/split (apply str parts) #"/")))]
      (when (seq segment) (str "route:" segment)))))

(defn match
  "The route an address's path fits -> {:command :params {name text}}, or nil: of
  the rows it fits, the most specific (`specificity`, reading the address: an
  exact segment over a parameter, left to right), not the first written — \"/m/x\"
  over \"/{page*}\" wherever either is written."
  [table path]
  (most-specific
   (for [{:keys [parts command fixed] :as row} table
         :let [caught (fits parts path)]
         :when caught
         :let [params (merge fixed caught)]]
     [(specificity row :address (keys params)) {:command command :params params}])))

(declare row-for)

(defn own
  "What is shown at an address is itself called, among what is being shown, where
  the screen has an address of its own: the route of the command and arguments
  the address runs (`match`), read back to its row as `path-for` reads it — the
  most specific — and that row's `own-key` (\"route:tickets\" for a row
  \"/m/tickets\" fixing {:name \"tickets\"}). So a typed or old \"/ui/tickets\",
  which shows the same screen, is called \"route:tickets\" too: what is shown
  decides, not the pattern the text happened to fit (facts#71a7880d,
  facts#e641ca8b), and the address stays as it was typed. nil where that row
  catches part of the path, has no segment to be called by, or no route fits."
  [table path]
  (when-let [{:keys [command params]} (match table path)]
    (some-> (row-for table command params) :parts own-key)))

(defn component
  "Text as one component of an address — a part of its path between slashes, a query's
  name or value, a fragment — as encodeURIComponent writes it, but with `:` left as it
  is (facts#bd34bce8): a namespaced ref reads `ticket:4c33258d` in the address bar, never
  `ticket%3A4c33258d`. Everything else that must be escaped is. (`:` is a character of a
  path's segment, a query and a fragment, RFC 3986; only a relative address's first
  segment may not hold one, and every address built here begins with `/`.) Reading one
  back (`platform/decode-component`) still reads `%3A` as `:`, as old links have it."
  [s]
  (str/replace (platform/encode-component s) "%3A" ":"))

(defn- encode
  "A caught value as it is written in an address: each part between slashes
  encoded (`component`)."
  [v rest?]
  (if rest?
    (str/join "/" (map component (str/split (str v) #"/")))
    (component (str v))))

(defn- row-for
  "The row a command and its arguments are shown at (`path-for`), or nil."
  [table command args]
  (most-specific
   (for [{:keys [parts fixed] route-command :command :as row} table
         :when (and (= command route-command)
                    (every? (fn [[k v]] (= v (get args k))) fixed)
                    (every? (fn [part] (or (string? part) (seq (str (get args (:param part)))))) parts))]
     [(specificity row :arguments (keys args)) row])))

(defn path-for
  "The address a command and its arguments ({name value}) are shown at ->
  {:path :history}, or nil when no route is for them: of the rows for the
  command whose fixed arguments are these and whose pattern they fill, the most
  specific (`specificity`, reading the arguments: one the row fixes over one its
  pattern catches, then the row's segments) — the measure `match` reads an
  address by. So the table read this way is the inverse of `match`: a row at an
  address of its own (\"/m/tickets\", fixing {:name \"tickets\"}) is where that
  screen is shown, wherever a row that catches any name (\"/ui/{name*}\") is
  written (facts#65006850, facts#e641ca8b) — and the address reached by
  following a link to the screen is the one the screen is called by (`own`)."
  [table command args]
  (when-let [{:keys [parts history]} (row-for table command args)]
    {:path    (apply str (for [part parts]
                           (if (string? part) part (encode (get args (:param part)) (:rest? part)))))
     :history history}))

;; ------------------------------------------------ the designer's address

(defn design-query
  "The query of the designer's address for a view, with `object` in hand:
  ?design=1&object=…, and for a new view of the kind `presents` (nil: the view
  is one there is) &presents=…&first=prompt — it begins by being asked what the
  view should show. One address, said once: the inspector's links, the browser's
  `design` effect and the one a native port's core hands it all have it."
  [object presents]
  (str "?design=1&object=" (component (str object))
       (when (seq (str presents))
         (str "&presents=" (component (str presents)) "&first=prompt"))))

(defn design-address
  "Where a view is designed in an application served at the root: /ui/view:<tag>
  and `design-query` (the browser's host says its own for the path)."
  [view object presents]
  (str "/ui/view:" (component (str view)) (design-query object presents)))

;; ------------------------------------------------ what is being shown

(defn current-rows
  "The router's live data — what is being shown — as rows [key kind path]: given
  {\"route\" (what the route the address fits is called, where its address is
  fixed: `own`) \"ref\" (the page shown) \"part\" (the part of the
  application it belongs to) \"kind\" \"name\" (a UI's, where kind is \"ui\")
  \"path\"}, any of them nil, a row keyed by the route's own name, one by the
  page's ref, one keyed \"ui:<name>\" where a UI is shown (the list of UIs is
  \"ui:\"), and one keyed \"route:<part>\" — in that order, the most particular
  first, each key once. Whatever follows the router marks its own row by these
  keys — where it has several of them, the first: the browser's router publishes
  them (co.fwoar.moldable.route/current!), and a native port's core says the same
  (co.fwoar.moldable-native.loop/current)."
  [{:strs [route ref part kind name path]}]
  (let [rows (cond-> []
               (seq route)   (conj [route kind path])
               (seq ref)     (conj [ref kind path])
               (= "ui" kind) (conj [(str "ui:" name) "ui" nil])
               (seq part)    (conj [(str "route:" part) kind path]))]
    (first (reduce (fn [[out seen] [k :as row]]
                     (if (seen k) [out seen] [(conj out row) (conj seen k)]))
                   [[] #{}] rows))))

;; ------------------------------------------------- the table of a document

(defn of-document
  "The route table a document's layout holds — the :routes of its :router — or
  nil where it has none."
  [doc]
  (some (fn [node]
          (when (and (vector? node) (= :router (first node)) (map? (second node)))
            (:routes (second node))))
        (tree-seq vector? seq (:ui/layout doc))))
