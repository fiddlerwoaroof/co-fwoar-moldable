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

  the first that fits an address taken. A pattern is text with {name} for what
  is caught up to the next slash and {name*} for the rest of the path; `extra`
  gives arguments the row fixes ({:page \"index\"}) and :history \"replace\".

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

(defn compile-routes
  "[[pattern command extra] ...] -> the table ready to read."
  [routes]
  (vec (for [[pattern command extra] routes]
         {:parts   (compile-pattern pattern)
          :command command
          :fixed   (into {} (for [[k v] (dissoc extra :history)] [(name k) v]))
          :history (:history extra)})))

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
  "The route an address's path fits -> {:command :params {name text}}, or nil."
  [table path]
  (some (fn [{:keys [parts command fixed]}]
          (when-let [caught (fits parts path)]
            {:command command :params (merge fixed caught)}))
        table))

(defn own
  "What the route an address's path fits is itself called, among what is being
  shown, where its address is fixed (`own-key`: \"route:ingest\" for a row
  \"/m/ingest\"); nil where the route catches part of the path, has no segment
  to be called by, or no route fits."
  [table path]
  ;; the first route that fits is the one taken, whether or not it has a name
  (first (some (fn [{:keys [parts]}] (when (fits parts path) [(own-key parts)])) table)))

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

(defn path-for
  "The address a command and its arguments ({name value}) are shown at ->
  {:path :history}, or nil when no route is for them: of the rows for the
  command whose fixed arguments are these and whose pattern they fill, the one
  that fixes the most of them — the first of those. So the table read this way
  is the inverse of `match`: a row at an address of its own (\"/m/tickets\",
  fixing {:name \"tickets\"}) is where that screen is shown, though a row that
  catches any name (\"/ui/{name*}\") comes before it and also shows it
  (facts#65006850) — and the address reached by following a link to the
  screen is the one the screen is called by (`own`)."
  [table command args]
  (let [fitting (keep-indexed
                 (fn [i {:keys [parts fixed history] route-command :command}]
                   (when (and (= command route-command)
                              (every? (fn [[k v]] (= v (get args k))) fixed)
                              (every? (fn [part] (or (string? part) (seq (str (get args (:param part)))))) parts))
                     {:order   [(- (count fixed)) i]
                      :path    (apply str (for [part parts]
                                            (if (string? part) part (encode (get args (:param part)) (:rest? part)))))
                      :history history}))
                 table)]
    (when (seq fitting)
      (select-keys (first (sort-by :order fitting)) [:path :history]))))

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
