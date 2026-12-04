(ns co.fwoar.moldable.markdown-presentations
  "A Markdown document's parts as presentations (after js-clim's clim-markdown):
  each part a reader can do something with is an object of a type, so what a
  gesture on it does is a translator's to say, in the command table, and every
  port — the browser's HTML, a native drawing of the tree as data — draws the
  same presentations and runs the same translators.

    a heading            heading         its id (what an address points at)
    a code block         code-block      its code
    a table              markdown-table  its header's text
    a link out           link            its address

  Each is a plain value (under the `value` root, `types`), so what applies to
  any entity does not apply to it. A heading, a code block and a table are
  *prose* (\"prose\" true): text a reader reads and selects, so selecting wins
  over any gesture on them — a click that selects is not a click, a finger held
  on them selects, and no translator of the framework's moves them on a click (a
  heading's place is copied from its menu, never scrolled to by clicking it). An application adds its own, resolved before
  these (`attributes`, `presentation-of`): the wiki presents a link to one of
  its pages as the page itself. A code block in a language the dialect draws as
  something else (a query drawn as its result) is not a code block here."
  (:require [clojure.string :as str]
            [co.fwoar.markdown :as md]))

(def types
  "The presentation types of a document's parts: {type [supertype ...]}."
  {:heading [:value] :code-block [:value] :markdown-table [:value] :link [:value]})

(defn- language [info] (md/first-word (md/trim (str info))))

(defn presentation
  "What a node of a parsed document presents -> {\"type\" \"object\" \"value\" true
  \"title\"}, or nil for a node that is markup only. `opts` are the drawing's:
  :heading-id (fn [node] -> id) where a heading carries no :id of its own, and
  :languages, the code blocks' languages drawn as something else."
  [opts [tag attrs :as node]]
  (when (and (vector? node) (map? attrs))
    (case tag
      :h     (let [id (or (:id attrs) (when-let [f (:heading-id opts)] (f node)))]
               (when (seq id)
                 {"type" "heading" "object" id "value" true "prose" true "title" (md/trim (md/text-of node))}))
      :pre   (let [lang (language (:info attrs))]
               (when-not (contains? (set (:languages opts)) lang)
                 {"type" "code-block" "value" true "prose" true
                  ;; without the line ending a block ends with
                 "object" (let [code (str (nth node 2 ""))]
                            (if (str/ends-with? code "\n") (subs code 0 (dec (count code))) code))
                  "title" (if (seq lang) (str lang " code") "code")}))
      :table (let [head (some #(when (and (vector? %) (= :thead (first %))) %) (drop 2 node))
                   text (str/join " · " (map #(md/trim (md/text-of %))
                                             (drop 2 (first (filter vector? (drop 2 head))))))]
               {"type" "markdown-table" "object" text "value" true "prose" true "title" (if (seq text) text "table")})
      :a     (when (seq (:href attrs))
               {"type" "link" "object" (:href attrs) "value" true "title" (md/trim (md/text-of node))})
      nil)))

(defn presentation-of
  "`presentation`, with an application's own resolved first: `own` (fn [opts
  node] -> a presentation or nil)."
  [own]
  (fn [opts node] (or (when own (own opts node)) (presentation opts node))))

(defn html-attributes
  "A presentation as the attributes that make the element drawn for it one, as
  the browser's command loop reads them: [[name value] ...]."
  [{:strs [type object value eid also prose]}]
  (cond-> [["data-pt" type]]
    (seq also) (conj ["data-pisa" (str/join " " also)])
    true       (conj ["data-pobj" (str object)])
    value      (conj ["data-pvalue" "1"])
    eid        (conj ["data-eid" (str eid)])
    prose      (conj ["data-pprose" "1"])))

(defn attributes
  "The drawing's :attributes (co.fwoar.markdown/html): each part that presents
  something drawn as a presentation of it. `own`, as `presentation-of`."
  ([] (attributes nil))
  ([own]
   (let [of (presentation-of own)]
     (fn [opts node] (some-> (of opts node) html-attributes)))))
