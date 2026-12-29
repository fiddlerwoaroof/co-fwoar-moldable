;; (the files and the drawing of what was wiki.ui-store)
(ns co.fwoar.moldable.store
  "Where an application keeps its moldable UIs, and what answers the client's
  requests for them (the JVM side).

    <dir>/<name>.edn             a UI document
    <dir>/components/<tag>.edn   a composite component, available to every document

  Names and tags are plain ([A-Za-z0-9_-]+), so a name from a request can only
  ever address a file in those two directories. The application says where the
  directory is (`configure!`), and hands a drawing what its capabilities read
  by binding `*given*`. A drawing is kept for the next one, and said to a client by
  its tokens, while what it read is unchanged — the graph, and the texts and
  listings it asked `*given*` for (`versioned`)."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [co.fwoar.moldable.recording :as recording]
            [co.fwoar.moldable.graph :as mg]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.json :as mjson]
            [co.fwoar.moldable.routes :as routes]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.designing]
            [co.fwoar.moldable.files]
            [co.fwoar.moldable.layout]
            [co.fwoar.moldable.progress]
            [co.fwoar.moldable.ui :as ui])
  (:import (java.io File)
           (java.security MessageDigest)))

(defonce ^{:doc "Where the documents are, and how its messages name the application's own files (see `configure!`)."}
  config
  (atom {:dir (fn [] (io/file "ui"))
         :builtin {}
         :builtin-components {}
         :declare-hint "declare it among the graph's types"}))

(defn script-data
  "A value as the text of a page's script data block (`<script type=\"application/json\">`:
  the command table a frame's routes run on, what a page's document says for its script).
  Written by the framework's one writer (co.fwoar.moldable.json: a slash and a character
  beyond ASCII as themselves), and then guarded for where it stands: `</` is written
  `<\\/`, which JSON reads as the same text, so nothing in the value can end the element."
  [x]
  (str/replace (mjson/write x) "</" "<\\/"))

(defn configure!
  "Say where the UIs are kept: `:dir` (fn []) -> the directory (asked each time,
  so it may follow a binding); `:builtin`, documents the application comes with
  ({name EDN-text}: shown and listed where the directory has none of that
  name, and saved there once edited); `:builtin-components`, composite
  components it comes with likewise ({tag-name EDN-text}); and `:declare-hint`, how to declare a type a
  document names that the graph does not have."
  [m]
  (swap! config merge m)
  nil)

(defn- dir ^File [& parts] (apply io/file ((:dir @config)) parts))

(def ^:dynamic *given*
  "What whoever is drawing hands the components' capabilities, merged into
  `render`'s options: for an application's own (a page's text, a search) — each
  made from the request's authority."
  {})

(def name-re #"[A-Za-z0-9_-]+")

(declare print-doc)

(defn view-tag
  "The composite a name of the form view:<tag> stands for (its tag as text), or
  nil: under that name a composite component is read, drawn, designed and saved
  as a document (co.fwoar.moldable.ui/view->doc)."
  [name]
  (second (re-matches #"view:([A-Za-z0-9_-]+)" (str name))))

(defn- edn-files
  "The .edn files directly in a directory under ui/ -> [[name File] ...], sorted."
  [& parts]
  (let [dir ^File (apply dir parts)]
    (sort-by first
             (for [^File f (.listFiles dir)
                   :let [[_ n] (re-matches #"(.+)\.edn" (.getName f))]
                   :when (and n (.isFile f) (re-matches name-re n))]
               [n f]))))

(defn- component-texts
  "The composite components as written -> {tag-name EDN-text}: the directory's,
  and those the application comes with — unless the directory has one by that
  name, or a view that presents the same type under the same title (it is that
  view already: an object should not have two tabs called Facts)."
  []
  (let [own   (into (sorted-map) (for [[n ^File f] (edn-files "components")] [n (slurp f)]))
        said  (set (for [[_ text] own
                         :let [d (try (ui/parse text) (catch Exception _ nil))]
                         :when (and (map? d) (:presents d))]
                     [(:presents d) (:title d)]))
        same? (fn [text] (let [d (try (ui/parse text) (catch Exception _ nil))]
                           (and (map? d) (:presents d) (contains? said [(:presents d) (:title d)]))))]
    (into own (for [[n text] (:builtin-components @config)
                    :when (and (not (contains? own n)) (not (same? text)))]
                [n text]))))

(defn- read-components []
  (reduce (fn [acc [n text]]
            (let [tag  (keyword n)
                  path [:ui/components tag]
                  d    (try (ui/parse text) (catch Exception e e))
                  bad  (if (instance? Exception d)
                         [{:path path :message (ex-message d)}]
                         (seq (ui/check-composite path tag d)))]
              (if bad
                (update acc :problems into bad)
                (assoc-in acc [:components tag] d))))
          {:components {} :problems []}
          (component-texts)))

(defn- read-library []
  ;; each composite's own acceptors are checked among the rest, whether or not a
  ;; document places it: a kind no view edits is a problem of the view that asks for it
  (let [{:keys [components] :as read} (read-components)]
    (update read :problems into
            (mapcat (fn [[tag d]] (ui/check-acceptors [:ui/components tag :layout] (:layout d) components))
                    (sort-by key components)))))

(defonce ^:private library-read
  (atom nil))

(defn- library-stamp
  "What the library is read from, without parsing it: each component file's name and
  text (not its time and size, which may be the same for another text: files replaced
  from git), the application's own components and the code components (a composite may
  not take one's tag)."
  []
  [(into [(str (dir "components"))] (for [[n ^File f] (edn-files "components")] [n (slurp f)]))
   (:builtin-components @config)
   @ui/registry])

(defn library
  "The composite components — those in ui/components/, and the application's own
  -> {:components {tag definition} :problems [...]}; one that cannot be read or
  is malformed is a problem, and is left out. Read again only when a file, the
  application's components or the code components have changed: every drawing
  asks for it."
  []
  (let [stamp (library-stamp)
        [s lib] @library-read]
    (if (and s (= (first s) (first stamp)) (every? true? (map identical? (rest s) (rest stamp))))
      lib
      (let [lib (read-library)]
        (reset! library-read [stamp lib])
        lib))))

(defn library-sources
  "The composite components as written -> {tag-name EDN-text}: what a renderer
  outside the server (the browser's, the browser's renderer) builds its library from."
  []
  (component-texts))

(defn names "The UI documents' names: the directory's, and the application's own." []
  (vec (sort (distinct (concat (map first (edn-files)) (keys (:builtin @config)))))))

(defn source
  "A UI document's EDN text, or nil if there is none by that name."
  [name]
  (cond
    (view-tag name)
    (when-let [text (get (component-texts) (view-tag name))]
      (print-doc (ui/view->doc (keyword (view-tag name)) (ui/parse text))))

    (re-matches name-re (str name))
    (let [f (dir (str name ".edn"))]
      (if (.isFile f) (slurp f) (get (:builtin @config) (str name))))))

(declare frame-document)

(defn- read-doc
  "The UI document called `name` -> the document, or an Exception if its text is
  unreadable; nil if there is none. A document the frame shows is read as it is
  shown: with the command tables of the frame's panes it is put in under its own
  (co.fwoar.moldable.ui/in-frame; facts#55bd55fe)."
  [name]
  (when-let [text (source name)]
    (try (let [doc (ui/parse text)]
           (if (= "shell" name) doc (ui/in-frame doc (frame-document))))
         (catch Exception e e))))

(defn stylesheet
  "The stylesheet the UI documents and composite components need (each width a
  :measure in them gives: co.fwoar.moldable.ui/stylesheet) -> CSS text. Served
  beside the program's own; made again from the files each time it is asked for,
  so a document saved in the designer is drawn by it at once."
  []
  (ui/stylesheet (concat (for [n (names) :let [d (read-doc n)] :when (map? d)] d)
                         (for [[_ text] (component-texts)
                               :let [d (try (ui/parse text) (catch Exception _ nil))]
                               :when (map? d)]
                           d))))

(def ^:private output-cache (ui/make-output-cache))

(defn version
  "What an answer a drawing was given is known by: the SHA-256 of a text, or of data
  as it is written (nil: nothing was answered)."
  [x]
  (when (some? x)
    (let [text (if (string? x)
                 (str "text " x)
                 (binding [*print-length* nil *print-level* nil *print-meta* false *print-namespace-maps* false]
                   (str "data " (pr-str x))))
          d    (.digest (MessageDigest/getInstance "SHA-256") (.getBytes ^String text "UTF-8"))]
      (apply str (for [b d] (format "%02x" (bit-and b 0xff)))))))

(def versioned
  "How what a drawing reads of `*given*` is versioned (co.fwoar.moldable.ui's
  :versioned): a text, a folder's listing, the application's example queries and the
  models that can be asked, by a hash of the answer, asked for again — of the request
  that draws now, so under its authority — before a drawing made with one is reused.
  (The models are a registry read, cheap to ask again; and a pane that offers them is
  kept with what holds it — a model picker in a box no longer makes the box, and all
  around it, be drawn anew each time.) Nothing else is: a search, what is like what,
  the past cost as much to ask again as to draw, so a pane that asked one is drawn
  each time, and says no token."
  {:of #{:text :listing :query-presets :models} :version version})

(defn- in-time
  "A document that says which slot holds a moment (:ui/as-of) is drawn, while the slot
  holds one, over the graph as it was then: what the application gives as :as-of ((fn
  [moment]) -> the snapshot then, cut down to the reader as now), marked with the moment
  (`:as-of`). Where it gives none the renderer refuses the document
  (co.fwoar.moldable.ui/as-of-problems, on every side); where it cannot go back to that
  moment the document draws as why — never over the present instead. -> [snapshot doc]."
  [snapshot doc given]
  (let [held (when (map? doc) (ui/moment doc (ui/state doc (into {} (for [[k v] given] [(keyword k) v])))))
        then (:as-of *given*)]
    (if-not (and held then)
      [snapshot doc]
      (try
        [(assoc (then held) :as-of held) doc]
        (catch clojure.lang.ExceptionInfo e
          [snapshot (ex-info (str "as of " held ": " (ex-message e)) {})])))))

(defn- basis
  "What a drawing of a UI was made over, as text: the graph's snapshot (its build and
  its value: co.fwoar.moldable.ui/snapshot-token — another graph, a fact written, is
  another snapshot), the document's text, the library (`stamp`) and the reader's
  authority. A view of an object drawn apart from the UI (`view`) and kept by the
  client is kept under it (co.fwoar.moldable.kept): while a drawing of the UI says the
  same basis, the view's data is what it was."
  [snapshot text stamp grant]
  (str (hash [(ui/snapshot-token snapshot) (hash text) (hash stamp) (:authority (meta grant))])))

(defn page
  "Draw the UI called `name` over `snapshot` -> {\"name\" \"title\" \"html\"
  \"problems\" \"state\" (the slots it was drawn with) \"table\" (the command table
  its interaction runs on) \"source\"}, or nil if there is none. `given` is the
  state to draw it in ({\"slot\" value}, over the document's initial values);
  `grant` is what its queries may call beyond datascript's built-ins (as
  co.fwoar.moldable.graph/*granted*)."
  [snapshot name given grant]
  (when-let [text (source name)]
    (let [{:keys [components problems]} (library)
          stamp (library-stamp)
          [snapshot doc] (in-time snapshot (read-doc name) given)
          bad? (instance? Exception doc)
          {:keys [title html state regions] found :problems}
          (if bad?
            (let [found [{:path [] :message (ex-message doc)}]]
              {:title name :problems found
               :html (str "<div class=\"ui-root\">" (ui/problems-html found) "</div>")})
            (binding [mg/*granted* (merge mg/*granted* grant)]
              (ui/render snapshot doc (merge *given* {:library components
                                                      :cache output-cache
                                                      :versioned versioned
                                                      :doc-key (hash [name (hash text) stamp])
                                                      :authority (or (:authority (meta grant)) mg/*granted*)
                                                      :state (into {} (for [[k v] given] [(keyword k) v]))}))))
          table (ui/table (if bad? {} doc) (:db snapshot) components)]
      {"name"     name
       "title"    title
       "html"     html
       ;; what the UI drew for named places of the viewer's shell (:region), if any
       "regions"  (or regions {})
       "problems" (vec (for [{:keys [path message]} (concat found (when (seq found) problems))]
                         {"path" (mapv pr-str path) "message" message}))
       "state"    (ui/plain (or state {}))
       "table"    table
       ;; its commands that say :when, answered for the state it was drawn in (and
       ;; one that asks about the object it is given, for what its gadgets give)
       "tested"   {"commands" (if (or bad? (seq found)) {}
                                (ui/enabled-commands snapshot doc state components
                                                     (ui/gadget-objects table [html regions])))}
       ;; what it was drawn over: a view drawn apart from it is kept while this is the same
       "basis"    (basis snapshot text stamp grant)
       "source"   text})))

(defn page-records
  "Draw the UI called `name` into incremental CLIM output records over
  `snapshot`, reusing any subtrees whose tokens in `known-tokens` match."
  ([snapshot name given grant] (page-records snapshot name given grant nil))
  ([snapshot name given grant known-tokens]
   (when-let [text (source name)]
     (let [{:keys [components problems]} (library)
           stamp (library-stamp)
           [snapshot doc] (in-time snapshot (read-doc name) given)
           bad? (instance? Exception doc)
           {:keys [title records state regions] found :problems}
           (if bad?
             (let [found [{:path [] :message (ex-message doc)}]]
               {:title   name
                :problems found
                :records {"uid" "root" "html" (ui/problems-html found)}})
             (binding [mg/*granted* (merge mg/*granted* grant)]
               (ui/render-records snapshot doc
                                  (merge *given* {:library      components
                                                  :cache        output-cache
                                                  :versioned versioned
                                                  :doc-key      (hash [name (hash text) stamp])
                                                  :authority    (or (:authority (meta grant)) mg/*granted*)
                                                  :known-tokens (or known-tokens {})
                                                  :state        (into {} (for [[k v] given] [(keyword k) v]))}))))
           table (ui/table (if bad? {} doc) (:db snapshot) components)]
       {"name"     name
        "title"    title
        "records"  records
        "regions"  (or regions {})
        "problems" (vec (for [{:keys [path message]} (concat found (when (seq found) problems))]
                          {"path" (mapv pr-str path) "message" message}))
        "state"    (ui/plain (or state {}))
        "table"    table
        "tested"   {"commands" (if (or bad? (seq found)) {}
                                 (ui/enabled-commands snapshot doc state components
                                                      (ui/gadget-objects table [records regions])))}
        "basis"    (basis snapshot text stamp grant)}))))

(defn panes
  "The UI called `name` as a pane tree over `snapshot`, for a port that draws it
  natively (co.fwoar.moldable.ui/panes) -> {\"name\" \"title\" \"root\" \"problems\"
  \"state\" \"table\" \"regions\" \"source\"}, or nil if there is none. Takes what
  `page` takes, and is drawn with the same capabilities (*given*); a pane with no
  native form carries the HTML `page` would draw for it. With `known-tokens` ({uid
  token}; {} from a port that keeps panes and holds none yet) its panes say their
  tokens and those the port holds are left out (co.fwoar.moldable.ui/panes), and the
  tree says its \"basis\" (as `page` does): what a view it left pending is kept under."
  ([snapshot name given grant] (panes snapshot name given grant nil))
  ([snapshot name given grant known-tokens]
  (when-let [text (source name)]
    (let [{:keys [components problems]} (library)
          stamp (library-stamp)
          [snapshot doc] (in-time snapshot (read-doc name) given)
          out  (if (instance? Exception doc)
                 {"title" name "state" {} "table" (ui/table {} (:db snapshot)) "regions" {}
                  "problems" [{"path" [] "message" (ex-message doc)}]}
                 (binding [mg/*granted* (merge mg/*granted* grant)]
                   (ui/panes snapshot doc (merge *given* {:library components
                                                         :cache output-cache
                                                         :versioned versioned
                                                         :doc-key (hash [name (hash text) stamp])
                                                         :authority (or (:authority (meta grant)) mg/*granted*)
                                                         :state (into {} (for [[k v] given] [(keyword k) v]))}
                                                 (when known-tokens {:known-tokens known-tokens})))))]
      (cond-> (assoc out "name" name "source" text)
        known-tokens (assoc "basis" (basis snapshot text stamp grant))
        (seq (get out "problems"))
        (update "problems" into (for [{:keys [path message]} problems]
                                  {"path" (mapv pr-str path) "message" message})))))))

(defn- frame-stamp
  "What names the library and the schema a drawing made elsewhere is made with: the
  same exactly while they are."
  [texts schema]
  (str (hash [texts schema])))

(defn view
  "One view of an object, apart from the rest of the UI called `name` (`copy`,
  when given, a designer's working copy in its place) — what an :inspector did not
  work out, asked for when it is chosen (co.fwoar.moldable.ui/view-drawing). Takes
  what `page` takes, and `asked`: {:object (the ref; a plain value marked) :view (the
  view's tag) :type (a plain value's presentation type) :form :draw? :have}. nil
  where there is no such UI, object or view.

  **It answers with the view's data, not its drawing**: what drawing it here read
  (co.fwoar.moldable.cut: \"snapshot\" \"answers\" \"calls\" \"given\"), with the
  document (\"source\") and \"stamp\", which names the \"frame\" it is drawn with
  ({\"library\" {tag text} \"schema\"}) — left out for a caller that says it has
  that one (:have). Whoever asked draws it, with the same code. With :draw?, or
  where what was read is not data, it answers {\"html\"} instead: neither side is
  made to draw. For a port (:form \"pane\") it is the view's pane whose making is
  recorded, and {\"view\"} — the view as the inspector's pane lists it — that is
  answered in its place; what was drawn here is the data's metadata (:drawn), for an
  application that says something more of it."
  [snapshot name copy given grant {:keys [object view type form draw? have]}]
  (let [pane? (= "pane" form)
        answer (fn [made] (if pane? {"view" (:pane made)} {"html" (:html made)}))
        text (if (str/blank? copy) (source name) copy)
        doc  (when text (try (ui/parse text) (catch Exception _ nil)))]
    (when (map? doc)
      (let [{:keys [components]} (library)
            [snapshot doc] (in-time snapshot doc given)
            as    (when (ui/value? object) (some-> (not-empty (str type)) keyword))
            opts  (fn [given*]
                    (merge given* {:library   components
                                   :form      (if pane? :pane :html)
                                   :authority (or (:authority (meta grant)) mg/*granted*)
                                   :state     (into {} (for [[k v] given] [(keyword k) v]))}))]
        (when (map? doc)
          (binding [mg/*granted* (merge mg/*granted* grant)]
            (if draw?
              (some-> (ui/view-drawing snapshot doc (opts *given*) (str object) (str view) as) answer)
              (let [rec (recording/recording snapshot *given*)]
                (when-let [made (ui/view-drawing (:snapshot rec) doc (opts (:given rec)) (str object) (str view) as)]
                  (let [data (recording/data rec)]
                    (if (get data "problem")
                      (answer made)
                      (let [texts (component-texts)
                            stamp (frame-stamp texts (:schema snapshot))]
                        (cond-> (assoc (with-meta data {:drawn (:pane made)}) "source" text "stamp" stamp)
                          (not= stamp have) (assoc "frame" {"library" texts
                                                             "schema"  (:schema snapshot)}))))))))))))))

(defn arg-specs
  "A command's arguments as a port sends them with a request for its sheet — JSON
  text, [[name type] ...], a value that says its kind as [name \"any\" kind], one
  of the attribute another argument names as [name \"any\" {\"of\" argument}]
  (with \"on\", the argument that names the object holding it), one taken from a
  slot as [name type {\"slot\" slot}] — or nil where it sent none or something else."
  [text]
  (let [v (try (some-> (not-empty text) json/read-str) (catch Exception _ nil))]
    (when (and (sequential? v) (seq v)
               (every? #(and (sequential? %) (<= 2 (count %) 3) (every? string? (take 2 %))
                             (or (= 2 (count %))
                                 (string? (nth % 2))
                                 (let [kind (nth % 2)]
                                   (and (map? kind) (every? string? (vals kind))
                                        (or (= ["slot"] (vec (keys kind)))
                                            (and (string? (get kind "of")) (every? #{"of" "on"} (keys kind))))))))
                       v))
      (mapv vec v))))

(defn- asked-in
  "What a sheet's types are read from: the types the UI document called `name`
  declares for itself ({:ui/types …}), or nil where there is no such document or
  it declares none."
  [name]
  (when-let [types (some-> (not-empty (str name)) source
                           (as-> text (try (ui/parse text) (catch Exception _ nil)))
                           :ui/types)]
    (when (map? types) {:ui/types types})))

(defn accept
  "The view that gathers `command`'s arguments, drawn for a sheet -> {\"title\"
  \"html\" \"args\" {argument live-source-name}}, or nil when no view accepts the
  command. `supplied` is the arguments it already has ({\"argument\" value}).
  `asked` may give the command's arguments (:specs [[name type] ...]) and what it
  is called (:doc): then a command no view accepts is asked for in the sheet its
  signature makes (`co.fwoar.moldable.ui/signature-view`), and the answer is not nil.
  It may also name the UI document the command is run in (:ui): a view that
  accepts that document's own command (`:accepts {:command … :ui …}`) is then
  found, and an argument whose type only that document declares (`:ui/types`) is
  asked for as its supertypes there are — by the view that accepts one of them."
  ([snapshot command supplied] (accept snapshot command supplied nil))
  ([snapshot command supplied {:keys [specs ui] cmd-doc :doc}]
  (let [{:keys [components]} (library)]
    (when-let [{:keys [title doc args]}
               (if-let [[tag d] (ui/accepting components command ui)]
                 (ui/accept-view tag d (into {} (for [[k v] supplied] [(keyword k) (interact/plain-value v)])))
                 ;; no view accepts it: the sheet its signature makes
                 (when (seq specs)
                   (ui/signature-view (:db snapshot) (asked-in ui) specs
                                      (into {} (for [[k v] supplied] [(str k) (interact/plain-value v)]))
                                      (or cmd-doc (str command))
                                      ;; a value that says its kind: through the view that edits it
                                      {:library components})))]
      (let [{:keys [html]} (ui/render snapshot doc (merge *given* {
                                                    :library components}))]
        {"title" title "html" html "args" args})))))

(defn accept-panes
  "The view that gathers `command`'s arguments, as a pane tree for a native port's
  sheet -> the tree with \"title\" and \"args\" {argument live-source-name}, or nil
  when no view accepts the command (`co.fwoar.moldable.ui/accept-panes`)."
  ([snapshot command supplied] (accept-panes snapshot command supplied nil))
  ([snapshot command supplied asked]
  (let [{:keys [components]} (library)]
    (ui/accept-panes snapshot components command supplied
                     (cond-> (merge *given* (select-keys asked [:specs :doc :ui]))
                       (asked-in (:ui asked)) (assoc :types (asked-in (:ui asked))))))))

(defn editor
  "The view that edits a kind of value, drawn with the value as it stands (as
  written) -> {\"title\" \"html\" \"value\" (the live source the edited value is
  read from)}, or nil when no view edits that kind."
  [snapshot kind value]
  (let [{:keys [components]} (library)]
    (when-let [[tag d] (ui/editing components kind)]
      (let [{:keys [title doc] live :value} (ui/edit-view tag d value)
            {:keys [html]} (ui/render snapshot doc (merge *given* {
                                                    :library components}))]
        {"title" title "html" html "value" live}))))

(defn editor-panes
  "The view that edits a kind of value, as a pane tree for a native port -> the
  tree with \"title\" and \"value\" (the live source the edited value is read
  from), or nil when no view a port can draw edits that kind
  (`co.fwoar.moldable.ui/edit-panes`)."
  [snapshot kind value]
  (let [{:keys [components]} (library)]
    (ui/edit-panes snapshot components kind value *given*)))

(defn applicable
  "Which of the UI's tested translators apply to which objects (node refs) ->
  {translator-id {ref true | presentation}} (co.fwoar.moldable.ui/applicable), or nil if there
  is no such UI. `source`, when given, is a designer's working copy to ask about
  in place of the saved document. With the `state` the UI is in ({slot value}),
  also which of its commands that say :when apply in it: \"commands\" {name true}."
  ([snapshot name source refs grant] (applicable snapshot name source refs grant nil))
  ([snapshot name source refs grant state]
   (let [doc (if (str/blank? source)
               (read-doc name)
               (try (ui/parse source) (catch Exception _ nil)))]
     (when (map? doc)
       (binding [mg/*granted* (merge mg/*granted* grant)]
         (ui/applicable snapshot doc refs (:components (library)) (when (map? state) state)))))))

(defn listing
  "Every UI document -> [{\"name\" \"title\" \"doc\" \"exemplifies\" [tag ...]} ...]:
  what it is called, what it is for, and the components it is an example of."
  []
  (vec (for [n (names)
             :let [doc (read-doc n)
                   doc (if (map? doc) doc {})]]
         (cond->
          {"name" n
          "title" (if (string? (:ui/title doc)) (:ui/title doc) n)
          "doc" (if (string? (:ui/doc doc)) (:ui/doc doc) "")
          "exemplifies" (if (sequential? (:ui/exemplifies doc))
                          (mapv #(subs (str %) 1) (filter keyword? (:ui/exemplifies doc)))
                          [])}
           (:ui/internal doc) (assoc "internal" true)
           ;; a part of a browser tool (the designer's frame): a native port lists it not
           (ui/browser-only? doc (:components (library))) (assoc "browser" true)
           ;; one the application comes with, which the directory has no file for
           (not (.isFile (dir (str n ".edn")))) (assoc "builtin" true)))))

(defn vocabulary
  "Every component a document here may use (co.fwoar.moldable.ui/vocabulary with the library)."
  []
  (ui/vocabulary (:components (library))))

;; ------------------------------------------------------------------ designing

(def ^:private key-order
  [:ui/title :ui/doc :ui/internal :ui/exemplifies :ui/view :ui/state :ui/as-of :ui/slots :ui/types :ui/sources :ui/commands :ui/translators :ui/tables
   :ui/components :ui/layout])

(defn print-doc
  "A document as EDN text, its keys in the conventional order. (Comments in a
  hand-written file do not survive a designer's save.)"
  [doc]
  (let [ordered (apply array-map (mapcat (fn [k] [k (doc k)])
                                         (concat (filter #(contains? doc %) key-order)
                                                 (remove (set key-order) (keys doc)))))]
    (binding [pprint/*print-right-margin* 100
              pprint/*print-miser-width* nil
              *print-namespace-maps* false]
      ;; pprint ends each map entry with a comma; EDN written by hand has none
      (str/replace (with-out-str (pprint/pprint ordered)) #",(\r?\n)" "$1"))))

(def ^:private composite-key-order
  [:doc :presents :when :title :order :props :example :sources :commands :translators :layout])

(defn print-composite
  "A composite component as EDN text, its keys in the conventional order."
  [d]
  (let [ordered (apply array-map (mapcat (fn [k] [k (d k)])
                                         (concat (filter #(contains? d %) composite-key-order)
                                                 (remove (set composite-key-order) (keys d)))))]
    (binding [pprint/*print-right-margin* 100
              pprint/*print-miser-width* nil
              *print-namespace-maps* false]
      (str/replace (with-out-str (pprint/pprint ordered)) #",(\r?\n)" "$1"))))

(def ^:private set-prop-command
  ;; (the command is the designer's own, in force in the browser while the designer
  ;; is shown — its mode's, which the command loop runs: here it is said so that a
  ;; fragment is a document that names a command it has)
  {:design-set-prop {:doc "Set a property of the selected component"
                     :args [[:property :any] [:value :any]]
                     :do [[:design-set-prop :property :value]]
                     :unlisted true}})

(defn- bare-name
  "A keyword or a keyword's text without its colon."
  [x]
  (let [s (str x)] (if (str/starts-with? s ":") (subs s 1) s)))

(defn- unrooted
  "A drawing's fragment without the root it is drawn in (`ui/render`'s
  `.ui-root`): what goes in a place of the designer's pane."
  [html]
  (let [open "<div class=\"ui-root\">" close "</div>"]
    (if (and (str/starts-with? html open) (str/ends-with? html close))
      (subs html (count open) (- (count html) (count close)))
      html)))

(defn- drawn-each
  "Each property of one node drawn through its `:edit` ({property edit-node}), apart,
  as HTML -> {property html}."
  [snapshot components edits]
  (into {} (for [[prop edit] edits]
             [prop (:html (ui/render snapshot
                                     {:ui/title prop :ui/commands set-prop-command :ui/layout edit}
                                     (merge *given* {:library components})))])))

(defn- panes-each
  "The same as panes, for a port that draws them natively -> {property pane}: one tree
  for the node, whose children are the properties'."
  [snapshot components edits]
  (let [tree (ui/panes snapshot
                       {:ui/title "Properties" :ui/commands set-prop-command :ui/layout (into [:stack] (map second edits))}
                       (merge *given* {:library components :every-view? true}))]
    (zipmap (map first edits) (get-in tree ["root" "children"]))))

(defn- property-editors
  "The properties of a working copy's nodes that are edited by a view — those
  whose component says what kind of value they hold (:is) where a composite
  :edits that kind — each drawn in place through `:edit` -> {path (its indexes
  apart by commas) {property html}}. The fragment is the `:edit` node alone: the
  view found for the kind, given the value as it stands (as written), under a
  wrapper that names the live value and the command a change of it runs —
  `design-set-prop` with the property, the designer's own, which sets it on the
  node selected. So the designer draws no editor and reads no change itself.
  `draw` draws a node's ({property edit-node}) -> {property drawn}; `edited?` says
  which kinds some view edits."
  [draw edited? outline components]
  (let [kinds (into {} (for [{:keys [tag props]} (ui/vocabulary components)]
                         [(name tag) (into {} (for [{:keys [is] prop :name} props
                                                    :when (and (string? is) (edited? is))]
                                                [(name prop) is]))]))
        edit  (fn [kind prop value]
                [:edit (cond-> {:is kind :as (keyword (str "property-" prop))
                                :command [:design-set-prop prop]}
                         (some? value) (assoc :value value))])]
    (into {} (for [{:strs [path tag props]} (tree-seq map? #(get % "children") outline)
                   :let [edited (get kinds tag)]
                   :when (seq edited)]
               [(str/join "," path)
                (draw (for [[prop kind] edited] [prop (edit kind prop (get props prop))]))]))))

(defn- property-fields
  "The properties of a working copy's nodes that no view edits — text, numbers,
  EDN, and the menus of its sources, its slots and the views of a type — each
  drawn as the designer's pane has them, one labelled row (`:property-field`,
  co.fwoar.moldable.designing), through an `:edit` written with that row as its
  view, whose command is `design-set-prop` with the property -> {path {property
  html}}. The row is the pane's as it was drawn in the browser, so a change of
  its value runs the `:edit`'s command and nothing else changes.

  `slot-types` is the draft's (slot name -> what it holds), `table` its command
  table (the types a view's menu is fitted by), `draw` as `property-editors` has it."
  [draw doc outline components edited slot-types table]
  (let [vocab   (ui/vocabulary components)
        specs   (into {} (for [{:keys [tag props]} vocab] [(name tag) props]))
        views   (for [{:keys [tag presents]} vocab :when presents] [(bare-name tag) (bare-name presents)])
        sources (map name (keys (when (map? (:ui/sources doc)) (:ui/sources doc))))
        slots   (map name (keys (when (map? (:ui/state doc)) (:ui/state doc))))
        chain   (fn [t] (interact/ancestors-of table t))
        fits?   (fn [presents holds] (boolean (or (some #{holds} (chain presents)) (some #{presents} (chain holds)))))
        held    (fn [object]
                  ;; the type of what a node's object is, where the document says: the
                  ;; object is [:state slot] and the slot says what it holds (one that
                  ;; holds a sequence — "[entity]" — holds no one object)
                  (let [v (try (edn/read-string (str object)) (catch Exception _ nil))]
                    (when (and (vector? v) (= :state (first v)) (keyword? (second v)))
                      (let [t (get slot-types (name (second v)))]
                        (when-not (and t (str/starts-with? t "[")) t)))))
        row     (fn [p value props]
                  (let [n    (name (:name p))
                        menu (fn [xs] {:input "menu" :blank "—"
                                       :options (mapv (fn [x] [x x]) xs)
                                       :chosen (some #(when (= (str ":" %) value) %) xs)})
                        how  (cond
                               (= "view" (:is p))
                               (let [holds (held (get props "object"))
                                     at    (bare-name value)]
                                 (cond-> {:input "menu" :blank "— the first of its type's —" :chosen at
                                          :options (vec (for [[x presents] views
                                                              :when (or (nil? holds) (= x at) (fits? presents holds))]
                                                          [x (str x " · " presents)]))}
                                   holds (assoc :note (str "views of " holds ", the type of its slot"))))
                               (= :source (:type p)) (menu sources)
                               (= :slot (:type p))   (menu slots)
                               :else {:input (case (:type p) :number "number" :string "text" "edn")
                                      :value (or value "")})]
                    ;; (the value as it stands, on the :edit too: what a port tells a new one by)
                    [:edit (let [held (or (:chosen how) (not-empty (:value how)))]
                             (cond-> {:command [:design-set-prop n]} held (assoc :value (str held))))
                     [:property-field
                      (into {:as (keyword (str "property-" n)) :name n}
                            (remove (comp nil? val))
                            (merge {:doc (:doc p) :required (when (:required p) true)} how))]]))]
    (into {} (for [{:strs [path tag props]} (tree-seq map? #(get % "children") outline)
                   :let [mine (get edited (str/join "," path))
                         ps   (remove #(contains? mine (name (:name %))) (get specs tag))]
                   :when (seq ps)]
               [(str/join "," path)
                (draw (for [p ps :let [n (name (:name p))]]
                        [n (row p (get props n) props)]))]))))

(defn draft
  "A designer's working copy, edited and drawn without being saved: read
  `source` (EDN text), apply `commands` in order (co.fwoar.moldable.ui/edit), and draw the
  result in `state` -> {\"source\" (the new text) \"title\" \"html\" (each node of the
  layout boxed with its path) \"problems\" \"state\" \"table\" \"outline\" \"editors\" {path {property
  html}} (`property-editors`) \"fields\" {path {property html}} (`property-fields`) \"sources\" [{name query inputs}] \"slots\" {name value-text} \"keys\" {commands|translators|types
  EDN-text}}. A command that cannot apply
  leaves the text as it was and says why in \"error\".

  With `form` :panes it is drawn for a port that draws natively: in place of the
  \"html\", \"root\" — the copy's pane tree (`co.fwoar.moldable.ui/panes`), each node of
  the layout saying its \"path\" — and the \"editors\" and \"fields\" are panes (a kind
  of value whose view a port cannot draw is edited in a plain field). The answer says
  so: \"form\" \"panes\"."
  ([snapshot source commands given grant] (draft snapshot source commands given grant nil))
  ([snapshot source commands given grant form]
  (let [{:keys [components problems]} (library)
        before (ui/parse source)
        [doc error] (try [(reduce #(ui/edit %1 components %2) before commands) nil]
                         (catch clojure.lang.ExceptionInfo e [before (ex-message e)]))
        panes? (= :panes form)
        {:keys [title html state root tested] found :problems}
        (binding [mg/*granted* (merge mg/*granted* grant)]
          (let [opts (merge *given* {:library components :state (into {} (for [[k v] given] [(keyword k) v]))})]
            (if panes?
              (let [tree (ui/panes snapshot doc (assoc opts :designing? true))]
                {:title (get tree "title") :root (get tree "root") :state (get tree "state")
                 :tested (get tree "tested") :problems (seq (get tree "problems"))})
              (ui/render snapshot doc (assoc opts :design? true)))))]
    (cond-> {"source"   (print-doc doc)
             "title"    title
             "problems" (vec (for [{:keys [path message] :as problem} (concat found (when (seq found) problems))]
                               ;; (a pane tree's are said already)
                               (if path {"path" (mapv pr-str path) "message" message} problem)))
             "state"    (ui/plain (or state {}))
             "table"    (ui/table doc (:db snapshot) components)
             "tested"   (or tested
                            {"commands" (if (seq found) {}
                                          (ui/enabled-commands snapshot doc state components
                                                               (ui/gadget-objects (ui/table doc (:db snapshot) components) html)))})
             "outline"  (ui/outline doc components)
             "sources"  (vec (for [[k src] (when (map? (:ui/sources doc)) (:ui/sources doc))]
                               {"name" (name k)
                                "query" (ui/format-query (:query src))
                                "inputs" (if (seq (:inputs src)) (pr-str (vec (:inputs src))) "")}))
             "slots"    (into {} (for [[k v] (when (map? (:ui/state doc)) (:ui/state doc))]
                                   [(name k) (if (nil? v) "" (pr-str v))]))
             ;; what each slot is said to hold (a view's object: what the view presents)
             "slot-types" (into (into {} (for [[k t] (ui/slot-types doc)] [(name k) (name t)]))
                                ;; a slot that holds a sequence: its items' type, in brackets
                                (for [[k t] (ui/sequence-slots doc)] [(name k) (str "[" (name t) "]")]))
             ;; (a view document: the type its view presents, which its object slot holds)
             "presents" (when (map? (:ui/view doc)) (some-> (:presents (:ui/view doc)) name))
             ;; the parts of the interaction a designer edits as EDN
             "keys"     (into {} (for [k [:ui/commands :ui/translators :ui/types]]
                                   [(name k) (if (contains? doc k)
                                               (binding [pprint/*print-right-margin* 60]
                                                 (str/trim (with-out-str (pprint/pprint (doc k)))))
                                               "")]))}
      (not panes?) (assoc "html" html)
      panes?       (assoc "form" "panes" "root" root)
      error (assoc "error" error)
      ;; every property of every node, each drawn through :edit: those a view edits
      ;; (by the kind they hold) and the rest, as the pane's labelled rows
      true (as-> out
             (let [outline (get out "outline")
                   draw    (fn [edits] ((if panes? panes-each drawn-each) snapshot components edits))
                   edited? (if panes? #(ui/edited-natively? components %) #(ui/editing components %))
                   editors (if outline
                             (binding [mg/*granted* (merge mg/*granted* grant)]
                               (property-editors draw edited? outline components))
                             {})]
               (assoc out
                      "editors" editors
                      "fields"  (if outline
                                  (binding [mg/*granted* (merge mg/*granted* grant)]
                                    (property-fields (if panes? draw #(update-vals (draw %) unrooted))
                                                     doc outline components editors
                                                     (get out "slot-types") (get out "table")))
                                  {}))))))))

(declare drawn-problems)

(defn- document-warnings
  "A document's warnings (co.fwoar.moldable.ui/warnings): its layout's and those
  of the components it defines for itself."
  [doc]
  (concat (ui/warnings (:ui/layout doc) [:ui/layout])
          (when (map? (:ui/components doc))
            (for [[tag d] (sort-by key (:ui/components doc))
                  p (ui/warnings (:layout d) [:ui/components tag :layout])]
              p))))

(defn saved-file
  "The file a UI document of that name is saved in (a view's: its component's), or a
  failure where it is no name."
  ^File [name]
  (if-let [tag (view-tag name)]
    (dir "components" (str tag ".edn"))
    (if (re-matches name-re (str name))
      (dir (str name ".edn"))
      (throw (ex-info "a UI's name is letters, digits, - and _" {:status 400})))))

(defn save!
  "Write a UI document's text to ui/<name>.edn -> {\"name\" \"problems\" n
  \"warnings\" n}. The text must read as a document; one with problems is saved
  all the same (it draws as their list), since a half-made UI is still worth
  keeping. The warnings (co.fwoar.moldable.ui/warnings: well formed and likely
  not meant) are counted apart, as `check` lists them apart."
  [name source]
  (if-let [tag (view-tag name)]
    ;; a view document is saved as the composite it stands for
    (let [doc  (ui/parse (str source))
          view (ui/doc->view doc)
          f    (saved-file name)
          lib  (dissoc (:components (library)) (keyword tag))]
      (.mkdirs (.getParentFile f))
      (spit f (print-composite view))
      {"name" name
       "problems" (+ (count (ui/check doc lib))
                     (count (ui/check-composite [(keyword tag)] (keyword tag) view)))
       "warnings" (count (ui/warnings (:layout view) [(keyword tag) :layout]))})
    (let [f   (saved-file name)
          doc (ui/parse (str source))]
      (.mkdirs (.getParentFile f))
      (spit f source)
      {"name" name
       "problems" (count (ui/check doc (:components (library))))
       "warnings" (count (document-warnings doc))})))

(defn- presented-types
  "Every presentation type a layout's components are told to give their rows
  (a :presents prop: a type, or one per column)."
  [layout]
  (for [node (tree-seq sequential? seq layout)
        :when (map? node)
        t (let [p (:presents node)] (if (sequential? p) p [p]))
        :when (keyword? t)]
    t))

(defn undeclared-types
  "The types a document or a composite names that nothing declares: not in the
  graph's hierarchy (graph/types.json), nor in the document's own :ui/types."
  [snapshot path d]
  (let [declared (-> #{:command ui/root-type ui/value-root
                       ;; a value a command is given, not an object: an argument's type
                       ;; that is no presentation type ([:why :any])
                       :any}
                     (into (keys (:types ui/global-table)))
                     (into (map keyword (keys (:parents (mg/type-lattice (:db snapshot))))))
                     (into (when (map? (:ui/types d)) (keys (:ui/types d)))))
        used     (concat
                  (for [t (when (sequential? (:ui/translators d)) (:ui/translators d))
                        :when (map? t) k [:from :to] :when (keyword? (k t))]
                    [(k t) "a translator"])
                  (for [[_ c] (when (map? (:ui/commands d)) (:ui/commands d))
                        [_ type] (when (sequential? (:args c)) (:args c))
                        :when (keyword? type)]
                    [type "a command's argument"])
                  (when (keyword? (:presents d)) [[(:presents d) ":presents"]])
                  (for [[_ s] (when (map? (:ui/slots d)) (:ui/slots d))
                        :let [t (when (map? s) (:type s))
                              t (if (and (vector? t) (= 1 (count t))) (first t) t)]
                        :when (keyword? t)]
                    [t "a slot"])
                  (for [t (presented-types (or (:ui/layout d) (:layout d)))] [t "a component's :presents"]))]
    (for [[t where] (distinct used) :when (not (declared t))]
      {:path path :message (str "type " t " (" where ") is not declared: " (:declare-hint @config)
                                (when (:ui/layout d) " or the document's :ui/types"))})))

(defn drawn-problems
  "Draw a well-formed document as a test of it (an example is run, not only
  read): a query that fails is a problem, and so is a subject it names that is
  no component."
  [snapshot doc components]
  (let [{:keys [html]} (ui/render snapshot doc (merge *given* {:library components}))
        known (set (map :tag (ui/vocabulary components)))]
    (concat
     (undeclared-types snapshot [:types] doc)
     (ui/misfit-views doc components (:db snapshot))
     (for [[_ msg] (re-seq #"<span class=\"g-err mono\">query error: ([^<]*)" html)]
       {:path [:drawn] :message (str "a query fails: " msg)})
     (for [tag (:ui/exemplifies doc) :when (not (known tag))]
       {:path [:ui/exemplifies] :message (str "no component " tag)}))))

;; -------------------------------------------------------------- routing
;;
;; The server's half of the :router component: the route table is the frame's
;; (the document `shell`), read as it is saved — so a route added or changed in
;; the designer is the server's from the next request, with no restart.

(def ^:private routed (atom nil)) ; [the frame's text, its compiled table]

(defn routes
  "The frame's route table, compiled (co.fwoar.moldable.routes), or nil where
  there is no frame or it has no :router."
  []
  ;; (the application's own frame, else the one it falls back on: its :frame)
  (when-let [text (or (source "shell") (when-let [f (:frame @config)] (f)))]
    (if (= text (first @routed))
      (second @routed)
      (let [table (some-> (try (ui/parse text) (catch Exception _ nil)) routes/of-document routes/compile-routes)]
        (reset! routed [text table])
        table))))

(defonce ^:private framed (atom nil)) ; [text document]

(defn frame-document
  "The frame's document (the application's `shell`, else its :frame), read once
  for each text it has; nil where there is none or it cannot be read."
  []
  (when-let [text (or (source "shell") (when-let [f (:frame @config)] (f)))]
    (if (= text (first @framed))
      (second @framed)
      (let [doc (try (ui/parse text) (catch Exception _ nil))]
        (reset! framed [text doc])
        doc))))

(defn article-table
  "The command table of a UI the frame shows in its article that has none of its
  own (a script draws it there: the browser's Ask): what the frame's panes hold
  there, over the table every UI has (co.fwoar.moldable.ui/in-frame)."
  [snapshot]
  (ui/table (ui/in-frame {} (frame-document)) (:db snapshot) (:components (library))))

(defn route
  "What an address's path is for, by the frame's route table -> {:command
  :params {name text}}; nil where no route fits it, or there is no table."
  [path]
  (when-let [table (routes)]
    (routes/match table (str path))))

;; ------------------------------------------------------------- digging

(defn attributes
  "What the graph says of one entity, for a designer digging from an object in
  hand toward a query -> {\"ref\" \"title\" \"type\" \"types\" [most specific first]
  \"out\" [{\"attr\" \"kind\" (ref|value) \"doc\" \"count\" \"values\" [up to 5: text, or
  {\"ref\" \"title\"} for an entity]} ...] \"in\" [the same, for what points at it]},
  or nil if nothing has that ref."
  [snapshot ref]
  (let [db (:db snapshot)]
    (when-let [eid (and db (mg/entid db (str ref)))]
      (let [refs      (mg/ref-attrs db)
            sensitive (set (d/q '[:find [?a ...] :where [?s :attr/sensitive true] [?s :attr/ident ?a]] db))
            docs      (into {} (d/q '[:find ?a ?doc :where [?s :attr/ident ?a] [?s :attr/doc ?doc]] db))
            entity    (fn [v] (let [{:keys [ref title]} (mg/describe db v)]
                                (if ref {"ref" ref "title" (or title ref)} (str "entity " v))))
            entry     (fn [a kind vs]
                        {"attr" (str a) "kind" kind "doc" (get docs a "") "count" (count vs)
                         "values" (vec (for [v (take 5 (sort-by str vs))]
                                         (if (= kind "ref") (entity v) (if (string? v) v (pr-str v)))))})
            out       (for [[a datoms] (sort-by (comp str key) (group-by :a (d/datoms db :eavt eid)))
                            :when (and (not= "attr" (namespace a)) (not (sensitive a)))]
                        (entry a (if (refs a) "ref" "value") (map :v datoms)))
            in        (for [[a xs] (sort-by (comp str key)
                                            (group-by first (d/q '[:find ?a ?x :in $ ?e
                                                                   :where [?s :attr/kind "ref"] [?s :attr/ident ?a]
                                                                   (not [?s :attr/sensitive true]) [?x ?a ?e]]
                                                                 db eid)))]
                        (entry a "ref" (map second xs)))
            lattice (mg/type-lattice db)]
        {"ref"   (str ref)
         "title" (or (:title (mg/describe db eid)) (str ref))
         "type"  (mg/primary-type db eid)
         "types" (mg/types-of db lattice eid)
         "out"   (vec out)
         "in"    (vec in)}))))

;; ------------------------------------------------- a model's proposal

(defn look
  "What a query finds, as text for a model deciding what to design: the columns,
  up to 20 rows (an entity as its ref and title), and how many rows there are —
  or why the query cannot be run."
  [snapshot q]
  (try
    (let [db (:db snapshot)
          {:keys [rows info]} (mg/execute db q [])
          cols  (:columns info)
          cell  (fn [i v]
                  (if (and (:entity (get cols i)) (integer? v))
                    (let [{:keys [ref title]} (mg/describe db v)]
                      (if ref (str ref (when (and title (not= title ref)) (str " (" title ")"))) (str "entity " v)))
                    (pr-str v)))]
      (str (str/join " | " (map :name cols)) "\n"
           (str/join "\n" (for [row (take 20 rows)]
                             (str/join " | " (map-indexed cell (if (sequential? row) row [row])))))
           (if (empty? rows)
             ;; said plainly: a model reads an empty table as success
             "\nNOTHING FOUND (0 rows): this query is wrong or too narrow."
             (str "\n(" (count rows) " row(s)" (when (> (count rows) 20) ", the first 20 shown") ")"))))
    (catch Exception e (str "this query cannot be run: " (or (ex-message e) (str e))))))

(defn- amiss
  "What looks wrong in a proposed document that can nonetheless be drawn, as
  text for the model that proposed it and for the reader, or nil: a source it
  added or changed whose query finds nothing (one that takes no input — the
  others depend on the state), and a graph, tree or timeline given a source
  with no entities in its columns."
  [snapshot before after components]
  (let [db    (:db snapshot)
        empty (for [[k src] (:ui/sources after)
                    :when (and (not= src (get-in before [:ui/sources k]))
                               (or (vector? (:query src)) (map? (:query src)))
                               (empty? (:inputs src))
                               (try (empty? (:rows (mg/execute db (mg/print-form (:query src)) [])))
                                    (catch Exception _ false)))]
                (str "the source " k " finds nothing: no row matches its query (an attribute, a type or a value it names may not be in the graph)"))
        drawn (fn [doc] (count (re-seq #"No node-valued columns to draw"
                                       (:html (ui/render snapshot doc (merge *given* {:library components}))))))
        blind (when (> (drawn after) (drawn before))
                ["a graph, tree or timeline is given a source with no entities in its columns: it draws nothing (return the entities themselves, ?e, or node refs)"])
        found (concat empty blind)]
    (when (seq found) (str/join "; " found))))

(defn prompt
  "A model's proposal for a designer's working copy: the commands it answers
  `request` with, and the copy with them applied, drawn as `draft` draws it ->
  the draft's map plus \"commands\", \"model\", and, when its answer could not
  be read or applied, \"error\" and its \"reply\" (the copy is then unchanged).
  `propose` is who asks: (fn [snapshot doc components opts]) -> what
  co.fwoar.moldable.prompt/propose returns — the caller's, closed over the model
  the person chose."
  [snapshot source {:keys [request selected model state history]} grant propose]
  (let [{:keys [components]} (library)
        doc   (ui/parse source)
        {:keys [commands error reply looked advice] after :doc}
        (propose
         snapshot doc components
         {:request request :selected selected :model model :problems (ui/check doc components)
          ;; the designer's earlier requests in this session, and what became of them
          :history history
          ;; the model may look before it designs: a query of its, run with the
          ;; reader's authority, a few rows shown
          :look (when snapshot
                  (fn [q] (binding [mg/*granted* (merge mg/*granted* grant)] (look snapshot q))))
          ;; a proposal is run, not only read: a problem it introduces, or a query
          ;; of its that fails, goes back to the model once
          ;; and one that draws but shows nothing goes back once too; what is still so
          ;; is told to the reader with the proposal
          :advise (when snapshot
                    (fn [after]
                      (binding [mg/*granted* (merge mg/*granted* grant)]
                        (amiss snapshot doc after components))))
          :verify (fn [after]
                    (let [before (set (map :message (ui/check doc components)))
                          found  (remove (comp before :message)
                                         (or (seq (ui/check after components))
                                             (when snapshot
                                               (binding [mg/*granted* (merge mg/*granted* grant)]
                                                 (drawn-problems snapshot after components)))))]
                      (when (seq found)
                        (str/join "; " (for [{:keys [path message]} found]
                                         (str (str/join " " (map pr-str path)) " — " message))))))})
        out   (draft snapshot (if after (print-doc after) source) [] state grant)]
    (cond-> (assoc out "commands" (vec commands) "model" (or model "") "looked" (vec looked))
      advice (assoc "advice" advice)
      error (assoc "error" error "reply" (or reply "")))))

(defn check
  "Every document's and component's problems -> [{:file :path :message} ...]:
  each well-formed document is drawn over `snapshot` as a test (nil: only read),
  and a component with an example is run on it. Among them, marked `:warning`,
  what is well formed and likely not meant (co.fwoar.moldable.ui/warnings): a
  caller counts those apart, for they stop nothing."
  [snapshot]
  (let [{:keys [components problems]} (library)
        where (.getName (dir))]
    (concat
     (for [[tag d] (sort-by key components)
           p (ui/warnings (:layout d) [tag :layout])]
       (assoc p :file (str where "/components")))
     (for [n (names)
           p (try (document-warnings (ui/parse (source n)))
                  (catch Exception _ nil))]
       (assoc p :file (str where "/" n ".edn")))
     (for [p (ui/check-global-table)] (assoc p :file "table"))
     (for [p (ui/check-components)] (assoc p :file "components"))
     (for [p problems] (assoc p :file (str where "/components")))
     (when snapshot
       (for [[tag d] (sort-by key components)
             p (concat (undeclared-types snapshot [tag] d)
                       ;; a component with an example is run on it, as a document is
                       (when (:example d)
                         (let [{:keys [html]} (ui/render snapshot (ui/view->doc tag d)
                                                         {:library (dissoc components tag)})]
                           (for [[_ msg] (re-seq #"<span class=\"g-err mono\">query error: ([^<]*)" html)]
                             {:path [tag :example] :message (str "a query fails on its example: " msg)}))))]
         (assoc p :file (str where "/components"))))
     (for [n (names)
           ;; (as it is shown: with what it inherits from the frame's panes)
           p (try (let [doc (read-doc n)
                        _   (when (instance? Exception doc) (throw doc))
                        ps  (ui/check doc components)]
                    (if (or (seq ps) (nil? snapshot))
                      ps
                      (drawn-problems snapshot doc components)))
                  (catch Exception e [{:path [] :message (ex-message e)}]))]
       (assoc p :file (str where "/" n ".edn"))))))
