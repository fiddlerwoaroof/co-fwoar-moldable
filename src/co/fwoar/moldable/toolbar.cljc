(ns co.fwoar.moldable.toolbar
  "The toolbar: the commands of a table that take a place in a bar, as pure
  functions of data. A command says so itself — `:toolbar`, the group it is in,
  with its `:label` (`:short-label` where room is short), `:symbol` and `:order`
  — and every port reads that one declaration: a native port makes its
  platform's toolbar of it, the browser draws the bar here.

  Shared by the server (the :toolbar component draws `items-html`) and the
  browser (the client draws it again, by the same function, when the table in
  force changes), so both draw the same bytes. Plain string code throughout."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.interact :as interact]))

(def frame-group
  "The group a frame's own commands are in (the palette's): the last in a bar,
  so what a document adds comes before what is always there."
  "primary")

(def default-order "A command's place in its group where it says no :order." 50)

(def columns
  "The columns of a toolbar's rows (`rows`), as a component's relation names them."
  ["command" "group" "label" "title" "symbol" "gated" "key" "other-key"])

(defn- title
  "What a command does, with its binding where it has one — both ways a chord is
  written, since what is drawn on the server does not know the reader's keyboard."
  [name cmd]
  (let [doc   (str (or (get cmd "doc") (get cmd "label") name))
        apple (interact/key-label cmd true)
        other (interact/key-label cmd false)]
    (cond (nil? apple)    doc
          (= apple other) (str doc " (" apple ")")
          :else           (str doc " (" apple ", or " other ")"))))

(defn rows
  "The commands of `table` that take a place in a toolbar -> [[command group
  label title symbol gated key other-key] ...] (`columns`): those that name a group
  (\"toolbar\") and are not a view's own (`interact/of-view?`: a view's command
  is run inside its view, and takes no place in the frame). By group — by name,
  the frame's own (`frame-group`) last — and in each by `:order` (50 where none
  is said), then by label: the order a native port's toolbar has them in.
  `label` is the short label where the command has one, else its label, else
  what it does; `gated` says the command has a condition (operations it needs, a
  :when), so whether it applies is known only once the session is; `key` is the
  command's binding as Apple's machines write it and `other-key` as the others
  do (`interact/key-label`), each \"\" where it has none: a bar that draws its
  items says both, since what draws them may not know the reader's keyboard (a
  native port reads the binding of the table itself)."
  [table]
  (->> (for [[n cmd] (get table "commands")
             :let [group (when (map? cmd) (get cmd "toolbar"))]
             :when (and (string? group) (seq group) (not (interact/of-view? cmd)))
             :let [label (str (or (get cmd "short-label") (get cmd "label") (get cmd "doc") n))]]
         [[(if (= group frame-group) 1 0) group (double (or (get cmd "order") default-order)) label (str n)]
          [(str n) group label (title (str n) cmd) (str (or (get cmd "symbol") ""))
           (boolean (or (seq (get cmd "ops")) (get cmd "tested")))
           (str (interact/key-label cmd true)) (str (interact/key-label cmd false))]])
       (sort-by first)
       (mapv second)))

(defn kept
  "Of a toolbar's `rows`, those a bar holds that leaves out the groups `without`
  (groups its frame has another control for) and, where `only` names any, holds
  those groups alone (a bar in several parts: each part its groups)."
  ([rows without] (kept rows without nil))
  ([rows without only]
   (let [out (set (map str without))
         in  (not-empty (set (map str only)))]
     (vec (remove (fn [[_ group]] (or (out group) (and in (not (in group))))) rows)))))

(defn- esc [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(defn items-html
  "A bar's items, drawn: each of `rows` a gadget that runs its command
  (data-command), keyed by the command's name (data-key) and saying its group
  and symbol for a stylesheet; the items of one group are in one box
  (.ui-toolbar-group, role group), in the rows' order, so a stylesheet sets one
  group apart from the next. Every item is there only where its command is
  enabled (data-when-command: the command loop shows and hides it); one whose
  command has a condition comes hidden, and is shown once the session's
  operations and the state's answers say it applies. With `:idle :disabled`
  (a bar whose items keep their places: data-idle=\"disabled\" on what follows
  the rows) an item says no data-when-command and comes shown: the command loop
  draws it disabled where its command does not apply, as it does any gadget.
  An item whose command has a key says it both ways (data-chord-apple,
  data-chord: the rows' `key` and `other-key`), and a stylesheet draws, after
  the label, the one the page says its keyboard is (the client's mark on the
  document's root, data-keys) — nothing until a script is there to hear a key."
  ([rows] (items-html rows nil))
  ([rows {:keys [idle]}]
   (let [stays? (= :disabled idle)]
     (apply str
            (for [items (partition-by second rows)
                  :let [group (second (first items))]]
              (str "<span class=\"ui-toolbar-group\" role=\"group\" data-group=\"" (esc group) "\">"
                   (apply str
                          (for [[command group label title symbol gated key other-key] items]
                            (str "<button type=\"button\" class=\"ui-toolbar-item\" data-key=\"" (esc command) "\""
                                 " data-group=\"" (esc group) "\""
                                 (when (seq symbol) (str " data-symbol=\"" (esc symbol) "\""))
                                 (when-not stays?
                                   (str (when gated " hidden")
                                        " data-when-command=\"" (esc command) "\""))
                                 (when (seq key) (str " data-chord-apple=\"" (esc key) "\""))
                                 (when (seq other-key) (str " data-chord=\"" (esc other-key) "\""))
                                 " title=\"" (esc title) "\""
                                 " data-command=\"[&quot;" (esc command) "&quot;]\">"
                                 (esc label) "</button>")))
                   "</span>"))))))

(defn follower-html
  "What a follower of a toolbar's rows holds, by what its element says
  (`said`: {\"without\" \"only\" \"idle\"}, each as its data- attribute has
  it — group names apart by spaces): the items of the groups it keeps."
  [rows said]
  (let [names (fn [k] (remove str/blank? (str/split (str (get said k)) #" ")))]
    (items-html (kept rows (names "without") (names "only"))
                {:idle (when (= "disabled" (get said "idle")) :disabled)})))
