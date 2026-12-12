;; see the docstring
(ns co.fwoar.moldable.files
  "The :files gadget: files chosen to be given to a command — dropped on it, or
  chosen with the platform's own chooser. A port holds the files themselves (the
  browser its File objects, co.fwoar.moldable.client; a native port the bytes it
  read) under the gadget's name, its `:as`, and nothing else finds them: what the
  gadget provides is their names, one a line (`:value`, a live relation as a
  :field's text is), so a view that :accepts a command names it in its `:args`,
  and the command's effect asks the port for the files of those names.

  What it holds and what became of it are live relations too, drawn by the
  gadget's own followers: `:files` (each file's name and size, the list under the
  drop target) and `:said` (one line said of them by whatever took them — \"uploading
  …\", \"filed …\"). Nothing in it knows what the files are for: the view that
  `:edits` a \"files\" value (files-chooser) is made of it."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.ui :refer [esc gadget live-name register!]]))

(defn names
  "The names a :files gadget's value holds (one a line), in their order, blank
  lines left out."
  [value]
  (vec (for [line (str/split-lines (str value))
             :let [n (str/trim line)]
             :when (seq n)]
         n)))

(register! :files
  {:kind :control
   :doc "files to give a command: a drop target, and a button that opens the platform's chooser. The files stay with whoever draws it (the browser, a native port), held under its name (:as); it provides their names, one a line (:value), to whatever reads it when a command is issued — an argument of a view that :accepts a command — and draws what it holds (:files) and what was last said of them (:said)"
   :props {:label  {:type :string :doc "what the drop target says (default: Drop files here)"}
           :button {:type :string :doc "the chooser's button (default: Choose files…)"}}
   :provides {:value {:doc "the names of the files held, one a line (read where it is drawn)" :columns ["value"] :live true
                      :rows (fn [_ _ _] [])}
              :files {:doc "the files held: each its name and its size in bytes" :columns ["name" "size"] :live true
                      :rows (fn [_ _ _] [])}
              :said  {:doc "what was last said of the files (by the command that took them)" :columns ["text"] :live true
                      :rows (fn [_ _ _] [])}}
   ;; a gadget of a class of its own: a port draws its drop target and chooser, and
   ;; keeps the files under the live name it says
   :prepare (fn [_ {:keys [label button as]} _]
              {"gadget" (gadget "files"
                                :label (str (or label "Drop files here"))
                                :button (str (or button "Choose files…"))
                                :live (when as (live-name as :value))
                                :list (when as (live-name as :files))
                                :said (when as (live-name as :said)))})
   :html (fn [{{:strs [label button live list said]} "gadget"} _ _ _]
           (str "<div class=\"ui-files\"" (when live (str " data-files=\"" (esc live) "\"")) ">"
                ;; the drop target is the chooser's label: a click or a tap on it chooses,
                ;; and the chooser (out of sight, not out of reach) takes the keyboard's focus
                "<label class=\"ui-files-drop\"><input type=\"file\" multiple class=\"ui-files-input\""
                (when live " data-files-choose") " />"
                "<span class=\"ui-files-hint\">" (esc label) "</span>"
                "<span class=\"ui-button ui-files-choose\">" (esc button) "</span></label>"
                ;; the names held, read as any field's text is
                "<input type=\"hidden\"" (when live (str " data-live=\"" (esc live) "\"")) " value=\"\" />"
                "<ul class=\"ui-files-list mono\""
                (when list (str " data-follows=\"" (esc list) "\" data-rows=\"files\"")) "></ul>"
                "<p class=\"ui-files-said mono\" aria-live=\"polite\""
                (when said (str " data-follows=\"" (esc said) "\" data-rows=\"files-said\"")) "></p>"
                "</div>"))})

(defn list-html
  "What the list under the drop target holds, for the rows of `:files` ([[name
  size] ...]): each file's name and its size."
  [rows]
  (apply str (for [[n size] rows]
               (str "<li>" (esc (str n)) " <span class=\"dim\">"
                    (long (Math/ceil (/ (double (or size 0)) 1024))) " KB</span></li>"))))

(defn said-html
  "What the line under the list holds, for the rows of `:said` ([[text]])."
  [rows]
  (esc (str (ffirst rows))))
