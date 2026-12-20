(ns co.fwoar.moldable.working-copy-test
  "The designer as a pure function (co.fwoar.moldable.working-copy): what each command
  leaves and asks for, its history, a model's proposals, saving, digging, the rules of
  a drop. The store here is a few lines: it applies the edit commands with the
  framework's own (co.fwoar.moldable.ui/edit) and answers as POST ui-draft does."
  (:require #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.designing :as designing]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.ui :as ui]
            [co.fwoar.moldable.working-copy :as copy]))

;; ------------------------------------------------------------------- a store

(defn- draft
  "What the store answers for a text with commands applied."
  [{:strs [source commands]}]
  (let [before (edn/read-string source)]
    (try
      (let [doc (reduce #(ui/edit %1 {} %2) before commands)]
        {"source"   (pr-str doc)
         "outline"  (ui/outline doc {})
         "problems" (if (:ui/amiss doc) [{"path" [":ui/amiss"] "message" "amiss"}] [])
         "sources"  (vec (for [[k {:keys [query inputs]}] (:ui/sources doc)]
                           {"name" (name k) "query" (pr-str query) "inputs" (if inputs (pr-str inputs) "")}))
         "slots"    (into {} (for [[k v] (:ui/state doc)] [(name k) (if (nil? v) "" (pr-str v))]))
         "html"     (str "drawn " (pr-str (:ui/layout doc)))})
      (catch #?(:clj Exception :cljs :default) e {"error" (ex-message e) "source" source}))))

(defn- answered
  "What each request is answered: `with`, a path to (fn [body]), over the store's own."
  [with path body]
  (if-let [f (get (merge {"ui-draft" (fn [b] {"answer" (draft b)})
                          "ui-save"  (fn [_] {"answer" {}})}
                         with)
                  path)]
    (f body)
    {"failed" (str "nothing answers " path)}))

(defn- play
  "Run commands one after another, as a port does: every request answered before the
  next, every other effect kept in order -> the last state, with the effects of them
  all under :done and the requests under :posts."
  ([state commands] (play state commands {}))
  ([state commands with]
   (loop [state state todo (vec commands) out [] posts []]
     (if-let [command (first todo)]
       (let [{s "state" effects "effects" :as ran} (copy/run state command)
             asked (filter #(= "post" (first %)) effects)]
         (is (not (contains? ran "unknown")) (str "no command " (first command)))
         (recur s
                (into (vec (for [[_ path body reply] asked] (conj reply (answered with path body)))) (rest todo))
                (into out (remove #(= "post" (first %))) effects)
                (into posts (map (fn [[_ path body]] [path body])) asked)))
       (assoc state :done out :posts posts)))))

(defn- state-of [m] (dissoc m :done :posts))
(defn- layout [state] (:ui/layout (edn/read-string (get state "source"))))
(defn- doc [state] (edn/read-string (get state "source")))
(defn- frame [state k] (get-in state ["frame" k]))

(def vocab
  [{"tag" ":stack" "kind" ":container"} {"tag" ":row" "kind" ":container"}
   {"tag" ":text" "kind" ":text"}
   {"tag" ":table" "kind" ":view" "props" [{"name" ":title" "type" ":string"} {"name" ":rows" "type" ":number"}]}])

(def text
  (pr-str {:ui/title "t"
           :ui/state {:who "p:1"}
           :ui/sources {:people {:query '[:find ?p :where [?p :person/name]]}}
           :ui/layout [:stack [:text "one"] [:row [:text "two"] [:text "three"]]]}))

(defn- opened
  ([] (opened {}))
  ([with]
   (state-of (play (copy/opened "zz" (merge {"params" {} "saved" text "vocab" vocab "can-save" true "close" "/ui/zz"
                                             "frame" {"pane" "node" "left" true "right" true}}
                                            with))
                   [["open"]]))))

(defn- selecting [state path] (assoc-in state ["frame" "selected"] path))

;; -------------------------------------------------------------------- opening

(deftest opening-the-designer
  (testing "an untouched document opens as saved, however the server prints it"
    (let [s (opened {"saved" (str " " text)})]
      (is (= "saved" (frame s "status")))
      (is (false? (copy/dirty? s)))
      (is (= [] (get s "undo")) "opening is no step of the history")))
  (testing "a new one starts from a skeleton, and is not saved"
    (let [s (opened {"saved" nil})]
      (is (= "unsaved changes" (frame s "status")))
      (is (str/includes? (get s "source") "A new screen."))
      (is (= {"designer-try" true "designer-hide-outline" true "designer-hide-properties" true "designer-save" true}
             (copy/holds s)))))
  (testing "a new view starts on the object in hand; one there is, is drawn on it and unchanged"
    (is (= {:object "p:1"} (:ui/state (doc (copy/opened "view:card" {"params" {"object" "p:1" "presents" "person"}})))))
    (let [s (copy/opened "view:card" {"params" {"object" "p:2"} "saved" text})]
      (is (= {"object" "p:2"} (get s "given")))
      (is (= {"object" "p:2"} (-> (copy/run s ["open"]) (get-in ["effects" 0 2 "state"]))) "what it is drawn in")
      (is (= "view · card" (:name (copy/frame-state s))))))
  (testing "the state is plain data"
    (is (= (opened) (edn/read-string (pr-str (opened)))))))

;; ------------------------------------------------------------------ the table

(deftest the-command-table-and-what-runs-it
  (testing "every command either sets the frame's state or is one `run` knows, with the arguments it says"
    (doseq [[name {:strs [args do]}] copy/commands]
      (if (some #{name} copy/own)
        (is (= [(into [name] (map first args))] do) name)
        (is (every? #(= "set" (first %)) do) name))))
  (testing "a command it does not know"
    (is (= {"unknown" "design-nothing"} (copy/run (opened) ["design-nothing"]))))
  (testing "what it answers: as a port's command loop does"
    (let [s (selecting (opened) "0")]
      (is (= #{"state" "changed" "effects"} (set (keys (copy/run s ["design-remove"])))))
      (is (false? (get (copy/run s ["designer-undo"]) "changed")) "nothing to undo")
      (is (= [] (get (copy/run s ["designer-undo"]) "effects")))))
  (testing "an argument as any command loop gives it: itself, a tagged value, a presentation"
    (doseq [x ["table" {"value" "table"} {:object "table" :value? true} {"object" "table" "type" "component"}]]
      (is (= ["add-node" [] nil "table"] (-> (copy/run (opened) ["design-add" x]) (get-in ["effects" 0 2 "commands" 0])))))))

;; ------------------------------------------------------------------ the edits

(deftest placing-and-moving-components
  (let [s (opened)]
    (testing "into the selected container, else after the selected node, else at the end; what was added is selected"
      (let [end   (play s [["design-add" "table"]])
            in    (play (selecting s "1") [["design-add" "table"]])
            after (play (selecting s "0") [["design-add" "table"]])]
        (is (= [:stack [:text "one"] [:row [:text "two"] [:text "three"]] [:table {:source :people}]] (layout end)))
        (is (= ["2" "node"] [(frame end "selected") (frame end "pane")]))
        (is (= "1,2" (frame in "selected")))
        (is (= [:table {:source :people}] (nth (layout after) 2)))
        (is (= "1" (frame after "selected")))
        (is (= [["draw"]] (:done end)) "drawn once")))
    (testing "among its siblings: the selection follows; past either end, nothing"
      (let [down (play (selecting s "0") [["design-move" 1]])]
        (is (= [:stack [:row [:text "two"] [:text "three"]] [:text "one"]] (layout down)))
        (is (= "1" (frame down "selected")))
        (is (= (layout s) (layout (play (state-of down) [["design-move" "-1"]]))) "as text, as a port may give it")
        (is (= [] (:posts (play (state-of down) [["design-move" 1]]))))
        (is (= [] (:posts (play (selecting s "") [["design-move" 1]]))) "the root stays")
        (is (= [] (:posts (play s [["design-move" 1]]))) "nothing is selected")))
    (testing "out of its container, into a new one, away"
      (let [out (play (selecting s "1,0") [["design-move-out"]])]
        (is (= [:stack [:text "one"] [:row [:text "three"]] [:text "two"]] (layout out)))
        (is (= "2" (frame out "selected")))
        (is (= [] (:posts (play (selecting s "0") [["design-move-out"]]))) "there is nothing to leave"))
      (let [in (play (selecting s "0") [["design-wrap" "row"]])]
        (is (= [:row [:text "one"]] (second (layout in))))
        (is (= "0,0" (frame in "selected"))))
      (let [gone (play (selecting s "0") [["design-remove"]])]
        (is (= [:stack [:row [:text "two"] [:text "three"]]] (layout gone)))
        (is (nil? (frame gone "selected")))))
    (testing "a node that an edit takes away is no longer selected"
      (is (nil? (frame (play (selecting s "1,1") [["design-edn-apply" "{:ui/layout [:stack]}"]]) "selected"))))))

(deftest properties-and-text
  (let [s (selecting (state-of (play (opened) [["design-add" "table"]])) "2")
        sent (fn [& command] (get-in (copy/run s (vec command)) ["effects" 0 2 "commands" 0]))]
    (is (= ["set-prop" [2] "title" "People"] (sent "design-set-prop" "title" "People")))
    (is (= ["set-prop" [2] "title" "3"] (sent "design-set-prop" "title" "3")) "text, where the property is text")
    (is (= ["set-prop" [2] "rows" 3] (sent "design-set-prop" "rows" "3")) "a number where the property is one")
    (is (= ["set-prop" [2] "title" nil] (sent "design-set-prop" "title" "")) "nothing typed clears it")
    (is (= {:source :people :title "People"} (second (last (layout (play s [["design-set-prop" "title" {"value" "People"}]]))))))
    (is (= [] (:posts (play (selecting s nil) [["design-set-prop" "title" "x"]]))) "nothing is selected")
    (is (= [:text "a" "b"] (second (layout (play (selecting s "0") [["design-set-text" "a\n\nb"]])))) "one string a line")))

(deftest sources-slots-and-the-text
  (let [s (opened)]
    (testing "a source: what the pane holds, given"
      (let [a (play s [["design-source-apply" " born " "[:find ?y :where [_ :person/born ?y]]" ""]])]
        (is (= '[:find ?y :where [_ :person/born ?y]] (get-in (doc a) [:ui/sources :born :query])))
        (is (= "born" (frame a "shown")))
        (is (= [:people] (keys (:ui/sources (doc (play (state-of a) [["design-source-remove"]])))))
            "the source shown is the one removed")
        (is (nil? (frame (play (state-of a) [["design-source-remove"]]) "shown")))))
    (testing "run: only one with no inputs has anything to run on"
      (is (= [["run-source" "[:find ?x]"]] (:done (play s [["design-source-run" " [:find ?x] " ""]]))))
      (is (= [["source-fed"]] (:done (play s [["design-source-run" "[:find ?x]" "[[:state :who]]"]]))))
      (is (= [] (:done (play s [["design-source-run" " " ""]])))))
    (testing "slots, and the parts of the interaction"
      (is (= {:who "p:1" :what nil} (:ui/state (doc (play s [["design-slot-add" " what "]])))))
      (is (= {} (:ui/state (doc (play s [["design-slot-remove" "who"]])))))
      (is (= {:who "p:9"} (:ui/state (doc (play s [["design-slot-value" "who" "p:9"]])))))
      (is (= {:who {:type :person}} (:ui/slots (doc (play s [["design-slot-type" "who" "person"]])))))
      (is (= {:year {:isa :value}} (:ui/types (doc (play s [["design-key" "types" "{:year {:isa :value}}"]])))))
      (is (= [] (:posts (play s [["design-slot-example" "who"]]))) "no object in hand")
      (is (= {:who "p:2"} (:ui/state (doc (play (assoc s "given" {"who" "p:2"}) [["design-slot-example" "who"]]))))))
    (testing "the whole text; one that cannot be read changes nothing and says why"
      (is (= {:ui/title "new"} (doc (play s [["design-edn-apply" "{:ui/title \"new\"}"]]))))
      (let [bad (play s [["design-edn-apply" "[not a document"]])]
        (is (= (get s "source") (get bad "source")))
        (is (str/starts-with? (frame bad "status") "not readable as EDN"))
        (is (true? (frame bad "bad")))
        (is (= [["draw-frame"]] (:done bad)))
        (is (= [] (get bad "undo")))))
    (testing "what is amiss is counted in the head line"
      (is (= ["1 problem" true] ((juxt #(frame % "status") #(frame % "bad")) (play s [["design-edn-apply" "{:ui/amiss true}"]])))))
    (testing "the store not answering"
      (let [bad (play s [["design-add" "table"]] {"ui-draft" (fn [_] {"failed" "no network"})})]
        (is (= ["no network" true] [(frame bad "status") (frame bad "bad")]))
        (is (= (get s "source") (get bad "source")))))))

;; ---------------------------------------------------------------- the history

(deftest undo-and-redo-across-the-commands
  (let [s0   (opened)
        ;; one command of each kind that changes the document, one after another
        each [["design-add" "table"] ["design-move" -1] ["design-wrap" "row"] ["design-set-prop" "title" "T"]
              ["design-move-out"] ["design-remove"]
              ["design-source-apply" "born" "[:find ?y]" ""] ["design-source-remove"]
              ["design-slot-add" "what"] ["design-slot-value" "what" "p:3"] ["design-slot-remove" "what"]
              ["design-key" "types" "{:year {}}"] ["design-edit" ["set-title" "renamed"]]
              ["design-edn-apply" "{:ui/title \"whole\" :ui/layout [:stack]}"]]
        states (reductions (fn [s command] (state-of (play s [command]))) s0 each)
        texts  (mapv #(get % "source") states)
        end    (last states)]
    (is (= (count texts) (count (dedupe texts))) "each changed the document")
    (is (= (pop texts) (get end "undo")) "each is one step")
    (let [back  (reductions (fn [s _] (state-of (play s [["designer-undo"]]))) end each)
          forth (reductions (fn [s _] (state-of (play s [["designer-redo"]]))) (last back) each)]
      (is (= (rseq texts) (map #(get % "source") back)) "undone, one at a time")
      (is (= texts (map #(get % "source") forth)) "and done again")
      (is (= (get s0 "draft") (get (last back) "draft")) "what is drawn is of the text gone back to")
      (is (= "saved" (frame (last back) "status")) "back at what was saved")
      (is (nil? (get (copy/holds (last back)) "designer-undo")))
      (is (true? (get (copy/holds (last back)) "designer-redo")))
      (testing "a change after going back leaves nothing to do again"
        (let [s (play (last back) [["design-add" "text"]])]
          (is (= [] (get s "redo")))
          (is (= 1 (count (get s "undo")))))))
    (testing "an edit that changes nothing is no step"
      (is (= (get end "undo") (get (play end [["design-edn-apply" (get end "source")]]) "undo"))))
    (testing "drawn again (the copy tried): no step, and in the state it is tried in"
      (let [s (play (-> end (assoc "tried" {"who" "p:7"}) (assoc-in ["frame" "trying"] true)) [["redraw"]])]
        (is (= (get end "undo") (get s "undo")))
        (is (= {"who" "p:7"} (get-in s [:posts 0 1 "state"])))))))

(deftest what-applies-as-it-stands
  (let [s (opened)]
    (is (= {"designer-try" true "designer-hide-outline" true "designer-hide-properties" true} (copy/holds s)))
    (is (= {"designer-design" true "designer-show-outline" true "designer-show-properties" true}
           (copy/holds (update s "frame" merge {"trying" true "left" false "right" false}))))
    (is (= {"designer-full" true "designer-save" true}
           (copy/holds (-> (play s [["design-add" "text"]]) (assoc-in ["frame" "prompt-first"] true))))
        "prompt first: the history and the sides are a click away")
    (is (nil? (get (copy/holds (assoc (play s [["design-add" "text"]]) "can-save" false)) "designer-save")))))

;; -------------------------------------------------------------- the proposals

(defn- model
  "A model that answers with `commands`."
  [commands & {:as more}]
  {"ui-prompt" (fn [body] {"answer" (merge (draft (assoc body "commands" commands)) {"commands" commands "model" "m"} more)})})

(deftest a-proposal-accepted-discarded-set-aside
  (let [s        (selecting (opened) "0")
        adds     (model [["add-node" [] nil "table"]])
        proposed (play s [["design-ask" " add a table " "m"]] adds)]
    (testing "asked: what is sent, and what is said meanwhile"
      (let [{state "state" effects "effects"} (copy/run s ["design-ask" " add a table " "m"])]
        (is (= ["asking m…" true] [(frame state "status") (frame state "asking")]))
        (is (= [["draw-frame"]
                ["post" "ui-prompt" {"source" (get s "source") "prompt" "add a table" "model" "m"
                                     "selected" [0] "state" {} "history" []}
                 ["prompted" "add a table"]]]
               effects))
        (is (= [] (get (copy/run state ["design-ask" "another" "m"]) "effects")) "one at a time"))
      (is (= [] (:posts (play s [["design-ask" "  " "m"]]))) "nothing asked"))
    (testing "what comes back is shown, not taken"
      (is (= (get s "source") (get proposed "source")))
      (is (= [["add-node" [] nil "table"]] (get-in (copy/frame-state proposed) [:proposal "commands"])))
      (is (= ["a proposal: accept or discard" false false] (map #(frame proposed %) ["status" "bad" "asking"]))))
    (testing "accepted: one change, which undo takes back"
      (let [s' (play (state-of proposed) [["design-accept"]])]
        (is (= :table (first (last (layout s')))))
        (is (= [(get s "source")] (get s' "undo")))
        (is (nil? (get s' "proposal")))
        (is (nil? (frame s' "selected")))
        (is (= "accepted" (get-in s' ["history" 0 "outcome"])))
        (is (= (get s "source") (get (play (state-of s') [["designer-undo"]]) "source")))))
    (testing "discarded: the document as it was, and the next request says so"
      (let [s' (play (state-of proposed) [["design-discard"]])]
        (is (= (map s ["source" "undo" "draft"]) (map s' ["source" "undo" "draft"])))
        (is (nil? (get s' "proposal")))
        (is (= "saved" (frame s' "status")))
        (is (= [{"request" "add a table" "commands" [["add-node" [] nil "table"]] "outcome" "discarded"}]
               (get-in (play (state-of s') [["design-ask" "again" "m"]] adds) [:posts 0 1 "history"])))))
    (testing "set aside by a change made by hand"
      (let [s' (play (state-of proposed) [["design-add" "text"]])]
        (is (nil? (get s' "proposal")))
        (is (str/starts-with? (get-in s' ["history" 0 "outcome"]) "set aside"))))
    (testing "answers that are no proposal"
      (let [said (fn [with] (let [s' (play s [["design-ask" "x" "m"]] with)]
                              [(frame s' "status") (frame s' "bad") (frame s' "asking") (get s' "proposal") (get-in s' ["history" 0 "outcome"])]))]
        (is (= ["the model proposed no change" true false nil "no change proposed"] (said (model []))))
        (is (= ["the model's answer could not be applied: no" true false nil "could not be used: no"]
               (said (model [["nope"]] "error" "no"))))
        (is (= ["no network" true false nil "failed: no network"] (said {"ui-prompt" (fn [_] {"failed" "no network"})})))))
    (testing "what the server found amiss in it is said"
      (is (= "a proposal: accept or discard — but it finds nothing"
             (frame (play s [["design-ask" "x" "m"]] (model [["add-node" [] nil "table"]] "advice" "it finds nothing")) "status"))))
    (testing "prompt first, the first answer is taken; the next is a proposal"
      (let [waits (play s [["await-ask"]])
            first-answer (play (state-of waits) [["design-ask" "x" "m"]] adds)]
        (is (= "choose a model, then Ask" (frame waits "status")))
        (is (= :table (first (last (layout first-answer)))))
        (is (= "1 change(s) made — ask for more, or save" (frame first-answer "status")))
        (is (= [(get s "source")] (get first-answer "undo")))
        (is (some? (get (play (state-of first-answer) [["design-ask" "y" "m"]] adds) "proposal")))))))

;; ------------------------------------------------------------ saving, closing

(deftest saving-and-closing
  (let [s (state-of (play (opened) [["design-add" "text"]]))]
    (testing "saved"
      (let [s' (play s [["designer-save"]])]
        (is (= [["ui-save" {"name" "zz" "source" (get s "source")}]] (:posts s')))
        (is (= ["saved" false] [(frame s' "status") (frame s' "bad")]))
        (is (false? (copy/dirty? s')))
        (is (nil? (get (copy/holds s') "designer-save")))
        (is (= [["navigate" "/ui/zz"]] (:done (play (state-of s') [["designer-close"]]))))))
    (testing "changed while the save was under way: what was sent is saved, the change is not"
      (let [[[_ _ body then]] (get (copy/run s ["designer-save"]) "effects")
            changed (state-of (play s [["design-add" "text"]]))
            s'      (play changed [(conj then {"answer" {}})])]
        (is (= (get s "source") (get body "source") (get s' "saved")))
        (is (= "saved; changed since, and not saved" (frame s' "status")))
        (is (true? (copy/dirty? s')))
        (is (true? (get (copy/holds s') "designer-save")))))
    (testing "problems and warnings are counted apart, and a warning is nothing amiss"
      (let [said (fn [answer] (let [s' (play s [["designer-save"]] {"ui-save" (fn [_] {"answer" answer})})] [(frame s' "status") (frame s' "bad")]))]
        (is (= ["saved, with 1 problem(s), 2 warning(s)" true] (said {"problems" 1 "warnings" 2})))
        (is (= ["saved, with 2 warning(s)" false] (said {"warnings" 2})))))
    (testing "refused: it says why, and the changes are still unsaved"
      (let [s' (play s [["designer-save"]] {"ui-save" (fn [_] {"failed" "needs the 'design' operation"})})]
        (is (= ["needs the 'design' operation" true] [(frame s' "status") (frame s' "bad")]))
        (is (true? (copy/dirty? s')))
        (is (true? (get (copy/holds s') "designer-save")) "it can be tried again")
        (is (= [["draw-frame"]] (:done s')))))
    (testing "closed with changes unsaved, it is asked about first"
      (let [[[effect {:strs [ok]} command]] (:done (play s [["designer-close"]]))]
        (is (= ["confirm" "Leave without saving" ["leave"]] [effect ok command]))
        (let [left (play s [command])]
          (is (= [["navigate" "/ui/zz"]] (:done left)))
          (is (false? (copy/dirty? left)) "left on purpose: nothing more to warn about"))))))

;; -------------------------------------------------------------------- digging

(def ^:private says
  {"ui-attributes" (fn [{:strs [ref]}]
                     {"answer" {"type" "person" "title" (str "the " ref)
                                "out" [{"attr" ":person/knows" "values" [{"ref" "p:2" "title" "Grace"}]}]
                                "in" []}})})

(deftest digging
  (let [s    (assoc-in (opened) ["frame" "pane"] "dig")
        root (play s [["pane-shown"]] says)
        into-it (play (state-of root) [["design-dig-into" "p:2" ":person/knows" "out"]] says)]
    (testing "Dig, shown the first time, starts from the object this UI holds"
      (is (= ["p:1" "person" "the p:1" []] (map (get root "dig") ["root" "root-type" "root-title" "steps"])))
      (is (= [["refresh"]] (:done root)))
      (is (= [] (:posts (play (state-of root) [["pane-shown"]] says))) "and only then"))
    (testing "into what a reference leads to, and back"
      (is (= [{"attr" ":person/knows" "dir" "out" "ref" "p:2" "title" "Grace"}] (get-in into-it ["dig" "steps"])))
      (is (= "p:1" (get-in into-it ["dig" "root"])))
      (is (= [[":person/knows" "out" "Grace"]] (nth (first (:dug (copy/relations into-it))) 4)))
      (let [back (play (state-of into-it) [["design-dig-back" 0]] says)]
        (is (= [["ui-attributes" {"ref" "p:1"}]] (:posts back)))
        (is (= [] (get-in back ["dig" "steps"])))))
    (testing "the path to an attribute made a source"
      (let [made (play (state-of into-it) [["design-dig-source" ":person/name" "out" "slot"]])]
        (is (= ["knows-name" [[:state :who]]] [(frame made "shown") (get-in (doc made) [:ui/sources :knows-name :inputs])]))
        (is (= "added the source knows-name: place a component and give it this source" (frame made "status")))
        (is (= "knows-name-2" (frame (play (state-of made) [["design-dig-source" ":person/name" "out" "type"]]) "shown")) "a name not taken")))
    (testing "from an object named; one that cannot be found says so"
      (is (= "p:9" (get-in (play s [["design-dig" " p:9 "]] says) ["dig" "root"])))
      (is (= "no such thing" (get-in (play s [["design-dig" "x"]] {"ui-attributes" (fn [_] {"failed" "no such thing"})}) ["dig" "error"])))
      (is (= [] (:posts (play s [["design-dig" " "]])))))))

(deftest what-a-pane-starts
  (let [s (update (opened) "frame" merge {"pane" "sources" "shown" "people"})]
    (is (= [["run-held"]] (:done (play s [["pane-shown"]]))) "a source with no inputs is run")
    (is (= [] (:done (play (assoc-in s ["draft" "sources" 0 "inputs"] "[[:state :who]]") [["pane-shown"]]))))
    (is (= [] (:done (play (assoc-in s ["frame" "shown"] nil) [["pane-shown"]]))) "none shown: a new one")
    (is (= [] (:done (play (assoc-in s ["frame" "pane"] "node") [["pane-shown"]]))))))

;; ---------------------------------------------------------------------- drops

(deftest the-rules-of-a-drop
  (let [s    (opened)
        held (fn [what] (state-of (play s [["drag" what]])))
        at   (fn [state path x y & [canvas]] (some-> (copy/drop-at state {"path" path "x" x "y" y "canvas" canvas}) (select-keys ["zone" "command"]) vals vec))]
    (testing "from the palette: before, after, into"
      (let [new (held {"add" "table"})]
        (is (= ["before" ["add-node" [] 0 "table"]] (at new "0" 0.9 0.1)))
        (is (= ["after" ["add-node" [] 1 "table"]] (at new "0" 0.1 0.9)))
        (is (= ["into" ["add-node" [1] nil "table"]] (at new "1" 0.5 0.5)) "a container's middle")
        (is (= ["before" ["add-node" [] 1 "table"]] (at new "1" 0.5 0.2)) "its edge")
        (is (= ["into" ["add-node" [] nil "table"]] (at new "" 0 0)) "the root is only dropped into")
        (testing "in a row, on the canvas, siblings run across"
          (is (= ["before" ["add-node" [1] 0 "table"]] (at new "1,0" 0.1 0.9 true)))
          (is (= ["after" ["add-node" [1] 1 "table"]] (at new "1,0" 0.1 0.9 false)) "down, in the outline"))
        (is (nil? (at new "7" 0.5 0.5)) "no node there")))
    (testing "a node moved; a drop that would change nothing, or cannot be, is no drop"
      (let [moved (held {"move" "0"})]
        (is (= ["into" ["move-node" [0] [1] nil]] (at moved "1" 0.5 0.5)))
        (is (nil? (at moved "0" 0.5 0.1)) "onto itself")
        (is (nil? (at moved "1" 0.5 0.1)) "where it is already"))
      (is (nil? (at (held {"move" "1"}) "1,0" 0.5 0.1)) "into its own inside"))
    (testing "what may be taken hold of"
      (is (nil? (get (held {"move" ""}) "drag")) "not the root")
      (is (nil? (get (play (assoc-in s ["frame" "trying"] true) [["drag" {"add" "table"}]]) "drag")) "nothing, being tried")
      (is (nil? (at s "0" 0.5 0.5)) "nothing is dragged")
      (is (nil? (get (play (held {"move" "0"}) [["drag-end"]]) "drag"))))
    (testing "let go where a platform's outline says the place: in a container, or between its children"
      (let [new   (held {"add" "table"})
            moved (held {"move" "0"})
            in    (fn [state parent index] (get (copy/drop-between state {"parent" parent "index" index}) "command"))]
        (is (= ["add-node" [] 0 "table"] (in new "" 0)) "before the first")
        (is (= ["add-node" [] 2 "table"] (in new "" 2)) "after the last")
        (is (= ["add-node" [1] nil "table"] (in new "1" nil)) "onto a container: into it")
        (is (= ["add-node" [1] 1 "table"] (in new "1" 1)))
        (is (nil? (in new "0" nil)) "a text holds nothing")
        (is (nil? (in new "" 3)) "no such place")
        (is (= ["move-node" [0] [] 2] (in moved "" 2)))
        (is (nil? (in moved "" 1)) "where it is already")
        (is (nil? (in (held {"move" "1"}) "1" 0)) "into its own inside")
        (is (nil? (in s "" 0)) "nothing is dragged")
        (testing "every place, for a port to say at once whether one takes it"
          (is (= [["" nil] ["" 2] ["1" nil] ["1" 0] ["1" 1] ["1" 2]]
                 (map (juxt #(get % "parent") #(get % "index")) (copy/drops moved))))
          (is (nil? (copy/drops s))))))
    (testing "let go: an edit like any other, with nothing selected after"
      (let [moved (held {"move" "0"})
            s'    (play (selecting moved "1") [["design-edit" (get (copy/drop-at moved {"path" "1" "x" 0.5 "y" 0.5}) "command")]])]
        (is (= [:stack [:row [:text "two"] [:text "three"] [:text "one"]]] (layout s')))
        (is (= (layout s') (layout (play moved [["design-edit" {"value" (pr-str ["move-node" [0] [1] nil])}]])))
            "or given as its text, as a port's command loop gives a value")
        (is (= (get s "source") (get (play s [["design-edit" "nonsense"]]) "source")))
        (is (nil? (frame s' "selected")))
        (is (= (get s "source") (get (play (state-of s') [["designer-undo"]]) "source")))))))

;; ------------------------------------------------------------ what was typed

(deftest what-was-typed-is-a-commands-argument
  ;; each argument a pane's field holds is under its name, beside the gadget that
  ;; takes it: the command's own names for them
  (doseq [[html commands] [[(designing/sources-html [] nil) ["design-source-apply" "design-source-run"]]
                           [(designing/slots-html [] []) ["design-slot-add"]]
                           [(designing/dig-html [] [] []) ["design-dig"]]
                           [(designing/edn-html [["{}"]]) ["design-edn-apply"]]]
          command commands]
    (is (str/includes? html (designing/taking-gadget [command])))
    (doseq [[arg] (get-in copy/commands [command "args"])]
      (is (str/includes? html (designing/held-as arg)) (str command " " arg))))
  (is (= ["design-source-apply" {"value" "n"} {"value" "q"} {"value" ""}]
         (interact/accepted-command (get-in copy/commands ["design-source-apply" "args"]) "design-source-apply" [] {"name" "n" "query" "q" "inputs" ""}))
      "as the command loop gives them"))

(deftest a-number-typed
  (is (= [3 -2 0.5 1000 nil nil] (map designing/number-of ["3" " -2 " ".5" "1e3" "" "three"]))))
