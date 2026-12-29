(ns co.fwoar.moldable.outbox-test
  "The device's half of writes made while the server is away (co.fwoar.moldable.outbox),
  held to what spec/sync/SyncWrites.tla asks of it: a write is queued and shown as
  pending, the oldest is sent and sent again until it is answered, an answer takes it out
  and says what became of it, and one the server did not take is kept as a draft. What it
  expects on the JVM it expects in JavaScript."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.outbox :as outbox]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.trace :as trace]))

(defn- change [object old new]
  (outbox/request ["change" object ":task/status" old new]))

(defn- note [object said]
  {"route" "reply" "body" {"object" object "text" said} "kind" "add" "about" object "doc" "reply"})

(defn- steps
  "The outbox after `ops`, and what each step said."
  [outbox ops]
  (reduce (fn [[state said] op]
            (let [out (outbox/step state op)]
              [(get out "state") (conj said out)]))
          [outbox []]
          ops))

(defn- traced
  "What `f` says to the trace while it runs -> [what f answered, the events]."
  [f]
  (let [events (atom [])]
    (trace/sink! ::test #(swap! events conj %))
    (try [(f) @events]
         (finally (trace/sink! ::test nil)))))

(def ^:private unnamed
  "An outbox whose server was asked and names no pairing (the framework's own
  application): what is written goes at once, naming none."
  (get (outbox/step outbox/none {"op" "asked" "under" 0 "status" 200}) "state"))

(deftest an-effect-is-one-request
  (testing "a change: the object its scope, the body naming no entity"
    (is (= {"route" "change" "headers" {"Moldable-Scope" "task:1"}
            "body" {"attr" ":task/status" "old" "open" "new" "doing"}
            "kind" "set" "expect" "open" "expects" "old" "sets" "new" "about" "task:1"
            "doc" "change :task/status of task:1"
            "lays" [{"object" "task:1" "attr" ":task/status" "old" "open" "new" "doing"}]}
           (change "task:1" "open" "doing")))
    (is (= "{\"attr\":\":task/status\",\"old\":null,\"new\":\"doing\"}"
           (json/write (get (change "task:1" nil "doing") "body")))
        "nothing is not the empty text, and the body is written in the order the browser wrote it"))
  (testing "a move that asks for a value: set with it"
    (let [r (outbox/request ["change" "task:1" ":task/status" "doing" "done" ":task/outcome" "abc: drawn"])]
      (is (= {"attr" ":task/status" "old" "doing" "new" "done" "with" {":task/outcome" "abc: drawn"}} (get r "body")))
      (is (= {"object" "task:1" "attr" ":task/outcome" "new" "abc: drawn"} (second (get r "lays"))))))
  (testing "a change of nothing in particular says what it lacks"
    (is (string? (get (outbox/request ["change" "" ":task/status" "a" "b"]) "lacks")))
    (is (nil? (get (change "task:1" "a" "b") "lacks"))))
  (testing "the graph's edits"
    (is (= {"route" "schema" "body" {"set" {"ident" ":a/b"}}}
           (select-keys (outbox/request ["schema-set" "{\"ident\":\":a/b\"}"]) ["route" "body"])))
    (is (= {"remove" ":a/b"} (get (outbox/request ["schema-remove" ":a/b"]) "body")))
    (is (= {"declare" {}} (get (outbox/request ["schema-declare" "not json"]) "body")))
    (is (= {"route" "facts" "body" {"assert" {"attr" ":a/b" "value" "1" "ref" "x"}}}
           (select-keys (outbox/request ["fact-assert" "x" "{\"attr\":\":a/b\",\"value\":\"1\"}"]) ["route" "body"])))
    (is (= {"retract" {"ref" "x" "attr" ":a/b" "json" "1"}} (get (outbox/request ["fact-retract" "x" ":a/b" "1"]) "body"))))
  (testing "an effect that writes nothing this way"
    (is (nil? (outbox/request ["navigate" "x"])))))

(deftest a-write-is-queued-and-shown-as-pending
  (let [[[state said] events]
        (traced #(steps unnamed [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}
                                {"op" "write" "id" "w2" "write" (note "task:1" "on it")}]))]
    (is (= ["w1" "w2"] (mapv #(get % "id") (get state "queue"))) "the oldest first")
    (is (= [["w1" "change :task/status of task:1" "task:1" "sending"] ["w2" "reply" "task:1" "waiting"]]
           (outbox/waiting state)))
    (is (outbox/holds? state))
    (testing "the first is sent at once, with its id; the second waits its turn"
      (is (= {"id" "w1" "method" "POST" "route" "change" "under" 0
              "headers" {"Moldable-Scope" "task:1" "Write-Id" "w1"}
              "body" {"attr" ":task/status" "old" "open" "new" "doing"}}
             (get (first said) "send")))
      (is (nil? (get (second said) "send"))))
    (testing "what is kept changed with each, and is JSON as it stands"
      (is (every? #(contains? % "keep") said))
      (is (= (outbox/kept state) (platform/read-json (json/write (outbox/kept state)))))
      (is (not (contains? (outbox/kept state) "flying"))))
    (is (= [{:act "Write" :c "c1" :id "w1" :kind "set" :expect "open" :val "doing"}
            {:act "Send" :c "c1" :id "w1" :p 0}
            {:act "Write" :c "c1" :id "w2" :kind "add" :expect nil}]
           events))
    (testing "an id is one write's"
      (let [out (outbox/step state {"op" "write" "id" "w1" "write" (note "task:1" "again")})]
        (is (= "refused" (get out "did")))
        (is (= state (get out "state")))))))

(deftest sent-again-until-it-is-answered
  (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (note "task:1" "a")}])]
    (doseq [[why no-answer] {"nothing came"    {"op" "answer" "id" "w1" "error" "This device is offline."}
                             "the server fell" {"op" "answer" "id" "w1" "status" 503 "body" {"error" "rebuilding"}}
                             "a gateway's"     {"op" "answer" "id" "w1" "status" 502}}]
      (testing why
        (let [[[after [out again]] events] (traced #(steps state [no-answer {"op" "send"}]))]
          (is (= "again" (get out "did")))
          (is (nil? (get out "send")) "not sent again by itself: when the port asks")
          (is (not (contains? out "keep")) "nothing kept changed")
          (is (= "w1" (get-in again ["send" "id"])) "the same write, under the same id")
          (is (= ["w1"] (mapv #(get % "id") (get after "queue"))))
          (is (= [{:act "Send" :c "c1" :id "w1" :p 0}] events) "no answer is no step of the device's"))))
    (testing "one at a time: nothing more is sent while one is on its way"
      (is (nil? (get (outbox/step state {"op" "send"}) "send")))
      (is (= "idle" (get (outbox/step state {"op" "send"}) "did"))))
    (testing "what is made while one waits to be sent again is queued behind it, without another try"
      (let [[waiting] (steps state [{"op" "answer" "id" "w1" "error" "offline"}])
            out       (outbox/step waiting {"op" "write" "id" "w2" "write" (note "task:1" "b")})]
        (is (= "queued" (get out "did")))
        (is (nil? (get out "send")))
        (is (= ["w1" "w2"] (mapv #(get % "id") (get-in out ["state" "queue"]))))
        (is (= "w1" (get-in (outbox/step (get out "state") {"op" "send"}) ["send" "id"])) "until the port asks")
        (is (not (contains? (outbox/kept (get out "state")) "waits")) "which a start forgets")))))

(deftest what-an-answer-says
  (is (= "applied"  (outbox/outcome {"status" 200 "outcome" "applied"})))
  (is (= "conflict" (outbox/outcome {"status" 409 "outcome" "conflict"})))
  (is (= "refused"  (outbox/outcome {"status" 403 "outcome" "refused"})))
  (testing "the server's word is taken over its status"
    (is (= "conflict" (outbox/outcome {"status" 200 "outcome" "conflict"}))))
  (testing "a server that gives no word: its status as the route means it"
    (is (= "applied" (outbox/outcome {"status" 200})))
    (is (= "conflict" (outbox/outcome {"status" 409})))
    (is (= "refused" (outbox/outcome {"status" 401})))
    (is (= "refused" (outbox/outcome {"status" 400 "outcome" "nonsense"}))))
  (testing "no answer"
    (is (nil? (outbox/outcome {"error" "timed out"})))
    (is (nil? (outbox/outcome {"status" 500})))
    (is (nil? (outbox/outcome {"status" 503})))
    (is (nil? (outbox/outcome {"status" 302})))))

(deftest an-answer-takes-it-out-and-says-what-became-of-it
  (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}
                                    {"op" "write" "id" "w2" "write" (change "task:1" "doing" "done")}
                                    {"op" "write" "id" "w3" "write" (note "task:1" "done")}])]
    (testing "applied: gone from the queue, and the next is sent"
      (let [[out events] (traced #(outbox/step state {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}))
            after (get out "state")]
        (is (= "applied" (get out "did")))
        (is (= ["w2" "w3"] (mapv #(get % "id") (get after "queue"))))
        (is (= "w2" (get-in out ["send" "id"])))
        (is (= ["w1"] (mapv #(get % "id") (get after "settled"))) "what it laid over the copy is still shown")
        (is (= [] (get after "drafts")))
        (is (= [{:act "RecvAck" :c "c1" :id "w1" :outcome "applied" :p 0} {:act "Send" :c "c1" :id "w2" :p 0}] events))))
    (testing "a conflict: kept as a draft, with what it expected and what the server holds"
      (let [out   (outbox/step state {"op" "answer" "id" "w1" "status" 409 "outcome" "conflict"
                                      "body" {"error" "task:1's :task/status is \"done\", not \"open\"" "current" "done"}})
            after (get out "state")]
        (is (= "conflict" (get out "did")))
        (is (= ["w2" "w3"] (mapv #(get % "id") (get after "queue"))))
        (is (= [] (get after "settled")))
        (is (= [["w1" "change :task/status of task:1" "task:1" "conflict" "open" "done"
                 "task:1's :task/status is \"done\", not \"open\""]]
               (outbox/drafts after)))
        (is (= (get-in out ["draft" "write"]) (first (get state "queue"))) "its content whole")
        (testing "what built on it is refused by its own compare, and is a draft too"
          (let [[then] (steps after [{"op" "answer" "id" "w2" "status" 409 "outcome" "conflict" "body" {"current" "done"}}
                                     {"op" "answer" "id" "w3" "status" 200 "outcome" "applied"}])]
            (is (= ["w1" "w2"] (mapv #(get % "id") (get then "drafts"))))
            (is (= [] (get then "queue")))
            (is (not (outbox/holds? then)))))))
    (testing "refused: a draft too, with why"
      (let [after (get (outbox/step state {"op" "answer" "id" "w1" "status" 400 "outcome" "refused"
                                           "body" {"error" ":task/status does not move from \"open\" to \"doing\""}})
                       "state")]
        (is (= [["w1" "change :task/status of task:1" "task:1" "refused" "open" "" ":task/status does not move from \"open\" to \"doing\""]]
               (outbox/drafts after)))))
    (testing "an answer that comes again, or to another write, changes nothing"
      (let [after (get (outbox/step state {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}) "state")
            [out events] (traced #(outbox/step after {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}))]
        (is (= "stale" (get out "did")))
        (is (= after (get out "state")))
        (is (not (contains? out "keep")))
        (is (= [{:act "RecvAck" :c "c1" :id "w1" :outcome "applied"}] events))
        (is (= "stale" (get (outbox/step state {"op" "answer" "id" "w9" "status" 200 "outcome" "applied"}) "did")))))))

(deftest a-draft-is-kept-until-redone-or-discarded
  (let [[state] (steps unnamed
                       [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}
                        {"op" "answer" "id" "w1" "status" 409 "outcome" "conflict" "body" {"current" "waiting"}}
                        {"op" "write" "id" "w2" "write" (note "task:1" "hello")}
                        {"op" "answer" "id" "w2" "status" 403 "outcome" "refused" "body" {"error" "not yours to note"}}])]
    (is (= ["w1" "w2"] (mapv #(get % "id") (get state "drafts"))))
    (is (= [] (get state "queue")))
    (is (= "2 were not made: kept as drafts" (outbox/says state)))
    (testing "redone: a new write under a new id, over what the server said it holds"
      (let [[out events] (traced #(outbox/step state {"op" "redo" "draft" "w1" "id" "w3"}))
            after (get out "state")
            again (first (get after "queue"))]
        (is (= ["w2"] (mapv #(get % "id") (get after "drafts"))))
        (is (= "w3" (get again "id")))
        (is (= {"attr" ":task/status" "old" "waiting" "new" "doing"} (get again "body")))
        (is (= "waiting" (get again "expect")))
        (is (= "waiting" (get-in again ["lays" 0 "old"])))
        (is (= {"Moldable-Scope" "task:1" "Write-Id" "w3"} (get-in out ["send" "headers"])))
        (is (= [{:act "Write" :c "c1" :id "w3" :kind "set" :expect "waiting" :val "doing" :redo true} {:act "Send" :c "c1" :id "w3" :p 0}] events))))
    (testing "over what a write queued before it makes of what the server holds"
      (let [[state] (steps state [{"op" "write" "id" "w5" "write" (change "task:1" "waiting" "done")}
                                  {"op" "write" "id" "w6" "write" (change "task:2" "waiting" "done")}])
            again   (last (get-in (outbox/step state {"op" "redo" "draft" "w1" "id" "w7"}) ["state" "queue"]))]
        (is (= {"attr" ":task/status" "old" "done" "new" "doing"} (get again "body")))
        (is (= ["done" "done"] [(get again "expect") (get-in again ["lays" 0 "old"])]))))
    (testing "one the server refused goes back as it was, under the id it has: the server may hold an earlier sending"
      (let [[out events] (traced #(outbox/step state {"op" "redo" "draft" "w2" "id" "w4"}))
            after (get out "state")]
        (is (= "w2" (get out "id")))
        (is (= ["w1"] (mapv #(get % "id") (get after "drafts"))))
        (is (= {"object" "task:1" "text" "hello"} (get-in after ["queue" 0 "body"])))
        (is (= "w2" (get-in after ["queue" 0 "id"])))
        (is (= "w2" (get-in out ["send" "headers" "Write-Id"])))
        (is (= [{:act "Redo" :c "c1" :id "w2"} {:act "Send" :c "c1" :id "w2" :p 0}] events))))
    (testing "an id used before is no new write's"
      (is (= "refused" (get (outbox/step state {"op" "redo" "draft" "w1" "id" "w2"}) "did")))
      (is (= "refused" (get (outbox/step state {"op" "redo" "draft" "w1" "id" "w1"}) "did")))
      (is (= "refused" (get (outbox/step state {"op" "redo" "draft" "w1"}) "did"))))
    (testing "discarded: gone, and only by this"
      (let [out (outbox/step state {"op" "discard" "draft" "w1"})]
        (is (= ["w2"] (mapv #(get % "id") (get-in out ["state" "drafts"]))))
        (is (contains? out "keep")))
      (is (= "refused" (get (outbox/step state {"op" "discard" "draft" "nope"}) "did"))))
    (testing "an answer does not take a draft away"
      (is (= state (get (outbox/step state {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}) "state"))))))

(defn- conflicted
  "The outbox after `write` (as w1) met `said`, a conflict's body."
  [write said]
  (first (steps unnamed [{"op" "write" "id" "w1" "write" write}
                         {"op" "answer" "id" "w1" "status" 409 "outcome" "conflict" "body" said}])))

(defn- settling [state] (outbox/reconciling state (first (get state "drafts"))))

(deftest a-conflict-of-two-texts-is-settled
  (testing "a value: what each made of what both began from, and the two put together"
    (let [state (conflicted (outbox/request ["change" "task:1" ":task/detail" "call the baker" "call the good baker"])
                            {"current" "call the baker today"})]
      (is (= {"was" "call the baker" "mine" "call the good baker" "theirs" "call the baker today"
              "text" "call the good baker today" "clashes" []}
             (settling state)))
      (let [[out events] (traced #(outbox/step state {"op" "redo" "draft" "w1" "id" "w2" "text" "call the good baker today"}))
            again        (first (get-in out ["state" "queue"]))]
        (is (= {"attr" ":task/detail" "old" "call the baker today" "new" "call the good baker today"} (get again "body"))
            "over what the server said it holds, never blind")
        (is (= [{"object" "task:1" "attr" ":task/detail" "old" "call the baker today" "new" "call the good baker today"}] (get again "lays"))
            "and shown so")
        (is (= [] (get-in out ["state" "drafts"])))
        (is (= {:act "Write" :c "c1" :id "w2" :kind "set" :expect "call the baker today" :val "call the good baker today" :redo true}
               (first events)))
        (testing "and met by another change, it is settled from there"
          (is (= {"was" "call the baker today" "mine" "call the good baker today" "theirs" "no" "text" "call the good baker today"}
                 (dissoc (settling (get (outbox/step (get out "state") {"op" "answer" "id" "w2" "status" 409 "outcome" "conflict" "body" {"current" "no"}}) "state"))
                         "clashes")))))))
  (testing "both changed the same words: mine stands in the text, and the clash is said"
    (is (= {"text" "red" "clashes" [["red" "blue"]]}
           (select-keys (settling (conflicted (outbox/request ["change" "task:1" ":task/colour" "grey" "red"]) {"current" "blue"}))
                        ["text" "clashes"]))))
  (testing "taken away, and nothing there: empty texts"
    (is (= {"was" "" "mine" "a" "theirs" "b"}
           (select-keys (settling (conflicted (outbox/request ["change" "task:1" ":task/detail" nil "a"]) {"current" "b"})) ["was" "mine" "theirs"]))))
  (testing "a thing written whole: the server says its text beside its version"
    (let [write (fn [base] {"route" "save" "body" {"text" "one\nTWO" "at" 1 "materialized" ["n"]} "kind" "set" "expect" 1
                            "expects" "at" "sets" "text" "was" base "replaces" "p"})
          now   {"current" 2 "currently" {"text" "ONE\ntwo" "materialized" ["n" "m"]}}
          state (conflicted (write "one\ntwo") now)
          redo  (fn [state said] (first (get-in (outbox/step state (merge {"op" "redo" "draft" "w1" "id" "w2"} said)) ["state" "queue"])))]
      (is (= {"was" "one\ntwo" "mine" "one\nTWO" "theirs" "ONE\ntwo" "text" "ONE\nTWO" "clashes" []} (settling state)))
      (is (= {"text" "ONE\nTWO" "at" 2 "materialized" ["n" "m"]} (get (redo state {"text" "ONE\nTWO"}) "body")))
      (is (= "ONE\ntwo" (get (redo state {"text" "ONE\nTWO"}) "was")))
      (is (= {"text" "one\nTWO" "at" 2 "materialized" ["n"]} (get (redo state {}) "body")) "as it is: over the version there is now")
      (testing "not knowing what it was read as, the whole is a clash"
        (is (= {"was" nil "text" "one\nTWO" "clashes" [["one\nTWO" "ONE\ntwo"]]}
               (select-keys (settling (conflicted (write nil) now)) ["was" "text" "clashes"]))))
      (testing "and not told what it is now, there is nothing to settle"
        (is (nil? (settling (conflicted (write "one\ntwo") {})))))))
  (testing "no text to settle: a refusal, a number, a note — and no text is sent for one"
    (doseq [[write said] [[(outbox/request ["change" "ada" ":person/born" 1815 1816]) {"current" 1820}]
                          [(note "task:1" "hello") {}]
                          [(change "task:1" "open" "doing") {}]]
            :let [state (conflicted write said)
                  out   (outbox/step state {"op" "redo" "draft" "w1" "id" "w2" "text" "x"})]]
      (is (nil? (settling state)))
      (is (= "refused" (get out "did")))
      (is (= state (get out "state"))))
    (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}
                                  {"op" "answer" "id" "w1" "status" 403 "outcome" "refused" "body" {"current" "waiting"}}])]
      (is (nil? (settling state)) "the server may hold an earlier sending under its id: it says what it said")
      (is (= "refused" (get (outbox/step state {"op" "redo" "draft" "w1" "id" "w2" "text" "x"}) "did"))))))

(deftest what-became-of-a-write-is-taken-wherever-it-stands-in-the-queue
  ;; given up on, refused when sent again, made again behind another — and then the first
  ;; sending's answer comes, late: the server applied it
  (let [[state] (steps outbox/none [{"op" "paired" "name" "n-one"}
                                    {"op" "write" "id" "w1" "write" (note "task:1" "a")}
                                    {"op" "write" "id" "w2" "write" (note "task:1" "b")}
                                    {"op" "answer" "id" "w1" "under" 0 "status" 403 "outcome" "refused"}
                                    {"op" "redo" "draft" "w1"}])
        out     (outbox/step state {"op" "answer" "id" "w1" "under" 0 "status" 200 "outcome" "applied"})]
    (is (= ["w2" "w1"] (mapv #(get % "id") (get state "queue"))))
    (is (= "applied" (get out "did")) "it is not sent again, nor shown as waiting")
    (is (= [["w2"] "w2"] [(mapv #(get % "id") (get-in out ["state" "queue"])) (get-in out ["state" "flying"])])
        "and the one on its way is waited for")))

(deftest a-refusal-is-taken-of-the-present-pairing-only
  (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (note "task:1" "a")}])
        refusal {"op" "answer" "id" "w1" "status" 401 "outcome" "refused" "body" {"error" "revoked"}}]
    (testing "sent under the pairing the device has: taken, and said with what it may mean"
      (let [after (get (outbox/step state refusal) "state")]
        (is (= [["w1" "reply" "task:1" "refused" "" "" (str outbox/unpaired " The server said: revoked")]]
               (outbox/drafts after)))))
    (testing "the device paired again while it was on its way: the refusal says nothing of this pairing"
      (let [[paired] (steps state [{"op" "paired"}])
            [[after [out again]] events]
            (traced #(steps paired [refusal {"op" "asked" "under" 1 "status" 200 "pairing" "n-two"}]))]
        (is (= 1 (get (outbox/kept paired) "pairing")) "kept: a start does not forget which pairing it is on")
        (is (= "again" (get out "did")))
        (is (= ["w1"] (mapv #(get % "id") (get after "queue"))))
        (is (= [] (get after "drafts")))
        (is (= [true false] [(contains? out "ask") (contains? out "send")]) "the new pairing's name is asked for first")
        (is (= ["w1" 1 "n-two"] [(get-in again ["send" "id"]) (get-in again ["send" "under"]) (get-in again ["send" "headers" "Write-Pairing"])])
            "sent again, under the new pairing")
        (is (= [{:act "RecvAck" :c "c1" :id "w1" :outcome "refused" :p 0} {:act "Hear" :c "c1" :p 1} {:act "Send" :c "c1" :id "w1" :p 1}] events))
        (testing "and what the record says of it is taken whatever pairing asked"
          (is (= "applied" (get (outbox/step after {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}) "did"))))))
    (testing "a refusal of nothing on its way (the app was started since) is not taken either"
      (let [again (get (outbox/step nil {"op" "load" "kept" (outbox/kept state)}) "state")]
        (is (= "again" (get (outbox/step again refusal) "did")))))))

(deftest the-device-names-the-pairing-it-sends-under
  (let [write   {"op" "write" "id" "w1" "write" (note "task:1" "a")}
        ;; the server's refusal of a write that names a pairing not in force: it names the one that is
        ended   (fn [under now] {"op" "answer" "id" "w1" "under" under "status" 401 "outcome" "refused"
                                 "pairing" now "body" {"error" "written under a pairing this device no longer has"}})
        applied (fn [under now] {"op" "answer" "id" "w1" "under" under "status" 200 "outcome" "applied" "pairing" now})
        heard   (fn [name] {"op" "paired" "name" name})
        names   (fn [events] (filter #(re-find #"n-one|n-two|n-three" (pr-str %)) events))]
    (testing "the first name heard names the pairing the device is on, and is kept"
      (let [out   (outbox/step outbox/none (heard "n-one"))
            state (get out "state")]
        (is (= "paired" (get out "did")))
        (is (= 0 (get state "pairing")))
        (is (= {"queue" [] "drafts" [] "settled" [] "pairing" 0 "named" "n-one" "pairings" {"n-one" 0}} (get out "keep")))
        (testing "heard again, or not said at all, it changes nothing and nothing is kept again"
          (is (= {"state" state "did" "same"} (outbox/step state (heard "n-one"))))
          (is (= {"state" state "did" "same"} (outbox/step state (heard nil))) "an answer that names none")
          (is (= {"state" state "did" "same"} (outbox/step state (heard "")))))
        (testing "a write says it, beside its id; an answer that names none leaves it"
          (let [[after [sent answered]] (steps state [write {"op" "answer" "id" "w1" "under" 0 "status" 500}])]
            (is (= {"Write-Id" "w1" "Write-Pairing" "n-one"} (get-in sent ["send" "headers"])))
            (is (= "again" (get answered "did")))
            (is (= "n-one" (get after "named")))))
        (testing "what is kept is taken up again with it — and one heard since ended stays ended"
          (let [[later]  (steps state [{"op" "paired"} (heard "n-two")])
                text     (json/write (outbox/kept later))
                again    (get (outbox/step nil {"op" "load" "kept" (platform/read-json text)}) "state")]
            (is (= {"n-one" 0 "n-two" 1} (get again "pairings")))
            (is (= ["n-two" 1] [(get again "named") (get again "pairing")]))
            (is (= "same" (get (outbox/step again (heard "n-one")) "did")) "a late answer naming the one before")
            (is (= "n-two" (get-in (outbox/step again write) ["send" "headers" "Write-Pairing"])))))))
    (testing "the name changed without the device taking part (its operations were changed)"
      (let [[state] (steps outbox/none [(heard "n-one") write])
            [[after [out]] events] (traced #(steps state [(ended 0 "n-two")]))]
        (is (= "again" (get out "did")) "the refusal brings the new name: it was made under the pairing before it")
        (is (= "refused under a pairing since ended" (get out "why")))
        (is (= [] (get after "drafts")))
        (is (= ["n-two" 1] [(get after "named") (get after "pairing")]))
        (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in out ["send" "headers"])) "again at once, under the id it has")
        (is (= 1 (get-in out ["send" "under"])))
        (is (= [{:act "Hear" :c "c1" :p 1} {:act "RecvAck" :c "c1" :id "w1" :outcome "refused" :p 0} {:act "Send" :c "c1" :id "w1" :p 1}] events))
        (is (empty? (names events)) "the trace says the pairing's number, never its name")
        (testing "and under this one a refusal is taken"
          (let [out (outbox/step after {"op" "answer" "id" "w1" "under" 1 "status" 403 "outcome" "refused" "pairing" "n-two"})]
            (is (= "refused" (get out "did")))
            (is (= ["w1"] (mapv #(get % "id") (get-in out ["state" "drafts"]))))))))
    (testing "paired again while a write was on its way, the port gave up on it and it went again"
      (let [[state said] (steps outbox/none [(heard "n-one") write {"op" "paired"} (heard "n-two")
                                             {"op" "answer" "id" "w1" "under" 0 "error" "gave up"} {"op" "send"}])]
        (is (= ["paired" "queued" "paired" "paired" "again" "sent"] (mapv #(get % "did") said)))
        (is (= [nil nil] (mapv #(get % "send") (subvec (vec said) 2 4))) "one at a time: the new pairing sends nothing over what is on its way")
        (is (= ["w1" 1] [(get state "flying") (get state "flew")]))
        (testing "the late answer to the first sending, a refusal: of a pairing since ended, and this sending is waited for"
          (let [[out events] (traced #(outbox/step state (ended 0 "n-two")))]
            (is (= {"state" state "did" "stale" "id" "w1"} out))
            (is (= [{:act "RecvAck" :c "c1" :id "w1" :outcome "refused" :p 0}] events))
            (testing "whose answer is taken"
              (let [[after [_ done]] (steps state [(ended 0 "n-two") (applied 1 "n-two")])]
                (is (= "applied" (get done "did")))
                (is (= [] (get after "queue")))
                (is (= [] (get after "drafts")))))))
        (testing "the late answer saying the first sending was applied: the record's word, whatever pairing asked"
          (let [[after [done late]] (steps state [(applied 0 "n-one") (applied 1 "n-two")])]
            (is (= "applied" (get done "did")))
            (is (nil? (get after "flying")))
            (is (= "stale" (get late "did")) "and this sending's answer is of a write answered before")
            (is (= ["n-two" 1] [(get after "named") (get after "pairing")]))))
        (testing "no answer to the first sending: nothing is sent over the one on its way"
          (is (= {"state" state "did" "stale" "id" "w1"}
                 (outbox/step state {"op" "answer" "id" "w1" "under" 0 "error" "timed out"}))))))
    (testing "a refused draft is made again under its own id and the pairing the device has now"
      (let [[state] (steps outbox/none [(heard "n-one") write
                                        {"op" "answer" "id" "w1" "under" 0 "status" 403 "outcome" "refused"}
                                        {"op" "paired"} (heard "n-two")])
            out (outbox/step state {"op" "redo" "draft" "w1"})]
        (is (= ["w1"] (mapv #(get % "id") (get state "drafts"))) "taken: it answered a sending under the pairing it had")
        (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in out ["send" "headers"])))))
    (testing "paired again, its name not heard yet: nothing is sent until it is, and it is this pairing's"
      (let [[state [_ _ queued named]] (steps outbox/none [(heard "n-one") {"op" "paired"} write (heard "n-two")])]
        (is (nil? (get queued "send")))
        (is (= "paired" (get named "did")))
        (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in named ["send" "headers"])))
        (is (= 1 (get-in named ["send" "under"])))
        (is (= ["n-two" 1 {"n-one" 0 "n-two" 1}] [(get state "named") (get state "pairing") (get state "pairings")]))))))

(deftest no-write-is-sent-under-a-pairing-the-device-cannot-name
  (let [write (fn [id] {"op" "write" "id" id "write" (note "task:1" id)})
        ask   (fn [under] {"method" "GET" "route" "session" "under" under})
        asked (fn [under & {:as more}] (merge {"op" "asked" "under" under} more))]
    (testing "a device that has heard no name: what it writes waits, and it is said what to ask first"
      (let [[[state [first-write second-write]] events] (traced #(steps outbox/none [(write "w1") (write "w2")]))]
        (is (= ["queued" nil (ask 0)] (mapv first-write ["did" "send" "ask"])))
        (is (= [nil nil] (mapv second-write ["send" "ask"])) "asked once")
        (is (= ["w1" "w2"] (mapv #(get % "id") (get state "queue"))))
        (is (= [["w1" "reply" "task:1" "waiting"] ["w2" "reply" "task:1" "waiting"]] (outbox/waiting state)))
        (is (empty? (filter #(= "Send" (:act %)) events)) "nothing was sent")
        (is (= ["idle" nil] (mapv (outbox/step state {"op" "send"}) ["did" "ask"])) "nor asked again while the ask is out")
        (testing "the answer names the pairing: the oldest goes under it"
          (let [[[after [out]] events] (traced #(steps state [(asked 0 "status" 200 "pairing" "n-one")]))]
            (is (= "named" (get out "did")))
            (is (= {"Write-Id" "w1" "Write-Pairing" "n-one"} (get-in out ["send" "headers"])))
            (is (= {"n-one" 0} (get (get out "keep") "pairings")) "and the name is kept")
            (is (= [{:act "Hear" :c "c1" :p 0} {:act "Send" :c "c1" :id "w1" :p 0}] events))
            (is (= "w1" (get after "flying")))))
        (testing "the ask refused: the device may not write, and what is queued is refused as its sending would have been"
          (doseq [status [401 403]]
            (let [[[after [out]] events]
                  (traced #(steps state [(asked 0 "status" status "body" {"error" "this device is not paired with this server"})]))]
              (is (= ["refused" "w1" nil (ask 0)] (mapv out ["did" "id" "send" "ask"])) "the oldest; and the next is asked for in its turn")
              (is (= ["w2"] (mapv #(get % "id") (get after "queue"))))
              (is (= [["w1" "reply" "task:1" "refused" "" ""
                       (str outbox/unpaired " The server said: this device is not paired with this server")]]
                     (outbox/drafts after))
                  "a draft under its id, with the reason")
              (is (= (get out "draft") (first (get after "drafts"))))
              (is (= ["w1"] (mapv #(get % "id") (get (get out "keep") "drafts"))) "kept")
              (is (= [{:act "RecvAck" :c "c1" :id "w1" :outcome "refused" :p 0 :asked true}] events)
                  "said as the answer it stands for, and that no sending was made")
              (testing "and so the next, until nothing waits: the copy is held no longer"
                (let [[later [out]] (steps after [(asked 0 "status" status)])]
                  (is (= ["refused" "w2" nil nil] (mapv out ["did" "id" "send" "ask"])))
                  (is (= [] (get later "queue")))
                  (is (not (outbox/holds? later)))
                  (is (= ["w1" "w2"] (mapv #(get % "id") (get later "drafts"))))
                  (testing "paired again, a draft is sent again under the id it has"
                    (let [[_ [_ redo]] (steps later [{"op" "paired" "name" "n-two"} {"op" "redo" "draft" "w1"}])]
                      (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in redo ["send" "headers"]))))))))))
        (testing "the ask not answered: nothing goes, and it is asked again when the port asks to send"
          (doseq [no-name [(asked 0 "status" 503) (asked 0 "status" 304) (asked 0 "error" "This device is offline.")]]
            (let [[after [out again]] (steps state [no-name {"op" "send"}])]
              (is (= ["again" nil nil] (mapv out ["did" "send" "ask"])) (str no-name))
              (is (not (contains? out "keep")))
              (is (= ["asking" nil (ask 0)] (mapv again ["did" "send" "ask"])))
              (is (= ["w1" "w2"] (mapv #(get % "id") (get after "queue")))))))
        (testing "a server that answers and names none has no pairings: writes go to it naming none"
          (let [[after [out]] (steps state [(asked 0 "status" 200)])]
            (is (= "unnamed" (get out "did")))
            (is (= {"Write-Id" "w1"} (get-in out ["send" "headers"])))
            (is (not (contains? out "keep")) "not kept:")
            (is (= (ask 0) (get (outbox/step (get (outbox/step nil {"op" "load" "kept" (outbox/kept after)}) "state") {"op" "send"}) "ask"))
                "it is asked again after a start")
            (testing "until it names one"
              (let [[later [out]] (steps after [{"op" "answer" "id" "w1" "under" 0 "status" 200 "outcome" "applied" "pairing" "n-one"}])]
                (is (= "n-one" (get later "named")))
                (is (= {"Write-Id" "w2" "Write-Pairing" "n-one"} (get-in out ["send" "headers"])) "the next goes under it")))))))
    (testing "paired again and not told the name: what is written meanwhile names no pairing by not being sent"
      (let [[state said] (steps outbox/none [{"op" "paired" "name" "n-one"} {"op" "paired"} (write "w1")])
            out          (last said)]
        (is (= [nil (ask 1)] (mapv out ["send" "ask"])))
        (testing "an ask made under the pairing before says nothing of this one"
          (is (= {"state" state "did" "stale"} (outbox/step state (asked 0 "status" 200 "pairing" "n-one")))))
        (testing "the answer names the new pairing"
          (let [sent (outbox/step state (asked 1 "status" 200 "pairing" "n-two"))]
            (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in sent ["send" "headers"])))
            (is (= 1 (get-in sent ["send" "under"])))
            (is (= {"n-one" 0 "n-two" 1} (get-in sent ["state" "pairings"])))))
        (testing "or the one the device had: it was told it was paired again and was not"
          (let [sent (outbox/step state (asked 1 "status" 200 "pairing" "n-one"))]
            (is (= {"Write-Id" "w1" "Write-Pairing" "n-one"} (get-in sent ["send" "headers"])))
            (is (= ["n-one" 1 {"n-one" 1}] (mapv (get sent "state") ["named" "pairing" "pairings"])))))
        (testing "another answer told it first: the write goes, and the ask's answer changes nothing"
          (let [[after [sent late]] (steps state [{"op" "paired" "name" "n-two"} (asked 1 "status" 200 "pairing" "n-two")])]
            (is (= "n-two" (get-in sent ["send" "headers" "Write-Pairing"])))
            (is (= ["named" nil nil] (mapv late ["did" "send" "ask"])))
            (is (= ["n-two" 1 "w1"] (mapv after ["named" "pairing" "flying"])))))))
    (testing "what was on its way when the device was paired again is answered; the next waits for the name"
      (let [[state said] (steps outbox/none [{"op" "paired" "name" "n-one"} (write "w1") (write "w2") {"op" "paired"}
                                             {"op" "answer" "id" "w1" "under" 0 "status" 200 "outcome" "applied" "pairing" "n-one"}])
            out          (last said)]
        (is (= ["applied" nil (ask 1)] (mapv out ["did" "send" "ask"])))
        (is (= ["w2"] (mapv #(get % "id") (get state "queue"))))
        (is (nil? (get state "named")) "a name heard on an answer to a sending under the pairing before is not this one's")))))

(deftest a-write-that-replaces-a-thing-is-not-queued-with-another-to-it
  (let [mark  (fn [page] {"route" "annotate" "body" {"page" page} "kind" "add" "about" page "alters" page "doc" (str "annotate " page)})
        save  (fn [page] {"route" "save-page" "body" {"ref" page "base" 7} "kind" "set" "expect" 7 "expects" "base" "about" page
                          "replaces" page "doc" (str "save " page)})
        write (fn [id w] {"op" "write" "id" id "write" w})
        named (get (outbox/step outbox/none {"op" "paired" "name" "n-one"}) "state")]
    (testing "a part of it changed, then the whole written: the second is declined, and it is said why"
      (let [[[state [_ out]] events] (traced #(steps named [(write "w1" (mark "p")) (write "w2" (save "p"))]))]
        (is (= "refused" (get out "did")))
        (is (= "Not made: save p — an earlier change to p (annotate p) has not reached the server yet. Make it again once it has."
               (get out "why")))
        (is (= ["w1"] (mapv #(get % "id") (get state "queue"))))
        (is (= [] (get state "drafts")) "not a draft: it was never the device's to send")
        (is (not (contains? out "keep")))
        (is (= ["Write" "Send"] (mapv :act events)) "no step of the device's")))
    (testing "the whole written twice, or a part changed behind it"
      (doseq [second-write [(save "p") (mark "p")]]
        (let [[state [_ out]] (steps named [(write "w1" (save "p")) (write "w2" second-write)])]
          (is (= "refused" (get out "did")))
          (is (re-find #"an earlier change to p \(save p\) has not reached the server yet" (get out "why")))
          (is (= ["w1"] (mapv #(get % "id") (get state "queue")))))))
    (testing "two parts changed, another thing, or a write that says neither: queued"
      (is (= ["queued" "queued" "queued" "queued"]
             (mapv #(get % "did") (second (steps named [(write "w1" (mark "p")) (write "w2" (mark "p")) (write "w3" (save "q"))
                                                         (write "w4" (note "p" "a reply changes no page"))]))))))
    (testing "answered, the first is out of the way"
      (let [[_ [_ _ out]] (steps named [(write "w1" (mark "p")) {"op" "answer" "id" "w1" "under" 0 "status" 200 "outcome" "applied"}
                                        (write "w2" (save "p"))])]
        (is (= "queued" (get out "did")))))
    (testing "a draft made again is held to the same"
      (let [[state [_ _ _ out]] (steps named [(write "w1" (save "p"))
                                              {"op" "answer" "id" "w1" "under" 0 "status" 403 "outcome" "refused"}
                                              (write "w2" (mark "p")) {"op" "redo" "draft" "w1"}])]
        (is (= "refused" (get out "did")))
        (is (re-find #"has not reached the server yet" (get out "why")))
        (is (= ["w1"] (mapv #(get % "id") (get state "drafts"))) "and is kept")))))

(deftest a-device-does-not-name-a-pairing-not-in-force-for-good
  (let [w1      {"op" "write" "id" "w1" "write" (note "task:1" "one")}
        refusal (fn [under named] {"op" "answer" "id" "w1" "under" under "status" 401 "outcome" "refused" "pairing" named})]
    (testing "a name on an answer to a request made under a pairing since left is not heard"
      ;; paired, its name never heard; a read made; paired again and told the new name;
      ;; the read's answer comes late, with the name of the pairing it was made under
      (let [[state [_ _ late same now]] (steps outbox/none [{"op" "paired"}
                                                             {"op" "paired" "name" "n-two" "under" 1}
                                                             {"op" "paired" "name" "n-one" "under" 0}
                                                             {"op" "paired" "name" "n-two" "under" 1}
                                                             w1])]
        (is (= ["stale" "same"] (mapv #(get % "did") [late same])))
        (is (= [1 "n-two" {"n-two" 1}] (mapv state ["pairing" "named" "pairings"])) "not taken for a new pairing")
        (is (= {"Write-Id" "w1" "Write-Pairing" "n-two"} (get-in now ["send" "headers"]))))
      (testing "nor is another than the one it knows, but from a refusal: the answer may have come late"
        (is (= "same" (get (outbox/step (get (outbox/step outbox/none {"op" "paired" "name" "n-one"}) "state")
                                          {"op" "paired" "name" "n-two"})
                             "did")))))
    (testing "the server refuses a sending that named the present pairing, and names another: the device is on that one"
      ;; the device's operations were changed (n-two) while a read under n-one was out,
      ;; whose late answer is the first it hears a name from
      (let [[wrong [_ _ sent]] (steps outbox/none [{"op" "paired"}
                                                   {"op" "paired" "name" "n-one" "under" 1}
                                                   w1])
            [[state [out]] events] (traced #(steps wrong [(refusal 1 "n-two")]))]
        (is (= [1 "n-one"] (mapv wrong ["pairing" "named"])) "what the first half cannot tell")
        (is (= "n-one" (get-in sent ["send" "headers" "Write-Pairing"])))
        (is (= ["again" "w1" "refused under a pairing since ended"] (mapv out ["did" "id" "why"])))
        (is (= [2 "n-two" {"n-two" 2 "n-one" 1}] (mapv state ["pairing" "named" "pairings"])) "counted on")
        (is (= ["w1"] (mapv #(get % "id") (get state "queue"))) "not a draft")
        (is (= [{:act "Hear" :c "c1" :p 2} {:act "RecvAck" :c "c1" :id "w1" :outcome "refused" :p 1} {:act "Send" :c "c1" :id "w1" :p 2}] events))
        (testing "and the write goes again under its own id, naming it"
          (let [[after [done]] (steps state [{"op" "answer" "id" "w1" "under" 2 "status" 200 "outcome" "applied" "pairing" "n-two"}])]
            (is (= [{"Write-Id" "w1" "Write-Pairing" "n-two"} 2] [(get-in out ["send" "headers"]) (get-in out ["send" "under"])]))
            (is (= "applied" (get done "did")))
            (is (= [] (get after "drafts")))))
        (testing "a refusal that names the pairing the sending named is the present one's: a draft"
          (let [[after [out]] (steps wrong [(refusal 1 "n-one")])]
            (is (= "refused" (get out "did")))
            (is (= ["w1"] (mapv #(get % "id") (get after "drafts"))))))
        (testing "a refusal of a sending under a pairing since left moves nothing"
          (let [[after [out]] (steps state [(refusal 1 "n-one")])]
            (is (= "stale" (get out "did")) "it says nothing of the present one")
            (is (= [2 "n-two" ["w1"]] [(get after "pairing") (get after "named") (mapv #(get % "id") (get after "queue"))]))))))))

(deftest kept-and-taken-up-again
  (let [[state] (steps outbox/none [{"op" "load" "kept" nil "c" "phone"}
                                    {"op" "paired" "name" "n-one"}
                                    {"op" "write" "id" "w1" "write" (note "task:1" "a")}
                                    {"op" "write" "id" "w2" "write" (change "task:1" "open" "doing")}
                                    {"op" "answer" "id" "w1" "status" 409 "outcome" "conflict"}])
        text    (json/write (outbox/kept state))]
    (is (= "w2" (get state "flying")))
    (testing "the app killed and started: the queue and the drafts as they were, nothing on its way"
      (let [[again events] (traced #(get (outbox/step nil {"op" "load" "kept" (platform/read-json text)}) "state"))]
        (is (= (outbox/kept state) again))
        (is (nil? (get again "flying")))
        (is (= [] events))
        (testing "and the oldest is sent again, under the id it had"
          (let [[out events] (traced #(outbox/step again {"op" "send"}))]
            (is (= "w2" (get-in out ["send" "id"])))
            (is (= [{:act "Send" :c "phone" :id "w2" :p 0}] events))))))
    (testing "what was kept of nothing, or is not an outbox, is an empty one"
      (is (= outbox/none (get (outbox/step nil {"op" "load" "kept" nil}) "state")))
      (is (= outbox/none (get (outbox/step nil {"op" "load" "kept" "garbage"}) "state"))))))

(deftest the-copy-is-brought-along-only-when-nothing-waits
  (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}])]
    (is (outbox/holds? state) "held while a write is queued")
    (is (= [] (outbox/settled state)))
    (testing "once it is answered the copy may be brought along, and what was shown of the write is the copy's"
      (let [after (get (outbox/step state {"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}) "state")
            [out events] (traced #(outbox/step after {"op" "refreshed" "ids" ["w1"]}))]
        (is (not (outbox/holds? after)))
        (is (= ["w1"] (outbox/settled after)))
        (is (= "refreshed" (get out "did")))
        (is (= [] (outbox/settled (get out "state"))))
        (is (= [{:act "Refresh" :c "c1" :kept []}] events))
        (testing "one the server's graph does not have yet stays shown"
          (let [[out events] (traced #(outbox/step after {"op" "refreshed" "ids" []}))]
            (is (= ["w1"] (outbox/settled (get out "state"))))
            (is (= [{:act "Refresh" :c "c1" :kept ["w1"]}] events))))))))

(deftest what-is-said-of-it
  (is (nil? (outbox/says outbox/none)))
  (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (note "a" "x")}])]
    (is (= "1 change waits to be sent" (outbox/says state)))
    (let [[state] (steps state [{"op" "write" "id" "w2" "write" (note "a" "y")}
                                {"op" "answer" "id" "w1" "status" 400 "outcome" "refused"}])]
      (is (= "1 change waits to be sent; 1 was not made: kept as a draft" (outbox/says state))))))

;; ----------------------------------------------------------- laid over the copy

(def ^:private schema {:object/id {:db/unique :db.unique/identity}})

(defn- copy []
  (d/db-with (d/empty-db schema) [{:object/id "task:1" :task/status "open" :task/title "One"}
                                  {:object/id "task:2" :task/status "open"}]))

(defn- held [db object k] (get (d/entity db (d/entid db [:object/id object])) k))

(deftest the-copy-shows-the-devices-own-writes-at-once
  (let [db (copy)
        [state] (steps unnamed [{"op" "write" "id" "w1" "write" (change "task:1" "open" "doing")}
                                    {"op" "write" "id" "w2"
                                     "write" (outbox/request ["change" "task:1" ":task/status" "doing" "done" ":task/outcome" "drawn"])}
                                    {"op" "write" "id" "w3" "write" (note "task:2" "a note lays nothing")}])
        over (outbox/lay db :object/id state)]
    (is (= "done" (held over "task:1" :task/status)) "one write built on another")
    (is (= "drawn" (held over "task:1" :task/outcome)))
    (is (= "One" (held over "task:1" :task/title)))
    (is (= "open" (held over "task:2" :task/status)))
    (testing "the copy itself is as the server sent it"
      (is (= "open" (held db "task:1" :task/status)))
      (is (identical? db (outbox/lay db :object/id outbox/none))))
    (testing "applied, it is shown still, until the copy is the server's"
      (let [[after] (steps state [{"op" "answer" "id" "w1" "status" 200 "outcome" "applied"}
                                  {"op" "answer" "id" "w2" "status" 200 "outcome" "applied"}
                                  {"op" "answer" "id" "w3" "status" 200 "outcome" "applied"}])]
        (is (= "done" (held (outbox/lay db :object/id after) "task:1" :task/status)))
        (let [fresh (get (outbox/step after {"op" "refreshed" "ids" ["w1" "w2"]}) "state")]
          (is (identical? db (outbox/lay db :object/id fresh))))))
    (testing "not taken, it is shown no longer"
      (let [[after] (steps state [{"op" "answer" "id" "w1" "status" 409 "outcome" "conflict" "body" {"current" "dropped"}}])]
        (is (= "open" (held (outbox/lay db :object/id after) "task:1" :task/status))
            "nor what built on it: the object does not hold what that saw")
        (testing "and the draft kept of it is a fact of what is drawn: what a command that needs one asks"
          (let [drafts '[:find [?id ...] :where [_ :moldable/draft ?id]]]
            (is (= ["w1"] (d/q drafts (outbox/lay db :object/id after))))
            (is (= [] (vec (d/q drafts (outbox/lay db :object/id state)))))
            (is (= [] (vec (d/q drafts db))) "the copy holds none of it")))))
    (testing "one applied is shown whatever the copy holds: what it built on was not taken, and someone else had done the same"
      (let [[after] (steps state [{"op" "answer" "id" "w1" "status" 409 "outcome" "conflict" "body" {"current" "doing"}}
                                  {"op" "answer" "id" "w2" "status" 200 "outcome" "applied"}])]
        (is (= "done" (held (outbox/lay db :object/id after) "task:1" :task/status)))))
    (testing "a move is laid only over what the server makes it from, and all it sets or nothing"
      (let [move  (fn [from new said] {"route" "move" "body" {} "kind" "set" "about" "task:1"
                                       "lays" [{"object" "task:1" "attr" ":task/status" "from" from "new" new}
                                               {"object" "task:1" "attr" ":task/outcome" "new" said}]})
            [state] (steps unnamed [{"op" "write" "id" "w1" "write" (move ["open" "doing"] "done" "drawn")}
                                    {"op" "write" "id" "w2" "write" (move ["open"] "doing" "begun")}])
            over    (outbox/lay db :object/id state)]
        (is (= "done" (held over "task:1" :task/status)))
        (is (= "drawn" (held over "task:1" :task/outcome)))))
    (testing "a write that takes a value away, and one of an object the copy lacks"
      (let [[state] (steps unnamed [{"op" "write" "id" "w1" "write" (change "task:2" "open" nil)}
                                        {"op" "write" "id" "w2" "write" (change "task:9" "open" "doing")}])
            over (outbox/lay db :object/id state)]
        (is (nil? (held over "task:2" :task/status)))
        (is (nil? (d/entid over [:object/id "task:9"])))))))

;; ------------------------------------------------- made-up schedules, a server beside it

(defn- server-handle
  "A server as SyncWrites has it: one value, a record of what it answered each id, and
  the device's pairing — ended or in force, named on every answer while it is, and a
  write that names another than the one in force refused before anything is looked up.
  (`names?` false: a server that judges a write by the pairing in force when it arrives.)"
  [{:keys [value record applied paired gen names?] :as server} {:strs [headers body under]}]
  (let [id    (get headers "Write-Id")
        name  (str "n" gen)
        said  (fn [status outcome body]
                (cond-> {"id" id "under" under "status" status "outcome" outcome "body" body}
                  paired (assoc "pairing" name)))]
    (cond
      (not paired)
      [server (said 403 "refused" {"error" "not paired"})]
      (and names? (some? (get headers "Write-Pairing")) (not= name (get headers "Write-Pairing")))
      [server (said 401 "refused" {"error" "another pairing"})]
      :else
      (if-let [was (get record id)]
        [server (said (if (= "applied" was) 200 409) was {"current" value})]
        (let [did (if (or (not (contains? body "old")) (= value (get body "old"))) "applied" "conflict")]
          [(cond-> (assoc-in server [:record id] did)
             (= "applied" did) (assoc :applied (update applied id (fnil inc 0)))
             (and (= "applied" did) (contains? body "old")) (assoc :value (get body "new")))
           (said (if (= "applied" did) 200 409) did {"current" value})])))))

(defn- run-schedule
  "A device and a server driven by numbers (`picks`: what happens next, made from a seed):
  writes made, the oldest sent, requests and answers lost or delivered twice, the app
  killed and started from what it kept, someone else changing the value, the device's
  pairing ended and the device paired again — told the new one's name, told only that it
  was, or not told — a refused draft made again. -> what held at
  the end, checked at every step: a write is queued, or it was said what became of it —
  and one said not made is not made behind that, however late a sending of it arrives."
  [seed n & {:keys [names?] :or {names? true}}]
  (let [next-pick (fn [x] (mod (+ (* x 1103515245) 12345) 2147483648))]
    (loop [x seed, i 0, made 0
           ;; (the device has heard its pairing's name, as its first catching up tells it)
           outbox (get (outbox/step outbox/none {"op" "paired" "name" "n0"}) "state")
           server {:value "v0" :record {} :applied {} :paired true :gen 0 :names? names?}
           net [] ; requests and answers on their way
           told {}]
      (let [queued  (set (map #(get % "id") (get outbox "queue")))
            drafted (set (map #(get % "id") (get outbox "drafts")))]
        ;; NeverSilentlyLost, of the outbox as it is held and as it would be taken up again
        (doseq [id (map #(str "w" %) (range 1 (inc made)))]
          (assert (or (queued id) (contains? told id)) (str "lost without a word: " id " (seed " seed ", step " i ")"))
          (assert (not (and (queued id) (contains? told id))) (str "said and still queued: " id))
          (when (= "applied" (told id)) (assert (= 1 (get (:applied server) id)) (str "said applied, applied " (get (:applied server) id) " times: " id)))
          (when (#{"conflict" "refused"} (told id))
            (assert (drafted id) (str "not taken and not kept: " id)))
          ;; ("refused" says less than there is: a device whose pairing ended is told
          ;; nothing else of a write applied before that, its answer lost)
          (when (= "conflict" (told id))
            (assert (nil? (get (:applied server) id)) (str "said not made, yet made: " id))))
        (assert (every? #(<= % 1) (vals (:applied server))) "applied more than once")
        (if (>= i n)
          {:made made :told told :queued (count queued) :server server}
          (let [x    (next-pick x)
                pick (mod (quot x 65536) 13)
                ;; -> [the outbox after, what it sent, what was said of each write]
                take-step (fn [outbox op]
                            (let [out (outbox/step outbox op)]
                              [(get out "state")
                               (cond-> []
                                 (get out "send") (conj [:request (get out "send")])
                                 ;; (what it asks first, where it cannot name its pairing)
                                 (get out "ask")  (conj [:ask (get out "ask")]))
                               (cond-> told (#{"applied" "conflict" "refused"} (get out "did")) (assoc (get out "id") (get out "did")))]))]
            (cond
              ;; a write is made: a change from what the server holds now, or a note
              (and (<= pick 1) (< made 12))
              (let [id (str "w" (inc made))
                    w  (if (even? (quot x 7))
                         (outbox/request ["change" "o" ":a/v" (:value server) id])
                         {"route" "reply" "body" {"text" id} "kind" "add"})
                    [o sent told] (take-step outbox {"op" "write" "id" id "write" w})]
                (recur x (inc i) (inc made) o server (into net sent) told))
              ;; the port gives up on what is on its way and asks again (the network came back)
              (= pick 2)
              (let [[o _ _]    (take-step outbox (if (get outbox "asking")
                                                    {"op" "asked" "under" (get outbox "pairing" 0) "error" "gave up"}
                                                    {"op" "answer" "id" (get outbox "flying") "error" "gave up"}))
                    [o sent _] (take-step o {"op" "send"})]
                (recur x (inc i) made o server (into net sent) told))
              ;; something on its way is lost
              (and (= pick 3) (seq net))
              (recur x (inc i) made outbox server (vec (rest net)) told)
              ;; the app is killed and started from what it kept
              (= pick 4)
              (recur x (inc i) made
                     (get (outbox/step nil {"op" "load" "kept" (platform/read-json (json/write (outbox/kept outbox)))}) "state")
                     server net told)
              ;; someone else changes the value
              (= pick 5)
              (recur x (inc i) made outbox (assoc server :value (str "e" i)) net told)
              ;; the device's pairing is ended; or, ended, the device is paired again — and
              ;; is told the new one's name there, or only that it was paired again, or
              ;; nothing (its operations were changed) and hears of it from the next answer
              (= pick 10)
              (if (:paired server)
                (recur x (inc i) made outbox (assoc server :paired false) net told)
                (let [server (-> server (assoc :paired true) (update :gen inc))
                      [o sent told] (case (mod (quot x 5) 3)
                                      0 (take-step outbox {"op" "paired" "name" (str "n" (:gen server))})
                                      1 (take-step outbox {"op" "paired"})
                                      [outbox [] told])]
                  (recur x (inc i) made o server (into net sent) told)))
              ;; a draft the server refused is made again
              (and (= pick 11) (some #(= "refused" (get % "outcome")) (get outbox "drafts")))
              (let [id (get (first (filter #(= "refused" (get % "outcome")) (get outbox "drafts"))) "id")
                    [o sent told] (take-step outbox {"op" "redo" "draft" id})]
                (recur x (inc i) made o server (into net sent) (dissoc told id)))
              ;; something on its way arrives — and, now and then, arrives again later
              (seq net)
              (let [[kind m] (first net)
                    twice?   (zero? (mod (quot x 3) 4))
                    net      (cond-> (vec (rest net)) twice? (conj [kind m]))]
                (case kind
                  ;; the read made for the pairing's name: answered as any request is
                  :ask
                  (recur x (inc i) made outbox server
                         (conj net [:asked (cond-> {"under" (get m "under") "status" (if (:paired server) 200 403)}
                                             (:paired server) (assoc "pairing" (str "n" (:gen server))))])
                         told)
                  :asked
                  (let [[o sent told] (take-step outbox (assoc m "op" "asked"))]
                    (recur x (inc i) made o server (into net sent) told))
                  :request
                  (let [id (get-in m ["headers" "Write-Id"])
                        [after ack] (server-handle server m)]
                    ;; NoneBehind: made only while the device shows it as pending
                    (assert (or (= (:applied after) (:applied server)) (not (contains? told id)))
                            (str "made behind what the device was told (" (told id) "): " id " (seed " seed ", step " i ")"))
                    (recur x (inc i) made outbox after (conj net [:answer ack]) told))
                  :answer
                  (let [[o sent told] (take-step outbox (assoc m "op" "answer"))]
                    (recur x (inc i) made o server (into net sent) told))))
              :else (recur x (inc i) made outbox server net told))))))))

(deftest never-lost-without-a-word-and-applied-at-most-once
  (doseq [seed (range 1 201)]
    (let [{:keys [made told queued]} (run-schedule seed 300)]
      (is (= made (+ queued (count told))) (str "seed " seed))))
  (testing "the schedules do reach what they are for"
    (let [all (map #(run-schedule % 300) (range 1 201))]
      (is (some #(some #{"conflict"} (vals (:told %))) all))
      (is (some #(some #{"applied"} (vals (:told %))) all))
      (is (some #(some #{"refused"} (vals (:told %))) all))
      (is (some #(pos? (:gen (:server %))) all))
      (is (some #(pos? (:made %)) all))))
  (testing "a server that judges a write by the pairing in force when it arrives makes one behind a draft"
    (is (some (fn [seed]
                (try (run-schedule seed 300 :names? false) false
                     (catch #?(:clj AssertionError :cljs js/Error) e
                       (boolean (re-find #"made behind what the device was told" (str (ex-message e)))))))
              (range 1 201)))))
