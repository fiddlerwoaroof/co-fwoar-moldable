(ns co.fwoar.moldable.trace
  "A trace of what the sync did, one event for each step the specification names
  (spec/sync: an action of CatchUp or SyncWrites), so that a run of the real code can be
  checked as a behaviour of the specification (wiki page sync-spec).

  Code that takes a step says so here with `emit!`: a map whose `:act` is the action's name
  in the specification and whose other keys are what the action is of (a write's id, the
  outcome answered). Nothing is kept or written unless a sink was given: without one,
  `emit!` does nothing, and a sink never changes what the code does.")

(defonce ^:private sinks (atom {}))

(defn sink!
  "Send every event to `f` (a function of the event), under `key`; nil takes it away."
  [key f]
  (if f (swap! sinks assoc key f) (swap! sinks dissoc key))
  nil)

(defn emit!
  "Say that a step was taken: `event` is {:act \"Handle\" …}. -> nil."
  [event]
  (doseq [f (vals @sinks)] (f event))
  nil)
