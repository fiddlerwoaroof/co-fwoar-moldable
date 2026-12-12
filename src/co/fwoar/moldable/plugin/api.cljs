(ns co.fwoar.moldable.plugin.api
  "For a plugin written in ClojureScript: the page's interface
  (`window.moldable` — co.fwoar.moldable.plugins) as functions of Clojure data.

  A plugin is compiled as its own bundle, so this namespace — and
  cljs.core — is compiled into it: what crosses to the page is plain JavaScript,
  converted here. Require this and nothing else of the framework's (its other
  namespaces would be a second copy of them, unknown to the page)."
  (:refer-clojure :exclude [update]))

(defn- page []
  (or (unchecked-get js/window "moldable")
      (throw (js/Error. "window.moldable is not there: a plugin's script is added by the page that runs it"))))

(defn- call [f & args] (.apply (unchecked-get (page) f) (page) (into-array args)))

(defn effect!
  "Say what an effect of the application's does: `f` is (fn [args at]) — the
  effect's arguments (a presentation is {:object :type :eid :el}), and the
  element the command came from — and answers whether the state changed, or a
  promise of that."
  [name f]
  (call "effect" name (fn [args at] (f (js->clj args :keywordize-keys true) at))))

(defn on-draw!
  "Have `f` (fn [root]) run on each drawn UI or part of one. `key` names the hook:
  give one, and reloading the plugin while it is worked on replaces the hook
  where it would otherwise add a second."
  ([f] (call "onDraw" f nil))
  ([key f] (call "onDraw" f (str key))))

(defn on-attach!
  "Have `f` (fn [root]) run when the listener is put on a UI's root; `key` as for `on-draw!`."
  ([f] (call "onAttach" f nil))
  ([key f] (call "onAttach" f (str key))))
(defn run-command! "Run a command [name arg ...] -> a promise." [command] (call "runCommand" (clj->js command)))
(defn publish! "A live source's rows." [source rows] (call "publish" source (clj->js rows)))
(defn state "The slots of the UI that is showing." [] (js->clj (call "state")))
(defn api "An address of the store." [& parts] (apply call "api" parts))
(defn fetch-json "-> a promise of the JSON answer, as Clojure data (string keys)." 
  ([url] (fetch-json url nil))
  ([url opts] (.then (call "fetchJson" url (clj->js opts)) js->clj)))
(defn navigate! "Go to an address inside the application." [href] (call "navigate" href))
(defn mount "The element a UI is shown in." [] (call "mount"))
(defn drawn
  "-> a promise of the drawing in flight having been applied (nothing the page
  began is still to end), of {:superseded n}."
  []
  (.then (call "drawn") (fn [out] (js->clj out :keywordize-keys true))))
