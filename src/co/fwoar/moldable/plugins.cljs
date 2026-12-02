(ns co.fwoar.moldable.plugins
  "Plugins in the browser: ClojureScript that was not compiled into the page.

  The server sends the text of each plugin that runs here (GET <api>/plugins:
  the .cljs and .cljc files of the plugins directory — co.fwoar.moldable.plugin)
  and it is evaluated, once, by an interpreter (SCI) that knows the framework's
  namespaces. So a plugin is written as any ClojureScript is —

      (ns plugins.hell

  The interpreter is large, so it is a script of its own
  (co.fwoar.moldable.plugins.sci), fetched only by a page that has a plugin to
  run: this namespace asks for the list and, if there is one, for that script
  (the host's :plugins-script)."
  (:require [co.fwoar.moldable.dom :as dom]))

(defonce ^{:doc "Namespaces an application adds for its plugins: name -> {symbol value} (see `expose!`)."}
  more (atom {}))

(defn expose!
  "Let plugins require a namespace of the application's own — or the renderer,
  where the page has it: `ns-name` (a symbol) with `vars`, {symbol value}.
  Before `load!`."
  [ns-name vars]
  (swap! more assoc ns-name vars)
  nil)

(defonce ^{:doc "What was loaded: [{:name :file :error?} ...]."} loaded (atom []))

(defonce ^{:doc "Set by the interpreter's script when it arrives: (fn [plugins]) -> what each did."}
  evaluator (atom nil))

(defn- script!
  "Add a script to the page -> a promise of its having run."
  [src]
  (js/Promise.
   (fn [resolve reject]
     (let [el (.createElement js/document "script")]
       (set! (.-src el) src)
       (set! (.-onload el) (fn [] (resolve true)))
       (set! (.-onerror el) (fn [] (reject (js/Error. (str src " did not load")))))
       (.appendChild (.-head js/document) el)))))

(defonce ^:private loading (atom nil))

(defn load!
  "Fetch and evaluate the plugins that run in the browser, once -> a promise
  that is done when they have run (it never fails: a page without its plugins
  is still the page)."
  []
  (or @loading
      (reset! loading
              (-> (dom/fetch-json (dom/api "plugins"))
                  (.then (fn [{:strs [plugins]}]
                           (when (seq plugins)
                             (-> (script! (:plugins-script @dom/host))
                                 (.then (fn [_] (reset! loaded (vec (@evaluator plugins))) nil))))))
                  (.catch (fn [e] (js/console.warn "plugins were not loaded:" e) nil))))))

;; what a test, or a person at the console, asks
(unchecked-set js/window "moldablePlugins" (fn [] (clj->js @loaded)))
