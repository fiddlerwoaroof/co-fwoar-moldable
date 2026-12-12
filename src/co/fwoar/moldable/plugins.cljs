(ns co.fwoar.moldable.plugins
  "Plugins in the browser: scripts compiled apart from the page's own, and what
  they are given to work with.

  A plugin that runs in the browser (<name>.cljs or .cljc in the plugins
  directory) is compiled **as its own bundle** (co.fwoar.moldable.build ->
  <name>.js beside it), with its own copy of whatever it uses. The page asks
  which there are (GET <api>/plugins) and adds each script. Nothing of the
  page's compiled code is visible to it: the two meet at **one interface**,
  `window.moldable`, made of plain JavaScript values —

    version                    1
    effect(name, f)            what an effect of the application's does:
                               f(args, at) -> whether the state changed (or a
                               promise of that); args is an array, a presentation
                               an object {object, type, eid, el}
    onDraw(f, key)             f(root) on each drawn UI or part of one; `key`
                               (optional) names the hook: registered again under
                               it — code reloaded while it is worked on — it is
                               replaced, not added
    onAttach(f, key)           f(root) when the listener is put on a UI's root
    runCommand(command)        run a command [name, arg ...] -> a promise
    publish(source, rows)      a live source's rows (arrays)
    state()                    the slots of the UI that is showing
    api(part ...)              an address of the store
    fetchJson(url, opts)       -> a promise of the JSON answer; opts are
                               fetch's own (opts.signal, an AbortSignal, aborts
                               the request)
    navigate(href)             go to an address inside the application
    mount()                    the element a UI is shown in
    drawn()                    -> a promise of the drawing in flight having
                               been applied: resolved when nothing the page
                               began (a command, a drawing asked of the store,
                               what a drawing asks for afterwards) is still to
                               end — at once where nothing is. Its value says
                               how many drawings were superseded meanwhile:
                               {superseded: n}

  — so a plugin can be written in anything that compiles to a script. For one
  in ClojureScript, co.fwoar.moldable.plugin.api wraps the interface.

  A component is drawn by the server: the browser half of a plugin adds what the
  page does with it (an effect, a listener), not another way to draw it."
  (:require [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.dom :as dom]
            [co.fwoar.moldable.live :as live]))

(def interface
  "What a plugin's script is given: `window.moldable`."
  (js-obj
   "version"    1
   "effect"     (fn [name f]
                  (client/effect! name (fn [args at] (f (clj->js (vec (take-while some? args))) at)))
                  nil)
   "onDraw"     (fn [f key] (client/on-draw! key f) nil)
   "onAttach"   (fn [f key] (client/on-attach! key f) nil)
   "runCommand" (fn [command] (client/run-command! (js->clj command) {} nil))
   "publish"    (fn [source rows] (live/publish! source (js->clj rows)) nil)
   "state"      (fn [] (clj->js (:state @client/rt)))
   "api"        (fn [& parts] (apply dom/api parts))
   "fetchJson"  (fn [url opts] (-> (dom/fetch-json url (js->clj opts)) (.then clj->js)))
   "navigate"   (fn [href] (dom/navigate! href) nil)
   "mount"      (fn [] (dom/mount))
   "drawn"      (fn [] (client/when-drawn))))

(unchecked-set js/window "moldable" interface)

(defonce ^{:doc "What was loaded: [{:name :script :error?} ...]."} loaded (atom []))

(defn- script!
  "Add a script to the page -> a promise of what became of it."
  [{:strs [name script]}]
  (js/Promise.
   (fn [resolve _]
     (let [el (.createElement js/document "script")]
       (set! (.-src el) script)
       (set! (.-onload el) (fn [] (resolve {:name name :script script})))
       (set! (.-onerror el) (fn []
                              (js/console.error (str "the plugin " name " (" script ") did not load"))
                              (resolve {:name name :script script :error "did not load"})))
       (.appendChild (.-head js/document) el)))))

(defonce ^:private loading (atom nil))

(defn load!
  "Ask which plugins run in the browser and add their scripts, in name order,
  once -> a promise that is done when they have run (it never fails: a page
  without its plugins is still the page)."
  []
  (or @loading
      (reset! loading
              (-> (dom/fetch-json (dom/api "plugins"))
                  (.then (fn [{:strs [plugins]}]
                           (reduce (fn [done plugin]
                                     (.then done (fn [_] (.then (script! plugin) (fn [r] (swap! loaded conj r) nil)))))
                                   (js/Promise.resolve nil)
                                   plugins)))
                  (.catch (fn [e] (js/console.warn "plugins were not loaded:" e) nil))))))

;; what a test, or a person at the console, asks
(unchecked-set js/window "moldablePlugins" (fn [] (clj->js @loaded)))
