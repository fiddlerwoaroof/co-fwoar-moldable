(ns co.fwoar.moldable.plugin
  "Plugins: code an application loads when it starts, from files — not compiled
  into it.

  A plugin is one name and one or two files in a plugins directory:

    <name>.clj    runs in the server (the JVM): ordinary Clojure, loaded as a file
    <name>.cljs   runs in the browser: ClojureScript, sent to the page as text and
                  evaluated there (co.fwoar.moldable.plugins)
    <name>.cljc   runs in both, with reader conditionals where they differ — a
                  component that draws on the server and behaves in the browser
                  (a <name>.clj beside a <name>.cljs is the same plugin in two files)

  What a plugin does it does by registering: a component
  (co.fwoar.moldable.ui/register!), a capability, commands and effects, a model
  provider (co.fwoar.moldable.models/provider!), whatever an application adds
  with `register!` here (a command of its command line). Registrations are
  owned: a plugin may not replace what the program or another plugin
  registered, and loading a plugin again replaces its own.

  An application may also ship plugins of its own, on the classpath
  (`load-bundled!`): the same kind of file, loaded the same way, there before
  any directory's.

  A plugin has the whole classpath and no sandbox: it is the operator's code,
  as trusted as the program. One that fails to load is reported and skipped."
  (:require [clojure.java.io :as io])
  (:import (java.io File)))

(defonce ^:private registry
  ;; :things [{:kind :id :plugin …spec} ...] in registration order;
  ;; :loaded {key [result ...]} what each load reported
  (atom {:things [] :loaded {}}))

(def ^:dynamic *plugin*
  "The name of the plugin being loaded, nil while the program's own namespaces load."
  nil)

(defn- fail [& msg] (throw (ex-info (apply str msg) {:wiki/error true})))

(defn- owner-name [owner] (if owner (str "the plugin " owner) "the program"))

(defn register!
  "Register `spec` (a map) as the `kind` called `id` — a provider, a command —
  for whoever is loading (`*plugin*`). `what` names the kind in a message. A
  registration of the same kind and id by the same owner is replaced (and moves
  last); by another owner it is refused."
  ([kind id spec] (register! kind id spec (name kind)))
  ([kind id spec what]
   (swap! registry
          (fn [reg]
            (let [existing (first (filter #(and (= kind (:kind %)) (= id (:id %))) (:things reg)))]
              (when (and existing (not= (:plugin existing) *plugin*))
                (fail "the " what " " id " belongs to " (owner-name (:plugin existing))
                      "; " (owner-name *plugin*) " may not replace it"))
              (update reg :things
                      (fn [ts] (conj (vec (remove #(and (= kind (:kind %)) (= id (:id %))) ts))
                                     (assoc spec :kind kind :id id :plugin *plugin*)))))))
   id))

(defn registered "Everything registered as a `kind`, in registration order." [kind]
  (filterv #(= kind (:kind %)) (:things @registry)))

(defn forget!
  "Drop what a plugin registered (before loading it again)."
  [plugin]
  (swap! registry update :things (fn [ts] (vec (remove #(= plugin (:plugin %)) ts)))))

;; ------------------------------------------------------------------ the files

(defn sources
  "The plugins in a directory -> [{:name :server File|nil :browser File|nil} ...]
  in name order: <name>.clj (server), <name>.cljs (browser), <name>.cljc (both)."
  [^File dir]
  (let [files (for [^File f (when (.isDirectory dir) (.listFiles dir))
                    :let [[_ n ext] (re-matches #"([^.].*)\.(clj|cljs|cljc)" (.getName f))]
                    :when (and n (.isFile f))]
                [n ext f])
        by    (group-by first files)]
    (vec (for [n (sort (keys by))
               :let [of (into {} (map (fn [[_ ext f]] [ext f])) (by n))]]
           {:name    n
            :server  (or (of "clj") (of "cljc"))
            :browser (or (of "cljs") (of "cljc"))}))))

(defn- ns-of [name] (symbol (str "plugins." (.replace ^String name "_" "-"))))

(defn- loading
  "Load one plugin's server side by `f` -> its result; a failure is reported on
  stderr, and what it had registered is dropped."
  [name where f]
  (forget! name)
  ;; its namespace from an earlier load is dropped first: after a REPL refresh it
  ;; still holds aliases to the namespaces that were replaced, and its ns form
  ;; would then fail ("Alias … already exists")
  (remove-ns (ns-of name))
  (try
    (binding [*plugin* name
              *ns* (the-ns 'user)] ; loading needs a bound *ns*
      (f))
    {:name name :file where}
    (catch Throwable e
      (forget! name)
      (let [why (or (ex-message (or (ex-cause e) e)) (str e))]
        (binding [*out* *err*]
          (println (str "the plugin " name " (" where ") did not load: " why)))
        {:name name :file where :error why}))))

(defn load-dir!
  "Load the server side of every plugin in a directory (again, if already
  loaded) -> [{:name :file :browser? :error?} ...]. `reserved` are names a
  directory's plugin may not take (the application's own)."
  ([dir] (load-dir! dir #{}))
  ([^File dir reserved]
   (let [results
         (vec (for [{:keys [name server browser]} (sources dir)
                    :let [^File shown (or server browser)]]
                (cond-> (cond
                          (contains? reserved name)
                          (let [why (str "the name " name " is a plugin of the program's own")]
                            (binding [*out* *err*]
                              (println (str "the plugin " name " (" (.getPath shown) ") did not load: " why)))
                            {:name name :file (.getPath shown) :error why})
                          server (loading name (.getPath ^File server) #(load-file (.getPath ^File server)))
                          :else  {:name name :file (.getPath shown)})
                  browser (assoc :browser? true))))]
     (swap! registry assoc-in [:loaded (.getPath dir)] results)
     results)))

(defn load-bundled!
  "Load the application's own plugins from the classpath: for each name the
  resource plugins/<name>.clj (or .cljc) -> results, as `load-dir!`."
  [names]
  (let [results
        (vec (for [name names
                   :let [path (str "plugins/" name)]]
               (if (or (io/resource (str path ".clj")) (io/resource (str path ".cljc")))
                 (assoc (loading name (str "classpath:" path) #(load (str "/" path))) :bundled? true)
                 {:name name :file (str "classpath:" path) :bundled? true :error "not on the classpath"})))]
    (swap! registry assoc-in [:loaded :bundled] results)
    results))

(defn loaded "What the last load of a directory (or :bundled) reported, or nil." [dir]
  (get-in @registry [:loaded (if (instance? File dir) (.getPath ^File dir) dir)]))

(defn browser-sources
  "What a page is sent of a directory's plugins: [{\"name\" \"file\" \"source\"} ...],
  the .cljs and .cljc files as text, in name order."
  [^File dir]
  (vec (for [{:keys [name browser]} (sources dir) :when browser]
         {"name" name "file" (.getName ^File browser) "source" (slurp browser :encoding "UTF-8")})))
