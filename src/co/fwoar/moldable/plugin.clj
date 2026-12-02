(ns co.fwoar.moldable.plugin
  "Plugins: code an application loads when it starts, from files — not compiled
  into it.

  A plugin is one name and one or two files in a plugins directory:

    <name>.clj    runs in the server (the JVM): ordinary Clojure, loaded as a file
    <name>.cljs   runs in the browser: ClojureScript compiled as a bundle of its
                  own (<name>.js beside it: co.fwoar.moldable.build), which the
                  page adds as a script and which meets the page at one interface
                  (co.fwoar.moldable.plugins, co.fwoar.moldable.plugin.api)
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
  resource plugins/<name>.clj (or .cljc) -> results, as `load-dir!`. `idle` is
  {name why}: plugins there are that are not to be loaded now (a provider whose
  key the environment lacks) — what one registered before is dropped, and it is
  reported with :inactive why. What an earlier call reported of other names is
  kept: a framework's plugins and an application's are loaded by a call each."
  ([names] (load-bundled! names nil))
  ([names idle]
  (let [results
        (vec (for [name names
                   :let [path (str "plugins/" name)]]
               (cond
                 (contains? idle name)
                 (do (forget! name)
                     {:name name :file (str "classpath:" path) :bundled? true :inactive (get idle name)})
                 (or (io/resource (str path ".clj")) (io/resource (str path ".cljc")))
                 (assoc (loading name (str "classpath:" path) #(load (str "/" path))) :bundled? true)
                 :else
                 {:name name :file (str "classpath:" path) :bundled? true :error "not on the classpath"})))]
    (swap! registry update-in [:loaded :bundled]
           (fn [before] (into (vec (remove (comp (set names) :name) before)) results)))
    results)))

(defn loaded "What the last load of a directory (or :bundled) reported, or nil." [dir]
  (get-in @registry [:loaded (if (instance? File dir) (.getPath ^File dir) dir)]))

;; ------------------------------------------------------- the browser's bundles
;;
;; A plugin's browser half is compiled, apart from the page's script, into a
;; bundle of its own beside its source (co.fwoar.moldable.build): <name>.js,
;; whose first line says what text it was compiled from.

(defn- sha256 [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn stamp-line
  "The first line of a bundle compiled from this source text."
  [source]
  (str "// moldable-plugin: " (sha256 source) " (compiled by co.fwoar.moldable.build — do not edit)"))

(defn bundle-file "Where a browser plugin's bundle is: <name>.js beside its source." ^File [^File source]
  (io/file (.getParentFile source) (str (second (re-matches #"(.*)\.cljc?s?" (.getName source))) ".js")))

(defn bundle-state
  "Is a browser plugin's bundle there and compiled from its source as it now
  stands? -> :current, :stale or :missing."
  [^File source]
  (let [f (bundle-file source)]
    (cond
      (not (.isFile f)) :missing
      (= (stamp-line (slurp source :encoding "UTF-8"))
         (with-open [r (io/reader f)] (first (line-seq r)))) :current
      :else :stale)))

(defn browser-plugins
  "The plugins of a directory that run in the browser -> [{:name :source File
  :bundle File :state} ...], in name order."
  [^File dir]
  (vec (for [{:keys [name browser]} (sources dir) :when browser]
         {:name name :source browser :bundle (bundle-file browser) :state (bundle-state browser)})))

(defn browser-scripts
  "What a page is told of a directory's plugins: [{\"name\" \"script\"} ...] — each
  bundle that exists, at `prefix`/<name>.js (a stale one is served: it is what
  was built), in name order."
  [^File dir prefix]
  (vec (for [{:keys [name state]} (browser-plugins dir) :when (not= :missing state)]
         {"name" name "script" (str prefix "/" name ".js")})))

(defn bundle
  "The bundle of the browser plugin called `name`, or nil: for whoever serves it."
  ^File [^File dir name]
  (when (re-matches #"[A-Za-z0-9_-]+" (str name))
    (some (fn [{n :name ^File f :bundle state :state}] (when (and (= n name) (not= :missing state)) f))
          (browser-plugins dir))))
