(ns co.fwoar.moldable.build
  "Compile the plugins that run in the browser, each as its own bundle.

    clojure -M:cljs -m co.fwoar.moldable.build [DIR]      (DIR: the plugins directory; default plugins)

  For every <name>.cljs or <name>.cljc in DIR whose bundle is missing or was
  built from other text, shadow-cljs compiles the namespace plugins.<name>
  (optimized, wrapped in a function so its names are its own) and the script is
  written beside its source as <name>.js, stamped with a hash of the source:
  co.fwoar.moldable.plugin says from the stamp whether a bundle is current.
  --all compiles every one; --watch goes on, compiling a plugin when its
  source changes.

  The compiler finds plugins.<name> under a directory that holds a link named
  `plugins` to DIR (target/plugin-src, which the classpath of whoever runs this
  must name): the application's other sources are not on the path twice.

  It needs shadow-cljs on the classpath (an alias of the application's, not a
  dependency of the framework): this is a build step, run where the
  application is built. What is deployed carries the bundles."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.plugin :as plugin])
  (:import (java.io File)
           (java.nio.file Files)))

(def link-root "The directory, on the classpath, that holds the link to the plugins." "target/plugin-src")

(defn- link!
  "Make <link-root>/plugins a link to the plugins directory."
  [^File dir]
  (let [root (io/file link-root)
        link (.toPath (io/file root "plugins"))
        to   (.toPath (.getCanonicalFile dir))]
    (.mkdirs root)
    (when-not (and (Files/isSymbolicLink link) (= to (.toRealPath link (make-array java.nio.file.LinkOption 0))))
      (Files/deleteIfExists link)
      (Files/createSymbolicLink link to (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- compile!
  "Compile one plugin -> the file written, or throws."
  [{:keys [name ^File browser]}]
  (let [;; shadow-cljs is found when this runs, not when it is compiled: the framework
        ;; does not depend on it. (`with-runtime` is a macro: the compiler's own
        ;; runtime for one build, with no server started.)
        release (fn [config opts]
                  (require 'shadow.cljs.devtools.api)
                  (eval (list 'shadow.cljs.devtools.api/with-runtime
                              (list 'shadow.cljs.devtools.api/release* (list 'quote config) opts))))
        out     (io/file "target" "plugins" name)
        ns-sym  (symbol (str "plugins." (.replace ^String name "_" "-")))]
    (release {:build-id   (keyword (str "plugin-" name))
              :target     :browser
              :output-dir (.getPath out)
              :asset-path "/"
              :modules    {:plugin {:entries [ns-sym]}}
              ;; its names are its own: the page's script and the other plugins' are beside it
              :compiler-options {:output-wrapper true}}
             {})
    (let [built (io/file out "plugin.js")
          to    (plugin/bundle-file browser)]
      (when-not (.isFile built) (throw (ex-info (str "no script was written for " name) {})))
      (spit to (str (plugin/stamp-line (slurp browser :encoding "UTF-8")) "\n" (slurp built :encoding "UTF-8"))
            :encoding "UTF-8")
      to)))

(defn build!
  "Compile the browser plugins of a directory that need it (`all?`: every one)
  -> [{:name :file :error?} ...] for those compiled."
  ([dir] (build! dir false))
  ([^File dir all?]
   (link! dir)
   (vec (for [{:keys [name browser] :as p} (plugin/sources dir)
              :when (and browser (or all? (not= :current (plugin/bundle-state browser))))]
          (try
            (let [^File f (compile! p)]
              (println (str "compiled " name " -> " (.getPath f) " (" (.length f) " bytes)"))
              {:name name :file (.getPath f)})
            (catch Throwable e
              (binding [*out* *err*]
                (println (str "the plugin " name " did not compile: " (or (ex-message e) (str e)))))
              {:name name :error (or (ex-message e) (str e))}))))))

(defn -main [& args]
  (let [dir    (io/file (or (first (remove #(str/starts-with? % "--") args)) "plugins"))
        all?   (boolean (some #{"--all"} args))
        watch? (boolean (some #{"--watch"} args))
        failed (some :error (build! dir all?))]
    (if watch?
      (do (println (str "watching " (.getPath dir) " (a plugin is compiled when its source changes)"))
          (loop []
            (Thread/sleep 800)
            (build! dir false)
            (recur)))
      (do (shutdown-agents)
          (System/exit (if failed 1 0))))))
