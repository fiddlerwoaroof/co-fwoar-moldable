(ns co.fwoar.moldable.run
  "Serve a project directory (co.fwoar.moldable.app) on http-kit:

    clojure -M:run [DIR] [PORT]     (from libs/moldable; DIR defaults to ., PORT to 8799)

  On the loopback interface only: whoever reaches the page can design the
  application."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.app :as app]
            [co.fwoar.moldable.models :as models]
            [org.httpkit.server :as http]))

(defn start!
  "Serve the project in `dir` on `port` -> the function that stops it. `env` is
  the environment (a map; `-main` passes the process's): the model providers it
  has a key for are activated (co.fwoar.moldable.models/activate!)."
  ([dir port] (start! dir port {}))
  ([dir port env]
  (let [root (.getCanonicalFile (io/file dir))]
    (models/activate! env)
    (.mkdirs (io/file root "ui"))
    (http/run-server (app/handler root) {:ip "127.0.0.1" :port port}))))

(defn -main [& [dir port]]
  (let [port (if port (Long/parseLong port) 8799)]
    ;; the entry point: the one place the process's environment is read
    (start! (or dir ".") port (into {} (System/getenv)))
    (println (str "moldable: " (.getCanonicalPath (io/file (or dir "."))) " at http://127.0.0.1:" port "/"))
    (println (str "model providers: " (str/join ", " (map :id (models/providers)))))
    @(promise)))
