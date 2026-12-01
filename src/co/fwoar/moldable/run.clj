(ns co.fwoar.moldable.run
  "Serve a project directory (co.fwoar.moldable.app) on http-kit:

    clojure -M:run [DIR] [PORT]     (from libs/moldable; DIR defaults to ., PORT to 8799)

  On the loopback interface only: whoever reaches the page can design the
  application."
  (:require [clojure.java.io :as io]
            [co.fwoar.moldable.app :as app]
            [org.httpkit.server :as http]))

(defn start!
  "Serve the project in `dir` on `port` -> the function that stops it."
  [dir port]
  (let [root (.getCanonicalFile (io/file dir))]
    (.mkdirs (io/file root "ui"))
    (http/run-server (app/handler root) {:ip "127.0.0.1" :port port})))

(defn -main [& [dir port]]
  (let [port (if port (Long/parseLong port) 8799)]
    (start! (or dir ".") port)
    (println (str "moldable: " (.getCanonicalPath (io/file (or dir "."))) " at http://127.0.0.1:" port "/"))
    @(promise)))
