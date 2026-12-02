(ns co.fwoar.moldable.run
  "Serve a project directory (co.fwoar.moldable.app) on http-kit:

    clojure -M:run [DIR] [PORT] [--anonymous OPS|none] [--no-auth]
    clojure -M:run DIR cap mint|attenuate|inspect|revoke …     its capability tokens

  (from libs/moldable; DIR defaults to ., PORT to 8799.) On the loopback
  interface only.

  **Access is by capability** (co.fwoar.moldable.cap): a visitor with no token
  may only read (--anonymous says otherwise: a list of operations, or none);
  designing, editing the graph and asking a model need a token that allows them.
  Mint one with the `cap` command and sign in by opening
  http://127.0.0.1:PORT/#cap=<token> — the fragment is sent to no server; the
  page trades it for a session cookie. --no-auth turns the checking off.

  This is an entry point: the one place the process's environment is read. It is
  passed on as a map — the model providers it has a key for are activated
  (co.fwoar.moldable.models/activate!), and $MOLDABLE_SECRET, if set, is the
  root secret in place of the project's .moldable-secret."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [co.fwoar.moldable.app :as app]
            [co.fwoar.moldable.cap :as cap]
            [co.fwoar.moldable.models :as models]
            [org.httpkit.server :as http]))

(defn start!
  "Serve the project in `dir` on `port` -> the function that stops it. opts:
  :env (the environment, a map; `-main` passes the process's), :auth? and
  :anonymous (co.fwoar.moldable.app/handler's)."
  ([dir port] (start! dir port {}))
  ([dir port {:keys [env] :as opts}]
   (let [root (.getCanonicalFile (io/file dir))]
     (models/activate! (or env {}))
     (.mkdirs (io/file root "ui"))
     (http/run-server (app/handler root opts) {:ip "127.0.0.1" :port port}))))

(defn -main [& args]
  (let [env (into {} (System/getenv))]
    (if (= "cap" (second args))
      ;; the project's tokens: minted, narrowed, inspected, revoked
      (let [root (.getCanonicalFile (io/file (first args)))]
        (System/exit
         (try (cap/command (app/keeper root env) {:program "clojure -M:run DIR cap" :place "this project"} (drop 2 args))
              (catch clojure.lang.ExceptionInfo e
                (binding [*out* *err*] (println (ex-message e)))
                1))))
      (let [flag?     #(str/starts-with? (str %) "--")
            value     (fn [flag] (second (drop-while #(not= flag %) args)))
            plain     (loop [xs args out []]
                        (cond (empty? xs) out
                              (= "--anonymous" (first xs)) (recur (drop 2 xs) out)
                              (flag? (first xs)) (recur (rest xs) out)
                              :else (recur (rest xs) (conj out (first xs)))))
            [dir port] plain
            port      (if port (Long/parseLong port) 8799)
            auth?     (not (some #{"--no-auth"} args))
            anonymous (let [v (value "--anonymous")]
                        (cond (nil? v) #{"read"}
                              (= "none" v) #{}
                              :else (set (remove str/blank? (map str/trim (str/split v #","))))))]
        (when-let [bad (seq (remove (set app/ops) anonymous))]
          (binding [*out* *err*]
            (println (str "unknown operation(s) for --anonymous: " (str/join ", " bad) " (operations: " (str/join ", " app/ops) ")")))
          (System/exit 2))
        (start! (or dir ".") port {:env env :auth? auth? :anonymous anonymous})
        (println (str "moldable: " (.getCanonicalPath (io/file (or dir "."))) " at http://127.0.0.1:" port "/"))
        (println (if auth?
                   (str "capabilities: without a token a visitor may "
                        (if (seq anonymous) (str/join ", " (filter anonymous app/ops)) "do nothing")
                        ". To design, edit or ask: clojure -M:run " (or dir ".") " cap mint, then open http://127.0.0.1:" port "/#cap=<token>")
                   "capabilities: OFF (--no-auth) — every request may do everything"))
        (println (str "model providers: " (or (not-empty (str/join ", " (map :id (models/providers)))) "none (no key in the environment)")))
        @(promise)))))
