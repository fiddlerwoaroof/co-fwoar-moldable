(ns co.fwoar.moldable.run
  "Serve a project directory (co.fwoar.moldable.app) on http-kit:

    clojure -M:run [DIR] [PORT] [--anonymous OPS|none] [--no-auth]
    clojure -M:run DIR cap mint|attenuate|inspect|revoke …     its capability tokens

  (from libs/moldable; DIR defaults to ., PORT to 8799.) On the loopback
  interface only.

  **A project is given what it takes to run it**, the first time it is served:
  a deps.edn naming the framework as it is being run (the commit of its
  repository, or the checkout) with a :run alias — after which the project is
  served from its own directory by `clojure -M:run`, and what its plugins need
  (a library a reader uses) is added to that file — and a .gitignore keeping its
  secret out of a repository. Neither is written over one that is there.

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
            [co.fwoar.moldable.sse :as sse]
            [org.httpkit.server :as http]))

(def ^:private repository "https://github.com/fiddlerwoaroof/co-fwoar-moldable")

(defn- coordinate
  "How the framework being run is named as a dependency: by the commit of its
  repository where it was fetched from there (a git library's directory is its
  commit), else by the directory it is being run from; nil when neither can be
  told (a jar)."
  []
  (when-let [url (io/resource "co/fwoar/moldable/run.clj")]
    (when (= "file" (.getProtocol url))
      (let [path (.getPath (io/file (.toURI url)))]
        (if-let [[_ sha] (re-find #"/\.gitlibs/libs/co\.fwoar/moldable/([0-9a-f]{40})/" path)]
          (str "{:git/url " (pr-str repository) "\n                           :git/sha " (pr-str sha) "}")
          (when-let [[_ root] (re-matches #"(.*)/src/co/fwoar/moldable/run\.clj" path)]
            (str "{:local/root " (pr-str root) "}")))))))

(defn init-project!
  "Give a project directory what it takes to run it, where it has not got it: a
  deps.edn (the framework, a :run alias, a place for what plugins need) and a
  .gitignore -> the names of the files written."
  [^java.io.File root]
  (let [deps   (io/file root "deps.edn")
        ignore (io/file root ".gitignore")
        coord  (coordinate)]
    (vec
     (concat
      (when (and coord (not (.exists deps)))
        (spit deps
              (str ";; A project of the moldable UI framework (co.fwoar/moldable).\n"
                   ";;\n"
                   ";;   clojure -M:run                 serve it: http://127.0.0.1:8799/\n"
                   ";;   clojure -M:run 8800            …on another port\n"
                   ";;   clojure -M:run cap mint        a capability token, to sign in with:\n"
                   ";;                                  http://127.0.0.1:8799/#cap=<token>\n"
                   ";;   clojure -M:run --no-auth       …or serve it with capabilities off\n"
                   ";;\n"
                   ";; Its UIs are in ui/, its data in data/ and graph/, its plugins in plugins/.\n"
                   "{:paths []\n"
                   " :deps {co.fwoar/moldable " coord "\n"
                   "        ;; what the plugins in plugins/ need is added here. The calendar reader\n"
                   "        ;; (the framework's examples/plugins/ical.clj) needs:\n"
                   "        ;; org.mnode.ical4j/ical4j {:mvn/version \"4.5.0\"}\n"
                   "        }\n"
                   " :aliases {:run {:main-opts [\"-m\" \"co.fwoar.moldable.run\" \".\"]}}}\n"))
        ["deps.edn"])
      (when-not (.exists ignore)
        (spit ignore "# the root secret of this project's capability tokens: never committed\n.moldable-secret\n.cpcache/\n")
        [".gitignore"])))))

(defn start!
  "Serve the project in `dir` on `port` -> the function that stops it. opts:
  :env (the environment, a map; `-main` passes the process's), :auth? and
  :anonymous (co.fwoar.moldable.app/handler's)."
  ([dir port] (start! dir port {}))
  ([dir port {:keys [env] :as opts}]
   (let [root (.getCanonicalFile (io/file dir))]
     (models/activate! (or env {}))
     (.mkdirs (io/file root "ui"))
     ;; (a followed source's stream is written to http-kit's channel as it is made)
     (http/run-server (sse/http-kit (app/handler root opts)) {:ip "127.0.0.1" :port port}))))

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
        (let [root  (.getCanonicalFile (io/file (or dir ".")))
              _     (.mkdirs root)
              wrote (init-project! root)]
          (start! root port {:env env :auth? auth? :anonymous anonymous})
          (println (str "moldable: " (.getPath root) " at http://127.0.0.1:" port "/"))
          (when (seq wrote)
            (println (str "wrote " (str/join " and " wrote) (when (some #{"deps.edn"} wrote) ": from now on, in that directory, clojure -M:run")))))
        (println (if auth?
                   (str "capabilities: without a token a visitor may "
                        (if (seq anonymous) (str/join ", " (filter anonymous app/ops)) "do nothing")
                        ". To design, edit or ask: clojure -M:run " (or dir ".") " cap mint, then open http://127.0.0.1:" port "/#cap=<token>")
                   "capabilities: OFF (--no-auth) — every request may do everything"))
        (println (str "model providers: " (or (not-empty (str/join ", " (map :id (models/providers)))) "none (no key in the environment)")))
        @(promise)))))
