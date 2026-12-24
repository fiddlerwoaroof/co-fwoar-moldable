(ns co.fwoar.moldable.boot
  "The framework running by itself, in the page co.fwoar.moldable.app serves: the
  script of an application that is nothing yet but its UIs.

  The frame (the project's ui/shell.edn, or the one that comes with the
  framework) has the routes. `/` is the application's home: **a project with no
  UI opens in the designer, full-page**, on a document called `main`; one that
  has a `main` shows it; any other shows the list of what it has."
  (:require [co.fwoar.moldable.client :as client]
            [co.fwoar.moldable.designer]
            [co.fwoar.moldable.dom :as dom]
            [co.fwoar.moldable.follow]
            [co.fwoar.moldable.graph :as g]
            [co.fwoar.moldable.local :as local]
            [co.fwoar.moldable.objects :as objects]
            [co.fwoar.moldable.plugins :as plugins]
            [co.fwoar.moldable.route :as route]))

(def home "The document an application opens on." "main")

;; what an object is here, for the views this page draws itself (co.fwoar.moldable.local):
;; the framework's own application's, as its server says (co.fwoar.moldable.app)
(g/adapt! objects/adapter)

;; an object's address here: the screen that shows one (ui/inspect), as the server gives it
(dom/host! {:href (fn [ref] (str (dom/ui-href "inspect") "?path=" (dom/enc ref)))
            ;; a view an inspector did not work out: drawn here, from its data
            :view-html local/view-html})

(client/effect!
 "show-home"
 (fn [_ _]
   (-> (dom/fetch-json (dom/api "ui"))
       (.then (fn [{:strs [uis]}]
                ;; the project's own: the frame is not a page of the application, nor
                ;; are the UIs the framework comes with (importing data)
                (let [names (disj (set (map #(get % "name") (remove #(get % "builtin") uis))) "shell")]
                  (cond
                    ;; nothing made yet: the designer, on the first document — for whoever
                    ;; may design; anyone else is told how to become that
                    (empty? names)
                    (-> (dom/fetch-json (dom/api "session"))
                        (.catch (fn [_] nil))
                        (.then (fn [session]
                                 (if (or (nil? session) (some #{"design"} (get session "ops")))
                                   (do (.replaceState js/history nil "" (str (dom/ui-href home) "?design=1&first=designer"))
                                       (route/dispatch!))
                                   (dom/set-content!
                                    (str "<h1>Nothing here yet</h1>"
                                         "<p class=\"g-intro\">This application has no UI of its own, and this session may not design one. "
                                         "Sign in with a capability that allows <code>design</code>: mint a token "
                                         "(<code>clojure -M:run DIR cap mint</code>) and open this address with "
                                         "<code>#cap=&lt;token&gt;</code> after it. What the framework comes with — "
                                         "Browse, Query, Schema — is in the bar above, and the "
                                         "<a href=\"/ui/guide\">Guide</a> says where to begin.</p>"))))))
                    (contains? names home) (client/show home)
                    :else (client/show "")))
                false)))))

(defn- adopt-capability!
  "Sign in with a capability token handed over in the address's fragment
  (/#cap=<token>) -> a promise. A fragment is sent to no server and written to
  no log: the token is traded for an HttpOnly session cookie, and is taken out
  of the address and the history before anything else happens."
  []
  (if-let [[_ token] (re-matches #"#cap=(.+)" (.-hash js/location))]
    (do (.replaceState js/history nil "" (str (.-pathname js/location) (.-search js/location)))
        (-> (dom/post-json (dom/api "session") {:token (js/decodeURIComponent token)})
            (.catch (fn [_] nil))))
    (js/Promise.resolve nil)))

;; the frame's own gadgets (its button for the palette) are heard by the one
;; listener, as a UI's are
(defonce ^{:doc "The frame is listened to, once."} heard
  (do (client/listen! (dom/$ "#shell")) true))

(defonce ^{:doc "The address is shown, once a capability handed over has been adopted, the page is in place and the project's plugins have run."} started
  (do (-> (adopt-capability!)
          (.then (fn [_] (plugins/load!)))
          (.then (fn [_] (route/dispatch!))))
      true))
