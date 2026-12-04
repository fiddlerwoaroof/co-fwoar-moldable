(ns co.fwoar.moldable.dom
  "The browser as the moldable UI's client code sees it: a few DOM helpers, JSON
  over fetch as Clojure data, and the *host* — what the application that shows
  the UIs says of its own page: where a UI is put, where the store answers, what
  an object's address is, how its graphs are made draggable. An application
  sets it once with `host!`; without one the framework shows a UI in the
  element `#article` of a page that is nothing else."
  (:require [clojure.string :as str]))

(defn $
  ([sel] (.querySelector js/document sel))
  ([root sel] (when root (.querySelector root sel))))

(defn $$ [root sel] (if root (vec (array-seq (.querySelectorAll root sel))) []))

(defn data "An element's data-<k> attribute, or nil." [el k]
  (when (and el (.-getAttribute el)) (.getAttribute el (str "data-" k))))

(defn data! [el k v] (.setAttribute el (str "data-" k) v))

(defn closest [el sel] (when (and el (.-closest el)) (.closest el sel)))

(defn matches? [el sel] (boolean (and el (.-matches el) (.matches el sel))))

(defn selection-in?
  "Is text selected inside `el` (or across it)?"
  [el]
  (let [s (.getSelection js/window)]
    (boolean (and el s (not (.-isCollapsed s)) (pos? (.-rangeCount s))
                  (or (.containsNode s el true)
                      (some-> (.-anchorNode s) (as-> n (.contains el n)))
                      (some-> (.-focusNode s) (as-> n (.contains el n))))))))

(defn selecting?
  "Is this click part of reading — selecting text — rather than a gesture on `el`?
  A double or triple click (a word, a paragraph), or a click that leaves text
  selected in it. Selecting wins: nothing acts on such a click, a link is not
  followed by it."
  [ev el]
  (or (> (.-detail ev) 1) (selection-in? el)))

(defn esc "HTML-escape text." [s]
  (-> (str s)
      (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;") (str/replace "'" "&#39;")))

(defn enc [s] (js/encodeURIComponent (str s)))

(defn html! [el s] (when el (set! (.-innerHTML el) s)))
(defn text! [el s] (when el (set! (.-textContent el) s)))
(defn class! [el c on?] (when el (.toggle (.-classList el) c (boolean on?))))

(defn on! [el type f] (when el (.addEventListener el type f)))

(defn fetch-json
  "GET (or, with opts, any request) -> a promise of the JSON answer as Clojure
  data (string keys), rejected with the server's \"error\" when it is not ok."
  ([url] (fetch-json url nil))
  ([url opts]
   (-> (js/fetch url (clj->js (or opts {})))
       (.then (fn [res]
                (-> (.json res)
                    (.catch (fn [_] #js {}))
                    (.then (fn [out]
                             (let [m (js->clj out)]
                               (if (.-ok res)
                                 m
                                 (throw (js/Error. (or (get m "error") (str (.-status res) " " url))))))))))))))

(defn post-json [url body]
  (fetch-json url {:method "POST"
                   :headers {"Content-Type" "application/json"}
                   :body (js/JSON.stringify (clj->js body))}))

(defn search-params "The address's query as a map." []
  (into {} (for [[k v] (array-seq (js/Array.from (.entries (js/URLSearchParams. (.-search js/location)))))]
             [k v])))

(defn query-string [m]
  (.toString (js/URLSearchParams. (clj->js m))))

;; ------------------------------------------------------------------ the host

(defonce ^{:doc "What the application says of its page (see `host!`)."} host
  (atom {:mount   "#article"
         :api     "/api"
         :ui-href (fn [name] (str "/ui/" (enc name)))
         :href    (fn [ref] (str "/" ref))
         :explore-href (fn [ref] (str "/graph?ent=" (enc ref)))
         :path    (fn [pathname] pathname)
         :title!  (fn [title] (set! (.-title js/document) title))
         :set-content! nil
         :showing! (fn [_what] nil)
         :leaving! (fn [] nil)
         :lost!   (fn [_path] nil)
         :scroll-to-fragment! (fn [id]
                                (when-let [el (.getElementById js/document id)]
                                  (.scrollIntoView el #js {:block "start"})
                                  true))
         :current  nil
         :current! nil
         :route!   nil
         :hydrate-view! (fn [_box _what _on-node-click] nil)
         :render-into!  (fn [_box _what] (js/Promise.resolve nil))
         :describe-entity! (fn [_box _eid] (js/Promise.resolve nil))}))

(defn host!
  "Tell the framework's client about the page it runs in — a map of any of:
    :mount   the selector of the element a UI is shown in
    :api     the prefix of the addresses its store answers at (GET <api>/ui/<name>, …)
    :ui-href (fn [name]) -> the address a UI is shown at
    :href    (fn [ref]) -> an object's address
    :explore-href (fn [ref]) -> where an object is explored
    :path    (fn [pathname]) -> the address's path as the route table reads it (under the application's own prefix)
    :title!  (fn [title]) names the window
    :set-content! (fn [html]) puts a drawing in the mount (default: its innerHTML)
    :showing! (fn [{:kind :name :label}]) a UI, or the designer, has taken the place
    :leaving! (fn []) another address is about to be shown
    :lost!   (fn [path]) no route fits an address
    :scroll-to-fragment! (fn [id]) -> true when it scrolled to that place of the document
    :current (fn []) / :current! (fn [m]) what is being shown, as the application keeps it
    :route!  (fn []) show what the address names (default: the router's)
    :hydrate-view! (fn [box {:src :inputs :view :opts} on-node-click]) makes a drawn graph draggable
    :render-into! (fn [box {:src :inputs :view :opts}]) -> a promise: draws a query's result in a box
    :describe-entity! (fn [box eid]) -> a promise: every fact about an entity, in a box"
  [m]
  (swap! host merge m)
  nil)

(defn mount
  "The element a UI is shown in, or what `sel` finds in it."
  ([] ($ (:mount @host)))
  ([sel] ($ (str (:mount @host) " " sel))))

(defn api "An address of the store: its prefix and the parts given." [& parts]
  (apply str (:api @host) "/" parts))

(defn ui-href "The address a UI is shown at." [name] ((:ui-href @host) name))
(defn ns-href "An object's address, by its ref." [ref] ((:href @host) ref))
(defn explore-href "Where an object is explored." [ref] ((:explore-href @host) ref))
(defn path "An address's path as the route table reads it." [pathname] ((:path @host) pathname))
(defn title! [title] ((:title! @host) title))
(defn showing! [what] ((:showing! @host) what))
(defn leaving! [] ((:leaving! @host)))
(defn lost! [path] ((:lost! @host) path))
(defn scroll-to-fragment! [id] ((:scroll-to-fragment! @host) id))

(defn set-content! [html]
  (if-let [f (:set-content! @host)] (f html) (html! (mount) html)))

(defonce ^:private shown (atom nil))
(defn current "What is being shown." []
  (if-let [f (:current @host)] (f) @shown))
(defn current!
  "Note what is being shown. (It is read back with string keys, as an application
  that keeps it in a JavaScript object gives it.)"
  [m]
  (if-let [f (:current! @host)] (f m) (reset! shown (js->clj (clj->js m)))))

(defonce ^{:doc "Set by the router: (fn []) shows what the address names."} router (atom nil))
(defn route! "Show what the address names." []
  (if-let [f (:route! @host)] (f) (when-let [f @router] (f))))

(defn navigate!
  "Go to an address inside the application."
  [href]
  (.pushState js/history nil "" href)
  (route!))

(defn hydrate-view!
  "Make a server-drawn table or graph interactive (the application's script)."
  [box what on-node-click]
  ((:hydrate-view! @host) box what on-node-click))

(defn render-into!
  "Draw a query's result into a box -> a promise."
  [box src view]
  ((:render-into! @host) box {:src src :inputs [] :view view :opts {}}))

(defn graph-render
  "The server's drawing of a query in a view (GET <api>/graph?fn=render) -> a
  promise of its HTML."
  [src inputs view opts]
  (-> (fetch-json (api "graph?fn=render&args=" (enc (js/JSON.stringify (clj->js [src inputs view opts])))))
      (.then (fn [out] (get-in out ["result" "html"])))))

(defn describe-entity!
  "Every fact about an entity, into a box -> a promise."
  [box eid]
  ((:describe-entity! @host) box eid))
