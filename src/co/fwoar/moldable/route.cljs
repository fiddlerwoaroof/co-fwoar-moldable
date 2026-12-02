(ns co.fwoar.moldable.route
  "Routing: which address shows what, read both ways from one table.

  The table is data, drawn into the shell by the invisible :router component
  (ui/shell.edn) as its mark: rows of [pattern command extra],

    [\"/\"             \"show-home\"]
    [\"/ui/{name*}\"   \"show-ui\"]
    [\"/{page*}\"      \"show-page\"]

  and it is the one source of truth for both directions (after the operator's
  routedux, and the router of his CLIM in JavaScript):

    address -> command   the address changes (a load, back, a link followed):
                         the first row whose pattern it fits names the command,
                         which is run through the one command loop with what the
                         pattern caught as its arguments;
    command -> address   a command of the table is run by something else (a
                         gadget, a translator): the address becomes the one its
                         row gives for those arguments. A command not in the
                         table leaves the address alone.

  A pattern is text with {name} for what is caught up to the next slash, and
  {name*} for the rest of the path. `extra` gives arguments the row fixes
  ({:page \"index\"}) and :history \"replace\" where the address should change
  without a step in the history.

  The component also provides, live, what is being shown — `current!` publishes
  it — so whatever follows it (the catalog, the top links) marks its own row
  with no script of its own."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [co.fwoar.moldable.dom :as dom :refer [$]]
            [co.fwoar.moldable.live :as live]))

(defonce ^{:doc "(fn [command]) -> a promise: the command loop, given by co.fwoar.moldable.client."} run-command (atom nil))
(defonce ^{:doc "(fn [name]) -> the names of a command's arguments, in order: given by co.fwoar.moldable.client."} command-args (atom nil))
(defonce ^:private from-address? (atom false)) ; a command being run for the address: it is not then put back there

;; ---------------------------------------------------------------- the table

(defn compile-pattern
  "A pattern -> its parts: text, and {:param name :rest? bool}."
  [pattern]
  (loop [s pattern out []]
    (if (= s "")
      out
      (let [i (.indexOf s "{")]
        (if (neg? i)
          (conj out s)
          (let [j     (.indexOf s "}" i)
                inner (subs s (inc i) j)
                rest? (str/ends-with? inner "*")
                out   (cond-> out (pos? i) (conj (subs s 0 i)))]
            (recur (subs s (inc j))
                   (conj out {:param (if rest? (subs inner 0 (dec (count inner))) inner) :rest? rest?}))))))))

(defn compile-routes
  "[[pattern command extra] ...] -> the table ready to read."
  [routes]
  (vec (for [[pattern command extra] routes]
         {:parts   (compile-pattern pattern)
          :command command
          :fixed   (into {} (for [[k v] (dissoc extra :history)] [(name k) v]))
          :history (:history extra)})))

(defn- fits
  "What a route's pattern catches of a path -> {name text}, or nil."
  [parts path]
  (loop [parts parts at 0 caught {}]
    (if-let [part (first parts)]
      (if (string? part)
        (when (str/starts-with? (subs path at) part)
          (recur (rest parts) (+ at (count part)) caught))
        (let [end (if (:rest? part)
                    (count path)
                    (let [i (.indexOf path "/" at)] (if (neg? i) (count path) i)))]
          (when (> end at)
            (recur (rest parts) end (assoc caught (:param part) (subs path at end))))))
      (when (= at (count path)) caught))))

(defn match
  "The route an address's path fits -> {:command :params {name text}}, or nil."
  [table path]
  (some (fn [{:keys [parts command fixed]}]
          (when-let [caught (fits parts path)]
            {:command command :params (merge fixed caught)}))
        table))

(defn- encode
  "A caught value as it is written in an address: each part between slashes
  encoded, a namespace's colon left as it is."
  [v rest?]
  (let [enc (fn [s] (str/replace-first (js/encodeURIComponent s) "%3A" ":"))]
    (if rest?
      (str/join "/" (map-indexed (fn [i part] (if (zero? i) (enc part) (js/encodeURIComponent part)))
                                 (str/split (str v) #"/")))
      (enc (str v)))))

(defn path-for
  "The address a command and its arguments ({name value}) are shown at ->
  {:path :history}, or nil when no route is for them: the first row for the
  command whose fixed arguments are these and whose pattern they fill."
  [table command args]
  (some (fn [{:keys [parts fixed history] route-command :command}]
          (when (and (= command route-command)
                     (every? (fn [[k v]] (= v (get args k))) fixed)
                     (every? (fn [part] (or (string? part) (seq (str (get args (:param part)))))) parts))
            {:path (apply str (for [part parts]
                                (if (string? part) part (encode (get args (:param part)) (:rest? part)))))
             :history history}))
        table))

;; ------------------------------------------------------- the router's mark

(defn- mark [] ($ "[data-behaviour=\"router\"]"))

(defonce ^:private compiled (atom nil)) ; [the mark's text, the table]

(defn table
  "The route table the shell's :router drew, or an empty one."
  []
  (let [text (some-> (mark) (dom/data "routes"))]
    (if (= text (first @compiled))
      (second @compiled)
      (let [t (if (seq text) (compile-routes (reader/read-string text)) [])]
        (reset! compiled [text t])
        t))))

(defn- live-name [] (or (some-> (mark) (dom/data "live")) "route/current"))

(defn current!
  "Say what is being shown: the page (its ref) and the part of the viewer it
  belongs to (\"index\", \"graph\", \"ui\" …), either of which may be nil. It is
  the router's live data: a row for each, keyed by the page's ref and by
  \"route:<part>\" — and, where a UI is shown, by \"ui:<its name>\" (the list of
  UIs is \"ui:\") — which whatever follows the router marks its own row by."
  [part ref]
  (let [cur (dom/current)]
    (live/publish! (live-name)
                   (cond-> []
                     (seq ref)  (conj [ref (get cur "kind") (get cur "path")])
                     (= "ui" (get cur "kind")) (conj [(str "ui:" (get cur "name")) "ui" nil])
                     (seq part) (conj [(str "route:" part) (get cur "kind") (get cur "path")])))))

;; ------------------------------------------------------ address -> command

(defn- path
  "The address's path as the table reads it: under the share's prefix, decoded,
  with no slash at its end."
  []
  (let [p (dom/path (js/decodeURIComponent (.-pathname js/location)))]
    (if (and (> (count p) 1) (str/ends-with? p "/")) (str/replace p #"/+$" "") p)))

(defn dispatch!
  "Show what the address names: the route it fits says which command, and the
  command is run. (`window.route`: what the rest of the viewer calls when the
  address has changed.)"
  []
  ;; the application tidies before another view shows
  (dom/leaving!)
  (let [p (path)]
    (if-let [{:keys [command params]} (match (table) p)]
      (do (reset! from-address? true)
          (-> (@run-command (into [command] (map #(get params %) (@command-args command))))
              (.finally (fn [] (reset! from-address? false)))))
      (dom/lost! (subs p 1)))))

(defn go!
  "Go to an address inside the viewer."
  [href]
  (.pushState js/history nil "" href)
  (dispatch!))

;; ------------------------------------------------------ command -> address

(defn executed!
  "A command has run with these arguments ({name value}): if the table has a
  route for it and it was not run for the address, the address follows."
  [command args]
  (when-not @from-address?
    (when-let [{address :path how :history} (path-for (table) command args)]
      (when (not= address (dom/path (.-pathname js/location)))
        (if (= "replace" how)
          (.replaceState js/history nil "" address)
          (.pushState js/history nil "" address))))))

;; ------------------------------------------------------------------- links

(defn- on-click
  "A link inside the viewer is followed here: the address changes and the route
  is read. One that leaves it, or opens beside it, is the browser's."
  [ev]
  (let [a (some-> (.-target ev) (dom/closest "a"))]
    (when (and a (not (.contains (.-classList a) "ext")) (not= "_blank" (.-target a)))
      (when-let [href (.getAttribute a "href")]
        (cond
          ;; a place in this document (a footnote, a heading): scrolled to where it is
          (str/starts-with? href "#")
          (when (dom/scroll-to-fragment! (js/decodeURIComponent (subs href 1)))
            (.preventDefault ev))

          (str/starts-with? href "/")
          (do (.preventDefault ev)
              (go! href)))))))

(defonce ^{:doc "The address and the links are listened to, once."} listening
  (do (.addEventListener js/window "popstate" (fn [_] (dispatch!)))
      (.addEventListener js/document "click" on-click)
      true))

;; what `dom/route!` shows, where the application has no route of its own
(reset! dom/router dispatch!)
