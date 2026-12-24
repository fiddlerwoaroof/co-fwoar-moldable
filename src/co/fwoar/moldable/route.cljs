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
                         the most specific row whose pattern it fits names the
                         command, which is run through the one command loop with
                         what the pattern caught as its arguments;
    command -> address   a command of the table is run by something else (a
                         gadget, a translator): the address becomes the one the
                         most specific of its rows gives for those arguments. A
                         command not in the table leaves the address alone.

  Specificity is co.fwoar.moldable.routes/specificity: an exact segment over a
  parameter, left to right, a fixed argument over a caught one; the order rows
  are written in only breaks a tie (facts#71a7880d, facts#e641ca8b).

  A pattern is text with {name} for what is caught up to the next slash, and
  {name*} for the rest of the path. `extra` gives arguments the row fixes
  ({:page \"index\"}) and :history \"replace\" where the address should change
  without a step in the history.

  The component also provides, live, what is being shown — `current!` publishes
  it — so whatever follows it (the catalog, the top links) marks its own row
  with no script of its own."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [co.fwoar.moldable.dom :as dom :refer [$ $$]]
            [co.fwoar.moldable.live :as live]
            [co.fwoar.moldable.routes :as routes]))

(defonce ^{:doc "(fn [command]) -> a promise: the command loop, given by co.fwoar.moldable.client."} run-command (atom nil))
(defonce ^{:doc "(fn [name]) -> the names of a command's arguments, in order: given by co.fwoar.moldable.client."} command-args (atom nil))
(defonce ^{:doc "(fn []) -> true where what the address names is already on the page, set aside under something shown over it, and has been brought back — nothing is then run for the address: given by co.fwoar.moldable.client."} returning (atom nil))
(defonce ^{:doc "(fn []) -> a promise of the page having drawn what it began (co.fwoar.moldable.client/when-drawn): given by co.fwoar.moldable.client."} drawn (atom nil))
(defonce ^:private from-address? (atom false)) ; a command being run for the address: it is not then put back there

;; ---------------------------------------------------------------- the table
;;
;; Reading the table is portable, and the server reads it too: co.fwoar.moldable.routes.

(def compile-pattern routes/compile-pattern)
(def compile-routes routes/compile-routes)
(def match routes/match)
(def path-for routes/path-for)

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

;; ------------------------------------------------------ address -> command

(defn- path
  "The address's path as the table reads it: under the share's prefix, decoded,
  with no slash at its end."
  []
  (let [p (dom/path (js/decodeURIComponent (.-pathname js/location)))]
    (if (and (> (count p) 1) (str/ends-with? p "/")) (str/replace p #"/+$" "") p)))

(defonce ^{:private true
           :doc "What was last said to be shown ([part ref]): said again when the
  address changes under it (a command's address follows it once it has run)."}
  said (atom nil))

(defn current!
  "Say what is being shown: the page (its ref) and the part of the viewer it
  belongs to (\"index\", \"graph\", \"ui\" …), either of which may be nil. It is
  the router's live data (co.fwoar.moldable.routes/current-rows): a row for the
  route itself where the address is one the table fixes (\"/m/ingest\":
  \"route:ingest\"), a row for each of these, keyed by the page's ref and by
  \"route:<part>\" — and, where a UI is shown, by \"ui:<its name>\" (the list of
  UIs is \"ui:\") — which whatever follows the router marks its own row by. Where
  nothing of the application's is shown (a search's results, an address with
  nothing at it: no page, no part, no UI), the route says nothing either: what
  is on the screen is not what the address names."
  [part ref]
  (reset! said [part ref])
  (let [cur    (dom/current)
        shown? (or (seq ref) (seq part) (= "ui" (get cur "kind")))]
    (live/publish! (live-name)
                   (routes/current-rows {"route" (when shown? (routes/own (table) (path)))
                                         "ref" ref "part" part "kind" (get cur "kind")
                                         "name" (get cur "name") "path" (get cur "path")}))))

;; ------------------------------------------------- while the address is on its way
;;
;; The address changes at once; what it names comes when its drawing does. Meanwhile
;; what is drawn is the last address's, and it must not pass for the new one's
;; (ticket:3534d2fb: a page asked for and never answered left the Ingest UI standing
;; under the page's address). So an address whose drawing has not come within a
;; moment says so: the place it is drawn in is marked as on its way (`aria-busy`,
;; `data-navigating`: the stylesheet dims it) and a line before it says what is being
;; opened, until what the address asked for has been drawn — or another address is
;; asked for, which says so in its turn.

(def ^:private navigating-after "How long an address may take before it says it is on its way, ms." 250)

(defonce ^{:private true :doc "The address on its way: a token of its own, or nil."} navigating (atom nil))

(defn- arrived!
  "The address that `token` was given for has been drawn (or another was asked for): its
  marks go."
  [token]
  (when (and token (identical? token @navigating))
    (reset! navigating nil)
    (when-let [m (dom/mount)]
      (.removeAttribute m "aria-busy")
      (.removeAttribute m "data-navigating"))
    (doseq [note ($$ js/document ".ui-navigating")] (.remove note))))

(defn- navigating!
  "The address `p` has been asked for, and `pending` is a promise of its drawing: if it
  has not come in a moment, what is drawn says that it is the last address's."
  [p pending]
  (arrived! @navigating)
  (let [token (js-obj)]
    (reset! navigating token)
    (js/setTimeout
     (fn []
       (when (identical? token @navigating)
         (when-let [m (dom/mount)]
           (.setAttribute m "aria-busy" "true")
           (.setAttribute m "data-navigating" p)
           (let [note (.createElement js/document "p")]
             (set! (.-className note) "ui-navigating")
             (.setAttribute note "role" "status")
             (set! (.-textContent note) (str "Opening " p "…"))
             (.insertAdjacentElement m "beforebegin" note)))))
     navigating-after)
    (.then (js/Promise.resolve pending) (fn [_] (arrived! token)) (fn [_] (arrived! token)))))

(defn dispatch!
  "Show what the address names: the route it fits says which command, and the
  command is run. (`window.route`: what the rest of the viewer calls when the
  address has changed.) Until what it shows has been drawn, what was drawn before
  says it is not what the address names (`navigating!`)."
  []
  ;; the application tidies before another view shows
  (dom/leaving!)
  (when-not (some-> @returning (apply nil))
    (let [p (path)]
      (if-let [{:keys [command params]} (match (table) p)]
        (do (reset! from-address? true)
            (let [ran (-> (@run-command (into [command] (map #(get params %) (@command-args command))))
                          (.finally (fn [] (reset! from-address? false))))]
              (navigating! p (.then ran (fn [_] (if-let [f @drawn] (f) nil))))
              ran))
        (do (arrived! @navigating)
            (dom/lost! (subs p 1)))))))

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
          (.pushState js/history nil "" address))
        ;; what is shown was said while the address was still the one before: the
        ;; route's own row is of the address, so it is said again
        (when-let [[part ref] @said] (current! part ref))))))

;; ------------------------------------------------------------------- links

(defn- on-click
  "A link inside the viewer is followed here: the address changes and the route
  is read. One that leaves it, or opens beside it, is the browser's; a click that
  was selecting its text is nobody's."
  [ev]
  (let [a (some-> (.-target ev) (dom/closest "a"))]
    ;; not one already done with (a translator ran, or it was selecting), nor a click
    ;; that selects text in the link
    (when (and a (not (.-defaultPrevented ev)) (not (dom/selecting? ev a))
               (not (.contains (.-classList a) "ext")) (not= "_blank" (.-target a)))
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
