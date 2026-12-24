(ns co.fwoar.moldable.dom
  "The browser as the moldable UI's client code sees it: a few DOM helpers, JSON
  over fetch as Clojure data, and the *host* — what the application that shows
  the UIs says of its own page: where a UI is put, where the store answers, what
  an object's address is, how its graphs are made draggable. An application
  sets it once with `host!`; without one the framework shows a UI in the
  element `#article` of a page that is nothing else."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.routes :as routes]))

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

(def enc
  "Text as one component of an address: `:` left as it is (co.fwoar.moldable.routes/component)."
  routes/component)

(defn html! [el s] (when el (set! (.-innerHTML el) s)))
(defn text! [el s] (when el (set! (.-textContent el) s)))

;; ------------------------------------------------------------------ drawing again
;;
;; A drawing is made again by applying **what changed between the last drawing and
;; this one** to what is on the page — never by comparing the page with the new
;; drawing, and never by putting the new one in whole. What is on the page is the
;; last drawing plus what scripts and the person have done to it since (a formula
;; typeset, a graph dragged, a table sorted, text typed, the focus): none of that is
;; in either drawing, so a part the two drawings agree on is not touched, and one
;; they differ on is changed where they differ. The last drawing is kept, as it was
;; drawn, for each element drawn into.

(defonce ^:private drawings (js/WeakMap.))
(defonce ^:private uid-marks (js/WeakMap.))
(defonce ^:private token-marks (js/WeakMap.))
(defonce ^:private reuse-marks (js/WeakMap.))
(defonce ^:private evict-hooks (js/WeakMap.))
(defonce ^:private ephemeral-marks (js/WeakMap.))

(defn drawn? "Does `el` have a remembered previous drawing?" [el]
  (boolean (and el (.has drawings el))))

(defn mark-ephemeral!
  "Mark script-inserted sibling `el` as ephemeral so `draw!` ignores it when
  pairing drawn children with `p`."
  [el]
  (when el (.set ephemeral-marks el true))
  el)

(defn ephemeral? "Is `el` a script-inserted ephemeral sibling node?" [el]
  (boolean (and el (.get ephemeral-marks el))))

(defn on-evict!
  "Register a teardown callback `f` to run when `el` (or any ancestor containing
  it) is evicted or replaced by `draw!`. Returns an idempotent unregister fn."
  [el f]
  (if-not (and el f)
    (fn [] nil)
    (let [entry (volatile! true)
          prev  (or (.get evict-hooks el) [])]
      (.set evict-hooks el (conj prev entry))
      ;; store fn in metadata/map via atom or pair? Keep simple vector of [active? f]
      (vreset! entry f)
      (fn []
        (vreset! entry nil)
        nil))))

(defn evict-tree!
  "Invoke all registered `on-evict!` callbacks across `node`'s subtree in
  bottom-up order (descendants before ancestors), clearing hooks so each runs
  at most once."
  [node]
  (when (and node (= 1 (.-nodeType node)))
    (let [run! (fn [el]
                 (when-let [hooks (.get evict-hooks el)]
                   (.delete evict-hooks el)
                   (doseq [entry hooks]
                     (when-let [f @entry]
                       (vreset! entry nil)
                       (try (f) (catch :default e (js/console.warn "onEvict failed:" e)))))))]
      (when (.-querySelectorAll node)
        (let [all (.querySelectorAll node "*")]
          (loop [i (dec (.-length all))]
            (when (>= i 0)
              (run! (aget all i))
              (recur (dec i))))))
      (run! node))))

(defn uid-of "Output-record UID marked on DOM element `el`, or nil." [el]
  (when el (or (.get uid-marks el) (when (.-getAttribute el) (.getAttribute el "data-uid")))))

(defn set-uid! "Mark output-record UID `uid` on DOM element `el`." [el uid]
  (when (and el uid) (.set uid-marks el uid)))

(defn token-of "Output-record token marked on DOM element `el`, or nil." [el]
  (when el (.get token-marks el)))

(defn set-token! "Mark output-record token `token` on DOM element `el`." [el token]
  (when (and el token) (.set token-marks el token)))

(defn reuse-token "Reuse token on a placeholder node, or nil." [el]
  (when el (.get reuse-marks el)))

(defn mark-reuse! "Mark a placeholder node as reusing cached output-record `uid`/`token`." [el uid token]
  (when (and el uid token)
    (.set uid-marks el uid)
    (.set token-marks el token)
    (.set reuse-marks el token))
  el)

(defn known-in-drawing
  "Map of {uid token} for output records present in `el`'s last drawing."
  [el]
  (let [out (transient {})]
    (when-let [before (and el (.get drawings el))]
      (when (.-querySelectorAll before)
        (let [all (.querySelectorAll before "*")]
          (dotimes [i (.-length all)]
            (let [node (aget all i)
                  u    (.get uid-marks node)
                  t    (.get token-marks node)]
              (when (and u t) (assoc! out u t)))))))
    (persistent! out)))

(defn- clone-marked
  "Clone DOM `node` deeply, propagating `uid-marks` and `token-marks` onto the
  cloned elements so future incremental record reuse recognizes them."
  [node]
  (let [copy (.cloneNode node true)]
    (when (and (= 1 (.-nodeType node)) (.-querySelectorAll node))
      (when-let [u (.get uid-marks node)] (.set uid-marks copy u))
      (when-let [t (.get token-marks node)] (.set token-marks copy t))
      (let [sa (.querySelectorAll node "*")
            da (.querySelectorAll copy "*")]
        (dotimes [i (.-length sa)]
          (let [s (aget sa i) d (aget da i)]
            (when-let [u (.get uid-marks s)] (.set uid-marks d u))
            (when-let [t (.get token-marks s)] (.set token-marks d t))))))
    copy))

(def ^:private ^:dynamic *left-out*
  "While a drawing is being patched: (fn [uid]) -> what the last drawing has under that
  uid, for a placeholder of it whose own element could not be kept."
  (constantly nil))

(defn- filled!
  "`node` (of the new drawing) with no placeholder left in it: where what surrounds one
  is put in new, the element it stands for is put in new with it, as the last drawing has
  it. A placeholder is never put on the page. -> `node`, or what took its place."
  [node]
  (if-not (= 1 (.-nodeType node))
    node
    (let [fill! (fn [stub]
                  (if-let [was (and (reuse-token stub) (*left-out* (.get uid-marks stub)))]
                    (let [copy (clone-marked was)] (.replaceWith stub copy) copy)
                    stub))]
      (doseq [stub (filterv reuse-token (array-seq (.querySelectorAll node "span")))]
        (fill! stub))
      (fill! node))))

(defn- parsed [html]
  (let [t (.createElement js/document "template")]
    (set! (.-innerHTML t) (str html))
    (.-content t)))

(defn remember!
  "Take what is in `el` now as its last drawing (it came drawn: a server's first
  render), before any script adds to it."
  [el]
  (when el (.set drawings el (.cloneNode el true))))

(defn- nodes [el] (vec (array-seq (.-childNodes el))))

(defn drawn-as?
  "Is `html` what was last drawn in `el` (`draw!`, `remember!`)? Compared node by node
  with that drawing, not with the page: what a script or the person did to it since
  is not part of it. False where nothing was drawn there yet."
  [el html]
  (if-let [before (some->> el (.get drawings))]
    (let [was (nodes before)
          now (nodes (parsed html))]
      (and (= (count was) (count now))
           (every? true? (map #(.isEqualNode %1 %2) was now))))
    false))

(defn- drawn-nodes [el] (into [] (remove ephemeral?) (nodes el)))

(defn- focus-in
  "Where the focus is inside `el` -> [the indexes down to it, its selection], or nil."
  [el]
  (let [a (.-activeElement js/document)]
    (when (and a (= 1 (.-nodeType el)) (.contains el a))
      [(loop [n a path ()]
         (if (= n el)
           (vec path)
           (let [parent (.-parentNode n)]
             (recur parent (cons (.indexOf (nodes parent) n) path)))))
       (try [(.-selectionStart a) (.-selectionEnd a)] (catch :default _ nil))
       (.-tagName a)])))

(defn- replace!
  "Put a copy of `n` where `l` is. The focus, if it was inside, is given to what is
  in its place."
  [l n replaced]
  (evict-tree! l)
  (let [n     (filled! n)
        fresh (clone-marked n)
        [path [from to] tag] (focus-in l)]
    (.replaceWith l fresh)
    (when path
      (let [at (reduce (fn [x i] (some-> x .-childNodes (aget i))) fresh path)]
        (when (and at (= tag (.-tagName at)))
          (.focus at)
          (when (some? from) (try (.setSelectionRange at from to) (catch :default _ nil))))))
    (when (and replaced (= 1 (.-nodeType fresh))) (replaced fresh))))

(defn- sync-attributes!
  "The attributes that differ between the drawings, changed on the page; one a
  script set there, and neither drawing has, stays."
  [p n l]
  (doseq [a (array-seq (.-attributes n))
          :when (not= (.-value a) (.getAttribute p (.-name a)))]
    (.setAttribute l (.-name a) (.-value a)))
  (doseq [a (array-seq (.-attributes p))
          :when (not (.hasAttribute n (.-name a)))]
    (.removeAttribute l (.-name a)))
  ;; what a field holds is not its attribute once it has been typed in; and what is
  ;; being typed in is the person's
  (when-not (= l (.-activeElement js/document))
    (case (.-tagName n)
      "INPUT"    (do (when (not= (.getAttribute p "value") (.getAttribute n "value"))
                       (set! (.-value l) (or (.getAttribute n "value") "")))
                     (when (not= (.hasAttribute p "checked") (.hasAttribute n "checked"))
                       (set! (.-checked l) (.hasAttribute n "checked"))))
      "TEXTAREA" (when (not= (.-textContent p) (.-textContent n))
                   (set! (.-value l) (.-textContent n)))
      "OPTION"   (when (not= (.hasAttribute p "selected") (.hasAttribute n "selected"))
                   (set! (.-selected l) (.hasAttribute n "selected")))
      nil)))

(declare patch-children!)

(defn- row-key
  "Deterministic presentation signature for a <tr> inside a <tbody> without
  requiring wrapper elements (Safari-safe Light DOM)."
  [tr]
  (when (= "TBODY" (some-> (.-parentNode tr) .-tagName))
    (let [pres (.querySelectorAll tr "td [data-pt][data-pobj]")]
      (if (pos? (.-length pres))
        (str "tr:" (str/join "|" (for [el (array-seq pres)]
                                   (str (.getAttribute el "data-pt") ":" (.getAttribute el "data-pobj")))))
        (let [tds (.querySelectorAll tr "td")]
          (when (pos? (.-length tds))
            (str "tr:txt:" (str/join "|" (map #(str/trim (or (.-textContent %) "")) (take 3 (array-seq tds)))))))))))

(defn- li-key
  "Deterministic key for an <li> from its primary presentation or link."
  [li]
  (if-let [el (.querySelector li "[data-pt][data-pobj]")]
    (str "li:" (.getAttribute el "data-pt") ":" (.getAttribute el "data-pobj"))
    (if-let [a (.querySelector li "a[href]")]
      (str "li:href:" (.getAttribute a "href"))
      (when-let [k (.querySelector li "[data-key]")]
        (str "li:k:" (.getAttribute k "data-key"))))))

(defn- node-key
  "Stable CLIM output-record / presentation identity key for an element, or nil."
  ([node] (node-key node true))
  ([node use-uid?]
   (when (and node (= 1 (.-nodeType node)))
     (let [tag (.-tagName node)]
       (cond
         (and use-uid? (uid-of node))
         (str "uid:" (uid-of node))

         (not-empty (.getAttribute node "id"))
         (str "id:" tag ":" (.getAttribute node "id"))

         (not-empty (.getAttribute node "data-key"))
         (str "key:" tag ":" (.getAttribute node "data-key"))

         (and (.getAttribute node "data-pt")
              (or (.getAttribute node "data-pobj") (.getAttribute node "data-value")))
         (str "pt:" tag ":" (.getAttribute node "data-pt") ":"
              (or (.getAttribute node "data-pobj") (.getAttribute node "data-value")))

         (and (.getAttribute node "data-view") (.getAttribute node "data-source"))
         (str "view:" tag ":" (.getAttribute node "data-view") ":" (.getAttribute node "data-source"))

         (not-empty (.getAttribute node "data-tab"))
         (str "tab:" tag ":" (.getAttribute node "data-tab"))

         (not-empty (.getAttribute node "data-slot"))
         (str "slot:" tag ":" (.getAttribute node "data-slot"))

         (not-empty (.getAttribute node "data-col"))
         (str "col:" tag ":" (.getAttribute node "data-col"))

         (and (= "DIV" tag) (.contains (.-classList node) "ui-pane"))
         (when-let [el (.querySelector node "[data-pt][data-pobj]")]
           (str "pane:" (.getAttribute el "data-pt") ":" (.getAttribute el "data-pobj")))

         (= "TR" tag) (row-key node)
         (= "LI" tag) (li-key node)
         :else nil)))))

(defn- key-entries
  "Pair each child node with an occurrence-disambiguated key (or nil)."
  ([kids] (key-entries kids true))
  ([kids use-uid?]
   (let [counts (js/Map.)]
     (mapv (fn [node]
             (if-let [raw (node-key node use-uid?)]
               (let [occ (or (.get counts raw) 0)]
                 (.set counts raw (inc occ))
                 [node (str raw "#" occ)])
               [node nil]))
           kids))))

(defn- move-keeping-focus!
  "Move `child` before `before` inside `parent`, preserving focus and text
  selection if Chromium or Safari drops activeElement during insertBefore."
  [parent child before]
  (let [ae    (.-activeElement js/document)
        keep? (and ae (= 1 (.-nodeType child)) (.contains child ae))
        sel   (when keep? (try [(.-selectionStart ae) (.-selectionEnd ae)] (catch :default _ nil)))]
    (.insertBefore parent child before)
    (when (and keep? (not= ae (.-activeElement js/document)))
      (.focus ae #js {:preventScroll true})
      (when (some? (first sel))
        (try (.setSelectionRange ae (first sel) (second sel)) (catch :default _ nil))))))

(defn- patch-node!
  "`p` and `n`: a node of the last drawing and of this one; `l`: the node on the page
  drawn from `p`."
  [p n l {:keys [opaque replaced] held :keep :as opts}]
  (let [like? (fn [a b] (and (= (.-nodeType a) (.-nodeType b)) (= (.-nodeName a) (.-nodeName b))))]
    (cond
      (.isEqualNode p n) nil
      (and (token-of p) (= (token-of p) (token-of n))) nil
      (not (and (like? p n) (like? p l))) (replace! l n replaced)
      (not= 1 (.-nodeType n)) (set! (.-data l) (.-data n))
      ;; a part scripts make their own (a view: its graph, its rows) goes whole
      (and opaque (or (.matches n opaque) (.matches p opaque))) (replace! l n replaced)
      :else
      (do (sync-attributes! p n l)
          (when-let [u (.get uid-marks n)] (.set uid-marks l u))
          (when-let [t (.get token-marks n)] (.set token-marks l t))
          (cond
            ;; a place another drawing fills: what is in it is that drawing's
            (and held (.matches n held)) nil
            ;; no longer what was drawn (a script added to it): it cannot be matched up
            (not= (count (drawn-nodes l)) (count (nodes p))) (replace! l n replaced)
            :else (patch-children! p n l opts))))))

(defn- next-drawn-sibling [node]
  (loop [cur (some-> node .-nextSibling)]
    (if (and cur (ephemeral? cur))
      (recur (.-nextSibling cur))
      cur)))

(defn- patch-children! [p n l {:keys [replaced] :as opts}]
  (let [was     (nodes p)
        now     (nodes n)
        live    (drawn-nodes l)
        use-uid (boolean (or (some uid-of was) (some reuse-token now)))
        w-keys  (key-entries was use-uid)
        n-keys  (key-entries now use-uid)]
    (if-not (or (some second w-keys) (some second n-keys))
      ;; pure positional fast path when no child carries an output-record or presentation key
      (do
        (dotimes [i (min (count was) (count now))]
          (patch-node! (was i) (now i) (live i) opts))
        (doseq [extra (drop (count was) now)]
          (let [fresh (.cloneNode extra true)]
            (.appendChild l fresh)
            (when (and replaced (= 1 (.-nodeType fresh))) (replaced fresh))))
        (doseq [gone (drop (count now) live)]
          (evict-tree! gone)
          (.remove gone)))
      ;; CLIM keyed + structural fragment reconciliation (no wrapper elements inside tbody/ul)
      (let [by-key  (js/Map.)
            unkeyed (transient [])
            pairs   (mapv (fn [[p-node k] l-node] {:p p-node :l l-node :k k :used (volatile! false)})
                          w-keys live)
            u-idx   (volatile! 0)
            first-d (loop [cur (.-firstChild l)]
                      (if (and cur (ephemeral? cur)) (recur (.-nextSibling cur)) cur))
            cursor  (volatile! first-d)]
        (doseq [pair pairs]
          (if-let [k (:k pair)]
            (.set by-key k pair)
            (conj! unkeyed pair)))
        (let [u-list (persistent! unkeyed)
              u-len  (count u-list)]
          (doseq [[n-node nk] n-keys]
            (while (and @cursor (ephemeral? @cursor))
              (vreset! cursor (.-nextSibling @cursor)))
            (let [m (cond
                      nk
                      (when-let [found (.get by-key nk)]
                        (when (and (not @(:used found))
                                   (or (reuse-token n-node)
                                       (= (.-nodeName (:p found)) (.-nodeName n-node))))
                          found))
                      :else
                      (loop [i @u-idx]
                        (when (< i u-len)
                          (let [cand (u-list i)]
                            (if-not @(:used cand)
                              (do (vreset! u-idx (inc i)) cand)
                              (recur (inc i)))))))]
              (if m
                (let [target (:l m)
                      rtok   (reuse-token n-node)]
                  (vreset! (:used m) true)
                  (if (= target @cursor)
                    (vreset! cursor (next-drawn-sibling target))
                    (move-keeping-focus! l target @cursor))
                  (if (and rtok (= rtok (token-of (:p m))))
                    ;; O(1) output-record reuse: preserve live subtree & splice prior vdom node into next drawings
                    (.replaceWith n-node (:p m))
                    (patch-node! (:p m) n-node target opts)))
                (let [fresh (clone-marked (filled! n-node))]
                  (.insertBefore l fresh @cursor)
                  (when (and replaced (= 1 (.-nodeType fresh))) (replaced fresh))))))
          (doseq [pair pairs :when (not @(:used pair))]
            (evict-tree! (:l pair))
            (.remove (:l pair))))))))

(defn draw-fragment!
  "Reconcile a pre-built DocumentFragment `fresh` into live container `el`
  using the same CLIM keyed patching and eviction lifecycle as `draw!`."
  ([el fresh] (draw-fragment! el fresh nil))
  ([el fresh {:keys [replaced] :as opts}]
   (when (and el fresh)
     (let [before (.get drawings el)
           ;; (asked for rarely: worked out when the first is)
           by-uid (delay (into {} (for [node  (when before (array-seq (.querySelectorAll before "*")))
                                        :let  [uid (.get uid-marks node)]
                                        :when uid]
                                    [uid node])))]
      (binding [*left-out* (fn [uid] (get @by-uid uid))]
        (if (and before (= (count (drawn-nodes el)) (count (nodes before))))
          (patch-children! before fresh el opts)
          (do (doseq [child (drawn-nodes el)]
               (evict-tree! child)
               (.remove child))
             (doseq [child (nodes fresh)]
               (.insertBefore el (clone-marked (filled! child)) (first (filter ephemeral? (nodes el)))))
             (when replaced (replaced el)))))
      (.set drawings el fresh)))))

(defn draw!
  "Draw `html` in `el`: the first time put in whole, after that by changing what
  differs from the last drawing (see above), so what did not change keeps what
  scripts and the person did to it, the focus included. `opts`:
    :opaque   a selector: a part matched whole — left alone if the drawings agree
              on it, replaced if not
    :keep     a selector: an element whose contents are another drawing's (only
              its attributes are this one's)
    :replaced (fn [element]) told each element put in new, to give it its behaviour"
  ([el html] (draw! el html nil))
  ([el html opts]
   (when el
     (draw-fragment! el (parsed html) opts))))

(defn put!
  "Put `html` in `el` whole — nothing of what was there is kept — and take it as
  the last drawing, so the next `draw!` changes only what differs from it. What
  was there is evicted first (`on-evict!`: a graph's simulation is stopped), which
  setting an element's innerHTML over a drawing never does."
  [el html]
  (when el
    (doseq [child (nodes el)] (evict-tree! child))
    (set! (.-innerHTML el) (str html))
    (.set drawings el (parsed html))))

(defn class! [el c on?] (when el (.toggle (.-classList el) c (boolean on?))))

(defn on! [el type f] (when el (.addEventListener el type f)))

(defn aborted?
  "Is `e` what a request is rejected with when it was aborted (its `:signal`)?"
  [e]
  (= "AbortError" (some-> e (unchecked-get "name"))))

(defn supersede!
  "A request is about to be made whose answer makes the last one's unwanted: the
  last one made through `held` is aborted — it ends, where it would have run on
  and had its answer dropped — -> the signal to make the new one with
  (`fetch-json`'s `:signal`). `held` is an atom, for one line of requests (a
  UI's drawings); or a WeakMap and the element the requests are for (a panel, a
  field), for a line of them each."
  ([held]
   (some-> @held .abort)
   (let [c (js/AbortController.)]
     (reset! held c)
     (.-signal c)))
  ([held el]
   (some-> (.get held el) .abort)
   (let [c (js/AbortController.)]
     (.set held el c)
     (.-signal c))))

(defn abandon!
  "The request last made through `held` (an atom: `supersede!`) is not wanted,
  and none takes its place: it is aborted."
  [held]
  (some-> @held .abort)
  (reset! held nil))

(defn fetch-json
  "GET (or, with opts, any request) -> a promise of the JSON answer as Clojure
  data (string keys), rejected with the server's \"error\" when it is not ok.
  `opts` are fetch's own; its `:signal` (an AbortSignal: `supersede!`) aborts the
  request, whose promise is then rejected with the abort (`aborted?`) — while it
  is on its way or while its answer is being read."
  ([url] (fetch-json url nil))
  ([url opts]
   (-> (js/fetch url (clj->js (or opts {})))
       (.then (fn [res]
                (-> (.json res)
                    ;; (an answer that is not JSON is an empty one; a request aborted is aborted)
                    (.catch (fn [e] (if (aborted? e) (throw e) #js {})))
                    (.then (fn [out]
                             (let [m (js->clj out)]
                               (if (.-ok res)
                                 m
                                 (throw (js/Error. (or (get m "error") (str (.-status res) " " url))))))))))))))

(defn post-json
  "POST `body` as JSON -> as `fetch-json`; `opts` (its `:signal`) as there."
  ([url body] (post-json url body nil))
  ([url body opts]
   (fetch-json url (merge {:method "POST"
                           :headers {"Content-Type" "application/json"}
                           :body (js/JSON.stringify (clj->js body))}
                          opts))))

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
         :wrote!  (fn [_ref] nil)
         :lost!   (fn [_path] nil)
         :scroll-to-fragment! (fn [id]
                                (when-let [el (.getElementById js/document id)]
                                  (.scrollIntoView el #js {:block "start"})
                                  true))
         :current  nil
         :current! nil
         :route!   nil
         :hydrate-view! nil
         :render-into!  nil
         :ui-page       nil
         :view-html     nil}))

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
    :wrote!  (fn [ref]) a command of this session's own has written (a `change`, the schema, a
             fact; `ref` what it wrote where it is not what is shown, else nil): what is shown
             is then the reader's doing until the rebuild that follows has ended
             (co.fwoar.moldable.interact/wrote, facts#fb0046ce)
    :lost!   (fn [path]) no route fits an address
    :scroll-to-fragment! (fn [id]) -> true when it scrolled to that place of the document
    :current (fn []) / :current! (fn [m]) what is being shown, as the application keeps it
    :route!  (fn []) show what the address names (default: the router's)
    :hydrate-view! (fn [box {:src :inputs :view :opts} on-node-click]) makes a drawn graph draggable
             (default: the framework's, co.fwoar.moldable.force)
    :render-into! (fn [box {:src :inputs :view :opts}]) -> a promise: draws a query's result in a box
             (default: the framework's)
    :ui-page (fn [name given]) -> a promise of a UI page map {\"html\" \"title\" ...}
    :view-html (fn [{:name :source :state :object :view :type :signal}]) -> a promise of what an
             inspector's panel holds for one view of an object, drawn here from the view's
             data by a page that has the framework's renderer (without one the store is
             asked for the drawing: POST <api>/ui-view with draw)"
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
(defonce ^{:private true :doc "What the framework's own parts do as another address is about to be shown: key -> (fn [])."}
  leaving-hooks (atom {}))

(defn on-leaving!
  "Say what a part of the framework does as another address is about to be shown (a
  followed source's stream let go of, co.fwoar.moldable.follow), beside the host's own
  `:leaving!`."
  [k f]
  (swap! leaving-hooks assoc k f)
  nil)

(defn leaving! []
  ((:leaving! @host))
  (doseq [[_ f] @leaving-hooks] (f)))
(defn wrote!
  "A command of this session's own has written: what is shown (or the object `ref`,
  about to be)."
  ([] (wrote! nil))
  ([ref] ((:wrote! @host) ref)))
(defn lost! [path] ((:lost! @host) path))
(defn scroll-to-fragment! [id] ((:scroll-to-fragment! @host) id))

(defn set-content! [html]
  (if-let [f (:set-content! @host)]
    (f html)
    ;; what was there is evicted before it goes (a graph's simulation is stopped)
    (when-let [m (mount)]
      (doseq [child (nodes m)] (evict-tree! child))
      (html! m html))))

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

(defonce ^{:doc "What makes a drawn query interactive where the application says nothing
  else: {:hydrate-view! :render-into!}, set by co.fwoar.moldable.force."}
  direct (atom nil))

(defn hydrate-view!
  "Make a server-drawn table or graph interactive: the application's way, else the
  framework's (co.fwoar.moldable.force) -> a promise of a graph's simulation, or nil."
  [box what on-node-click]
  (when-let [f (or (:hydrate-view! @host) (:hydrate-view! @direct))]
    (f box what on-node-click)))

(defn render-into!
  "Draw a query's result into a box -> a promise."
  [box src view]
  (if-let [f (or (:render-into! @host) (:render-into! @direct))]
    (f box {:src src :inputs [] :view view :opts {}})
    (js/Promise.resolve nil)))

(defn graph-render
  "The server's drawing of a query in a view (GET <api>/graph?fn=render) -> a
  promise of its HTML."
  [src inputs view opts]
  (-> (fetch-json (api "graph?fn=render&args=" (enc (js/JSON.stringify (clj->js [src inputs view opts])))))
      (.then (fn [out] (get-in out ["result" "html"])))))

(defn ui-page
  "Draw a named UI document in `given` state -> a promise of {\"html\" \"title\" ...}."
  [name given]
  (if-let [f (:ui-page @host)]
    (f name given)
    (fetch-json (str (api "ui/" (enc name))
                     (when (seq given) (str "?state=" (enc (js/JSON.stringify (clj->js given)))))))))
