(ns co.fwoar.moldable.replay
  "Browser DOM replayer for CLIM output-record trees (parallel to
  MoldableSwiftUI). Keeps retained token history across redraws so unchanged
  subtrees arrive as {\"reuse\" true} stubs and patch in O(1) without HTML
  string serialization, template innerHTML parsing, or DOM subtree diffing."
  (:require [co.fwoar.moldable.dom :as dom]))

(defn create-history
  "Create a mutable replay history atom holding known record tokens."
  []
  (atom {:tokens {}}))

(defn reset-history!
  "Clear retained output-record tokens (when switching documents or mounts)."
  [history]
  (when history (reset! history {:tokens {}})))

(defn known-tokens
  "Map of {uid token} for output records that are both known in `history` and
  currently present in `root`'s remembered drawing."
  [history root]
  (let [in-dom (dom/known-in-drawing root)
        kept   (or (:tokens @history) {})]
    (into {} (for [[uid tok] in-dom :when (= tok (get kept uid))] [uid tok]))))

(defn- stamp-single!
  "When `frag` has exactly one top-level child and it is an element, stamp `uid`
  and `token` onto it via WeakMap marks."
  [frag uid token]
  (when (and frag uid token
             (= 1 (.-length (.-childNodes frag)))
             (= 1 (.-childElementCount frag)))
    (let [el (.-firstElementChild frag)]
      (dom/set-uid! el uid)
      (dom/set-token! el token)))
  frag)

(defn- parse-frag [html]
  (let [t (.createElement js/document "template")]
    (set! (.-innerHTML t) (str html))
    (.-content t)))

(defn- skeleton-html
  "Join container \"parts\" into an HTML string with <template data-mrec=\"i\">
  placeholders at each child slot."
  [parts]
  (apply str (for [p parts]
               (if (string? p)
                 p
                 (str "<template data-mrec=\"" (get p "child") "\"></template>")))))

(defn- collect-tokens
  "Extract {uid token} pairs emitted in `rec` (for records with actual tokens)."
  ([rec] (collect-tokens rec (transient {})))
  ([rec acc]
   (if-not (map? rec)
     (persistent! acc)
     (let [uid (get rec "uid")
           tok (get rec "token")
           acc (if (and uid tok) (assoc! acc uid tok) acc)]
       (if-let [kids (get rec "children")]
         (loop [ks (seq kids) a acc]
           (if ks
             (recur (next ks) (collect-tokens (first ks) a))
             (persistent! a)))
         (persistent! acc))))))

(defn- materialize!
  "Convert an output-record tree `rec` into a DocumentFragment ready for
  `dom/draw-fragment!`, emitting lightweight reuse stubs for unchanged subtrees
  present in `live-known`."
  [live-known rec]
  (let [uid (get rec "uid")
        tok (get rec "token")]
    (cond
      (and (get rec "reuse") uid tok (= tok (get live-known uid)))
      (let [frag (.createDocumentFragment js/document)
            stub (.createElement js/document "span")]
        (dom/mark-reuse! stub uid tok)
        (.appendChild frag stub)
        frag)

      (contains? rec "parts")
      (let [frag     (parse-frag (skeleton-html (get rec "parts")))
            children (get rec "children")
            slots    (vec (array-seq (.querySelectorAll frag "template[data-mrec]")))]
        (doseq [tpl slots]
          (let [i (js/parseInt (.getAttribute tpl "data-mrec") 10)]
            (if-let [child-rec (nth children i nil)]
              (.replaceWith tpl (materialize! live-known child-rec))
              (.remove tpl))))
        (stamp-single! frag uid tok))

      :else
      (stamp-single! (parse-frag (or (get rec "html") "")) uid tok))))

(defn replay-into!
  "Reconcile live container `root-el` from output-record tree `rec` using
  `history` and `dom/draw-fragment!` options."
  [history root-el rec draw-opts]
  (when (and root-el rec)
    (let [live-known (known-tokens history root-el)
          frag       (materialize! live-known rec)
          toks       (collect-tokens rec)]
      (swap! history update :tokens merge toks)
      (dom/draw-fragment! root-el frag draw-opts)
      true)))
