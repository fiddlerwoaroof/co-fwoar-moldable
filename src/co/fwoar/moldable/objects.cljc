(ns co.fwoar.moldable.objects
  "What an object is in an application that is only its UIs (co.fwoar.moldable.app):
  an entity with an :object/id, called by its :object/title, of the type its
  :object/type names. Portable, so the same host adapter is told to the framework
  on the server (co.fwoar.moldable.app) and wherever else its UIs are drawn — a
  native port's core, running in a JavaScript engine (libs/moldable-native) — and
  both draw the same thing."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.db :as d])
  #?(:clj (:import (java.net URLEncoder))))

(defn form-encode
  "A string as one form-encoded URL component, as java.net.URLEncoder writes it in
  UTF-8 (a space as +; only letters, digits and . - * _ left as they are), on
  either side."
  [s]
  #?(:clj  (URLEncoder/encode (str s) "UTF-8")
     :cljs (-> (js/encodeURIComponent (str s))
               (str/replace "%20" "+") (str/replace "!" "%21") (str/replace "'" "%27")
               (str/replace "(" "%28") (str/replace ")" "%29") (str/replace "~" "%7E"))))

(defn describe
  "An entity as the framework describes one: {:eid :ref :title :ns :exists}."
  [db eid]
  (let [e     (d/entity db eid)
        label (:tx/label e)
        src   (:tx/source e)]
    {:eid    eid
     :ref    (:object/id e)
     :title  (or (not-empty (:object/title e))
                 (when (or (not-empty label) (not-empty src))
                   (str "tx: " (or src "authored") (when (not-empty label) (str " · " label))))
                 (not-empty (:type/name e))
                 (some-> (:attr/ident e) str not-empty)
                 (not-empty (:moldable/title e))
                 (not-empty (:moldable/name e))
                 (not-empty (:object/id e))
                 (str "#" eid))
     :ns     (cond (:type/name e) "type"
                   (:attr/ident e) "attr"
                   (or (not-empty label) (not-empty src)) "tx"
                   (:moldable/kind e) (:moldable/kind e)
                   (:object/id e) (or (:object/type e) "object"))
     :exists true}))

(defn- explorer-input
  "One input of a view's query as the query screen reads it back: an entity's id
  or a number as it is, anything else as a string."
  [x]
  (let [s (str x)]
    (if (and (seq s) (every? (set "0123456789") s)) s (pr-str s))))

(def adapter
  "The host adapter (co.fwoar.moldable.graph/adapt!) for these objects. An
  object's address opens it in the inspector; a view's query is explored on the
  query screen (ui/query), where it is written out to change and run — with what
  it was given as its inputs (the screen's `in` slot: a vector, an entity by its
  id), so that a view of one object opens on that object's answer."
  {:ident         :object/id
   :entid         (fn [db ref] (d/entid db [:object/id ref]))
   :object?       (fn [db eid] (some? (:object/id (d/entity db eid))))
   :describe      describe
   :primary-type  (fn [db eid] (or (:object/type (d/entity db eid)) "entity"))
   :href          (fn [ref] (str "/ui/inspect?path=" (form-encode ref)))
   :link-attr     :object/links
   :explorer-href (fn [src inputs _view]
                    (str "/ui/query?q=" (form-encode (str "=" src))
                         (when (seq inputs)
                           (str "&in=" (form-encode (str "=[" (str/join " " (map explorer-input inputs)) "]"))))))})
