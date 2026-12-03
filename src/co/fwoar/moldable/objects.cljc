(ns co.fwoar.moldable.objects
  "What an object is in an application that is only its UIs (co.fwoar.moldable.app):
  an entity with an :object/id, called by its :object/title, of the type its
  :object/type names. Portable, so the same host adapter is told to the framework
  on the server (co.fwoar.moldable.app) and wherever else its UIs are drawn — a
  native port's core, running in a JavaScript engine (libs/moldable-native) — and
  both draw the same thing."
  (:require #?(:cljs [clojure.string :as str])
            [datascript.core :as d])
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
  (let [e (d/entity db eid)]
    {:eid    eid
     :ref    (:object/id e)
     :title  (or (not-empty (:object/title e)) (:type/name e) (some-> (:attr/ident e) str)
                 (:object/id e) (str "#" eid))
     :ns     (cond (:object/id e) (or (:object/type e) "object")
                   (:type/name e) "type"
                   (:attr/ident e) "attr")
     :exists true}))

(def adapter
  "The host adapter (co.fwoar.moldable.graph/adapt!) for these objects. An
  object's address opens it in the inspector; a view's query is explored on the
  query screen (ui/query), where it is written out to change and run (what it was
  given as input is not carried)."
  {:ident         :object/id
   :entid         (fn [db ref] (d/entid db [:object/id ref]))
   :object?       (fn [db eid] (some? (:object/id (d/entity db eid))))
   :describe      describe
   :primary-type  (fn [db eid] (or (:object/type (d/entity db eid)) "entity"))
   :href          (fn [ref] (str "/ui/inspect?path=" (form-encode ref)))
   :link-attr     :object/links
   :explorer-href (fn [src _inputs _view] (str "/ui/query?q=" (form-encode (str "=" src))))})
