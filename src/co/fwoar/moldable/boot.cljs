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
            [co.fwoar.moldable.plugins :as plugins]
            [co.fwoar.moldable.route :as route]))

(def home "The document an application opens on." "main")

(client/effect!
 "show-home"
 (fn [_ _]
   (-> (dom/fetch-json (dom/api "ui"))
       (.then (fn [{:strs [uis]}]
                ;; the frame is not a page of the application
                (let [names (disj (set (map #(get % "name") uis)) "shell")]
                  (cond
                    ;; nothing made yet: the designer, on the first document
                    (empty? names)
                    (do (.replaceState js/history nil "" (str (dom/ui-href home) "?design=1&first=designer"))
                        (route/dispatch!))
                    (contains? names home) (client/show home)
                    :else (client/show "")))
                false)))))

;; here the server draws every UI: a plugin that registers a component, a
;; capability or a command for both sides has nothing to register in the page
(plugins/expose! 'co.fwoar.moldable.ui
                 {'register!     (fn [tag & _] tag)
                  'capability!   (fn [need & _] need)
                  'extend-table! (fn [& _] nil)})

(defonce ^{:doc "The address is shown, once the page is in place and the project's plugins have run."} started
  (do (.then (plugins/load!) (fn [_] (route/dispatch!))) true))
