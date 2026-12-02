(ns co.fwoar.moldable.plugins.sci
  "The interpreter that runs a page's plugins (co.fwoar.moldable.plugins): SCI,
  with the framework's browser namespaces and whatever the application exposed.
  A script of its own, loaded when there is a plugin to run."
  (:require [co.fwoar.moldable.client]
            [co.fwoar.moldable.dom]
            [co.fwoar.moldable.interact]
            [co.fwoar.moldable.live]
            [co.fwoar.moldable.plugins :as plugins]
            [co.fwoar.moldable.route]
            [co.fwoar.moldable.sheet]
            [sci.core :as sci]))

(defn- context []
  (sci/init
   {:namespaces (merge
                 {'co.fwoar.moldable.client   (sci/copy-ns co.fwoar.moldable.client (sci/create-ns 'co.fwoar.moldable.client))
                  'co.fwoar.moldable.dom      (sci/copy-ns co.fwoar.moldable.dom (sci/create-ns 'co.fwoar.moldable.dom))
                  'co.fwoar.moldable.interact (sci/copy-ns co.fwoar.moldable.interact (sci/create-ns 'co.fwoar.moldable.interact))
                  'co.fwoar.moldable.live     (sci/copy-ns co.fwoar.moldable.live (sci/create-ns 'co.fwoar.moldable.live))
                  'co.fwoar.moldable.route    (sci/copy-ns co.fwoar.moldable.route (sci/create-ns 'co.fwoar.moldable.route))
                  'co.fwoar.moldable.sheet    (sci/copy-ns co.fwoar.moldable.sheet (sci/create-ns 'co.fwoar.moldable.sheet))}
                 @plugins/more)
    :classes    {'js js/globalThis :allow :all}
    :features   #{:cljs}}))

(defn- evaluate [ctx {:strs [name file source]}]
  (try
    (sci/eval-string* ctx source)
    {:name name :file file}
    (catch :default e
      (js/console.error (str "the plugin " name " (" file ") did not load:") e)
      {:name name :file file :error (or (ex-message e) (str e))})))

(reset! plugins/evaluator
        (fn [sources]
          (let [ctx (context)]
            (mapv #(evaluate ctx %) sources))))
