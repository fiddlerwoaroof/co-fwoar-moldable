(ns co.fwoar.moldable.snapshot
  "What a store sends for UIs to be drawn where the graph is not — its graph, its
  composite components — as the portable code takes it: JSON text, or the JavaScript
  object it was read as, made data."
  (:require [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.ui :as ui]))

(defn- parsed ^js [x] (if (string? x) (js/JSON.parse x) x))

(defn load-snapshot
  "Read a serialized graph snapshot ({db, built, stats, schema}) -> {:db :built :stats
  :schema}."
  [snap]
  (let [^js s (parsed snap)]
    {:db     (d/from-serializable (.-db s))
     :built  (.-built s)
     :stats  (or (js->clj (.-stats s)) {})
     :schema (js->clj (or (.-schema s) #js {}))}))

(defn load-library
  "Read composite component sources ({tag: EDN text}) -> {tag definition}
  (co.fwoar.moldable.ui/load-library)."
  [sources]
  (ui/load-library (if (map? sources) sources (js->clj (or (parsed sources) #js {})))))
