(ns triggers.areas
  "The areas that set something off, for the Hitbox view (F5): one that waits for somebody to walk in is pink, one that
   waits to be seen is violet."
  (:require
   [sim.defs :as defs]
   [sim.plug :as plug]))

(def ^:private colors {:entered [1.00 0.25 0.85], :seen [0.65 0.45 1.00]})

(defn- areas [world]
  (for [{:keys [script area]} (:triggers world)
        :let [fires (:fires (defs/entry :script script))]]
    {:area area :kind fires :label (name script) :color (colors fires [1.0 1.0 1.0])}))

(plug/add! :hitbox {:id :triggers :areas areas})
