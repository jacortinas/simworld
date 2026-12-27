(ns sim.render.layers.dirt
  "The dirt on the floors, over the ground and under all that stands on it. What lies where is
   worked out in sim.render.dirt, and only for the cells that somebody has stepped on since.

   A STAND-IN, like its pictures: every mark is a sprite of its own, some twenty on a very dirty
   cell. That costs nothing for a few hundred cells in sight, and too much for thousands."
  (:require
   [sim.defs           :as defs]
   [sim.plug           :as plug]
   [sim.render.cull    :as cull]
   [sim.render.dirt    :as dirt]
   [sim.render.sprites :as sprites]))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks until all of it is looked at anew, as it fades: a tenth of a day." 3000)

(defonce ^:private floor (atom nil))     ; what sim.render.dirt/floor gave

(defn- floor-of [{:keys [dirt clock] :as world}]
  (let [[look _ built] (:look @floor)
        now            (quot (long (or clock 0)) (long every))]
    (if (and (= look now) (identical? dirt (:dirt @floor)) (identical? built (get-in world [:kinds :building])))
      @floor
      (swap! floor #(dirt/floor world now %)))))

(defn- draw [{:keys [world batch tile-size bounds]}]
  (when (seq (:dirt world))
    (let [height (long (:height (:grid world)))
          marks  (group-by :graphic (for [[cell {:keys [marks]}] (:made (floor-of world))
                                          :when (cull/in-bounds? bounds cell)
                                          m marks]
                                      m))]
      (doseq [graphic dirt/passes, m (marks graphic)]
        (sprites/draw-turned! batch graphic (update m :alpha * (defs/rule :dirt-shown)) (dirt/size m) tile-size height)))))

(plug/add! :layer {:id :dirt :at :land :order 1010 :draw draw})
