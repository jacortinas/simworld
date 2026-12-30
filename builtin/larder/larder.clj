(ns larder.larder
  "Food keeps longer in the cold: from 10 degrees down it spoils more slowly, and from 0 down not
   at all, by the cell it lies on. RimWorld's rule. In somebody's hands it is as if it were warm.

   What a stack has is the tick it :spoils-at (sim.entity), and that is put off here by the time
   the cold has saved, before sim.simulation throws out what is due."
  (:require
   [sim.entity   :as entity]
   [sim.heat     :as heat]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(def ^:const ^:private cool "From here down, in degrees, food keeps longer." 10.0)

(defn pace
  "How fast food spoils where it is `degrees` warm, as a share of the usual."
  ^double [degrees]
  (-> (/ (double degrees) (double cool)) (max 0.0) (min 1.0)))

(defn- keep-system
  "Long band."
  [world due]
  (reduce (fn [w {:keys [id pos spoils-at]}]
            (let [saved (if (and pos spoils-at)
                          (Math/round (* (- 1.0 (pace (heat/degrees w pos))) (double (:long schedule/bands))))
                          0)]
              (if (pos? saved)
                (entity/update-entity w id update :spoils-at + saved)
                w)))
          world
          due))

(defn- note [world cell]
  (when (some :spoils-at (entity/items-at world cell))
    (let [p (pace (heat/degrees world cell))]
      (cond (zero? p) "Too cold to spoil"
            (< p 1.0) "Cool: food keeps longer"))))

(plug/add! :tick/long {:id :larder :order 5 :run keep-system})
(plug/add! :tile-note {:id :larder :order 20 :note note})
