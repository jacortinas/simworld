(ns sim.damage
  "How much a thing has suffered, be it a wall, a tree or a stack of wood. A body is another
   matter (sim.health).

   :holds-out in a thing def is how much it takes, in RimWorld's hit points; what has none cannot
   be damaged. :damage on the entity is how much of that is gone, and is not there while it is
   whole. All the units of a stack share one, as in RimWorld.

   Only `harm` writes it. What has had all it can take is gone, and the event :destroyed says what
   it was. Nothing is left of it: OURS, as RimWorld leaves some of what a building cost.

   What is only planned, or in somebody's hands, is out of harm's way. RimWorld's carried things
   and half-built frames are not, but nobody plays for that."
  (:require
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.events       :as events]
   [sim.record.hands :as hands]))

(set! *warn-on-reflection* true)

(defn holds-out
  "How much `e` takes before it is gone, or nil if nothing can happen to it."
  [e]
  (when (and (:pos e) (not (entity/blueprint? e)))
    (:holds-out (defs/thing (:def e)))))

(defn share
  "How much of `e` is gone, 0 to 1."
  ^double [e]
  (/ (double (:damage e 0.0)) (double (:holds-out (defs/thing (:def e)) 1.0))))

(defn- roof-loses
  "`world` in which `e` holds no roof any more, if it did. What was not ours may have been brought down
   by anything."
  [world {:keys [pos def]}]
  (let [{:keys [holds-roof? found-only?]} (defs/thing def)]
    (cond-> world
      holds-roof? (hands/took (into [:holder] pos) (if found-only? :nobody :destroyed)))))

(defn harm
  "The world after entity `id` has suffered `amount`; less than nothing mends it."
  [world id amount]
  (let [e     (entity/entity world id)
        most  (holds-out e)
        total (+ (double (:damage e 0.0)) (double amount))]
    (cond
      (nil? most)              world
      (>= total (double most)) (-> (entity/remove-entity world id)
                                   (roof-loses e)
                                   (events/enqueue (events/event :destroyed {:thing e})))
      (pos? total)             (entity/update-entity world id assoc :damage total)
      :else                    (entity/update-entity world id dissoc :damage))))
