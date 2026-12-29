(ns sim.dying
  "Whoever bleeds to death, awake, while nobody who is up could dress the wound: that is known before it
   happens, and :dying says so (sim.events). What comes of it is for others to say: a letter, somebody who
   sits with them. The player can still wake a doctor, send one, or find a way to them.

   It is announced ONCE for each time they come to it. While the wound bleeds on it is the same time,
   whoever wakes up or falls down meanwhile; dressed, or closed by itself, and it is over."
  (:require
   [sim.calendar :as calendar]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.health   :as health]
   [sim.plug     :as plug]
   [sim.rest     :as rest]
   [sim.schedule :as schedule]
   [sim.think    :as think]))

(set! *warn-on-reflection* true)

(def ^:const ^:private conscious
  "Who has less than this can no longer be talked to."
  0.3)

(defn- awake? [pawn]
  (and (not (rest/asleep? pawn))
       (<= (double conscious) (health/capacity pawn :consciousness))))

(defn- help?
  "Is anybody up who could dress the wounds of `pawn`? Whoever is drafted could be sent."
  [world pawn]
  (boolean (some #(and (think/doctor-for? world pawn %)
                       (not (rest/asleep? %))
                       (think/obeys? world %))
                 (entity/colonists world))))

(defn until
  "The tick by which `pawn` will have no blood left, if it goes on like this."
  ^long [world pawn]
  (+ (long (:clock world 0))
     (long (* (double calendar/ticks-per-day) (/ (health/blood pawn) (health/bleed-rate pawn))))))

(defn- look-at
  "`world` after a look at how one of ours is doing."
  [world {:keys [id told-dying] :as pawn}]
  (let [bleeds? (health/bleeding-out? pawn)]
    (cond
      (and told-dying (not bleeds?))
      (entity/update-entity world id dissoc :told-dying)

      (and bleeds? (not told-dying) (awake? pawn) (not (help? world pawn)))
      (-> (entity/update-entity world id assoc :told-dying (long (:clock world 0)))
          (events/enqueue (events/event :dying {:pawn id :of :bled :until (until world pawn)})))

      :else world)))

(defn dying-system
  "Normal: every rare interval, at all who are wounded."
  [world _due]
  (if (zero? (rem (long (:clock world 0)) (long (:rare schedule/bands))))
    (reduce look-at world (filter #(or (:health %) (:told-dying %)) (entity/colonists world)))
    world))

(plug/add! :person {:id :told-dying :what "Since when everybody knows that they bleed to death"})
(plug/add! :tick/normal {:id :dying :order 107 :run dying-system})
