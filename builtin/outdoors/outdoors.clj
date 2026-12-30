(ns outdoors.outdoors
  "What the weather does to whoever is out in it, on a cell without a roof. RimWorld's rules.

   Bad weather slows them (:pace of the kind, weather.edn), and what comes down on them can leave
   them with a memory: whoever was out in the rain is soaked, and minds it for a few hours
   (:thought of what falls). So a covered way between two houses is worth building.

   That those with nothing to do keep out of the rain is in refuge.refuge; what lies on the ground
   afterwards is snow.snow."
  (:require
   [sim.entity   :as entity]
   [sim.mood     :as mood]
   [sim.plug     :as plug]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(defn- out?
  "Is `pawn` under the open sky?"
  [world {[x y :as pos] :pos}]
  (and (some? pos) (not (roof/roofed? world x y))))

(defn- pace
  "What the weather leaves of the speed of `pawn`."
  ^double [world pawn]
  (let [pace (weather/blend world #(:pace % 1.0))]
    (if (and (< pace 1.0) (out? world pawn)) pace 1.0)))

(defn exposed-system
  "Normal band, each of ours on their rare tick: whoever is out in it remembers what comes down on
   them."
  [world _due]
  (if-let [thoughts (weather/unpleasant world)]
    (let [clock    (long (:clock world))
          interval (long (:rare schedule/bands))]
      (reduce (fn [w {:keys [id] :as pawn}]
                (if (and (schedule/due? clock interval id) (out? w pawn))
                  (entity/update-entity w id update :thoughts #(reduce mood/add-thought % thoughts))
                  w))
              world
              (entity/colonists world)))
    world))

(plug/add! :stat {:id :outdoors :stats #{:move-speed} :factor pace})
(plug/add! :tick/normal {:id :outdoors :order 45 :run exposed-system})
