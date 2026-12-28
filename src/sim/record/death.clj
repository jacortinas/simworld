(ns sim.record.death
  "What stood round a death. sim.health writes down who died, and of what; this adds what nobody can
   ask for later: how cold it was, who was there, how far they would have had to go for a fire or for
   food. It hears of a death one tick after it, before anybody else does, as sim.health stands below
   all that is asked here."
  (:require
   [sim.calendar       :as calendar]
   [sim.defs           :as defs]
   [sim.distance       :as distance]
   [sim.entity         :as entity]
   [sim.fuel           :as fuel]
   [sim.health         :as health]
   [sim.heat           :as heat]
   [sim.pathgrid       :as pathgrid]
   [sim.plug           :as plug]
   [sim.record         :as record]
   [sim.rest           :as rest]
   [sim.roof           :as roof]
   [sim.social.opinion :as opinion]
   [sim.stock          :as stock]
   [sim.tile           :as tile]
   [sim.weather        :as weather]))

(set! *warn-on-reflection* true)

(def ^:const ^:private close-by "Who was within so many cells was there." 6)

(defn- close-by? [[x y] [a b]]
  (<= (max (abs (- (long x) (long a))) (abs (- (long y) (long b)))) (long close-by)))

(defn- state [pawn]
  (cond (health/downed? pawn) :down
        (rest/asleep? pawn)   :asleep
        :else                 :awake))

(defn- nearest
  "[steps thing] of the nearest of `things` on foot, or nil if there is no way to any. `ticks` is what
   it takes to walk to each cell; slow ground counts for more steps, but getting on to the thing
   itself for none."
  [world ^doubles ticks things]
  (let [width (long (:width (:grid world)))
        pace  (double (:move-ticks (defs/thing :colonist)))]
    (->> (for [{[x y :as cell] :pos :as thing} things
               :let [walk (when cell (aget ticks (tile/idx width x y)))]
               :when (and walk (< (double walk) Double/POSITIVE_INFINITY))]
           [(Math/round (/ (max 0.0 (- (double walk) (pathgrid/plan-cost world cell))) pace)) thing])
         (sort-by (fn [[steps thing]] [steps (:id thing)]))
         first)))

(defn- meals
  "For how many meals there is food in `held`: 0 only if there is none at all."
  ^long [held]
  (if (some #(:nutrition (defs/thing %)) (keys held)) (max 1 (stock/meals held)) 0))

(defn- days-here
  "Which day with the colony it was for the person `id`, from 1, or nil if nobody knows."
  [world id]
  (when-let [came (some #(when (#{:founded :joined} (:kind %)) (:at %)) (record/of world id))]
    (inc (- (calendar/day world) (calendar/day {:clock came})))))

(defn- surroundings
  "What there is to say of the place `at` where `person` died."
  [world {:keys [id social] :as person} at]
  (let [left   (entity/colonists world)
        ticks  (distance/from world [at])
        items  (entity/items world)
        held   (stock/held world)
        fires  (filterv #(pos? (fuel/ticks-left world %)) (fuel/fires world))
        far    (fn [n things] (let [[steps] (nearest world ticks things)] (cond-> {:count n} steps (assoc :steps steps))))
        [_ {[x y] :pos}] (nearest world ticks fires)
        who    (fn [standing] (mapv :id (filter #(= standing (opinion/standing (opinion/opinion world % person))) left)))
        days   (days-here world id)
        said   (:says (last (filter #(= id (:by %)) (:log social))))]
    (cond-> {:degrees (Math/round (heat/degrees world at))
             :outside (Math/round (weather/degrees world))
             :near    (into (sorted-map) (comp (filter #(close-by? at (:pos %))) (map (juxt :id state))) left)
             :liked   (who :friend)
             :hated   (who :rival)
             :left    (count left)
             :fire    (cond-> (far (count fires) fires) x (assoc :roofed? (roof/roofed? world x y)))
             :food    (far (meals held) (filter #(:nutrition (defs/thing (:def %))) items))
             :wood    (far (:wood held 0) (filter #(= :wood (:def %)) items))}
      days (assoc :days days)
      said (assoc :said said))))

(defn- look-round [world {:keys [fact at person]}]
  (cond-> world (and fact at) (record/add fact (surroundings world person at))))

(plug/add! :event {:id :record/death :order 1 :on :pawn-died :hear look-round})
