(ns fire.wet
  "How wet it is, cell by cell: from rain, a bucket, a burst pipe. What is wet hardly catches
   fire, and puts one out (fire.fire). It does not flow, and dries the faster the warmer it is
   (sim.heat): in most of a day at 14 degrees, in a few hours beside a fire, and in a frost not at all.
   What lies under snow (snow.snow) is as wet as that is deep.

   OURS. RimWorld knows only that it rains.

   (:wet world) is a field (sim.field), 0 to 1000 a cell, and nil while it is dry everywhere: then
   all of this costs nothing. What is water to begin with says :soaked? in its terrain def.

   What wets lastingly is plugged in at :wet: {:at cell, or :sky for all that has no roof, :units
   so many each `every` ticks}."
  (:require
   [sim.defs     :as defs]
   [sim.elements :as elements]
   [sim.field    :as field]
   [sim.heat     :as heat]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]
   [snow.snow     :as snow]
   [sim.tile     :as tile]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(def ^:const every "Ticks from one step to the next." 75)
(def ^:const ^:private soaked "Units, on a cell that can take no more." 1000)
(def ^:const ^:private parts "The field counts in hundredths of a unit, or little warmth would dry nothing." 100)
(def ^:const ^:private dries "Units in a step for each degree over freezing, up to 100." 0.2)

(defn- units
  "What has wetted `cell`, 0 to 1000."
  ^double [world [x y]]
  (let [{:keys [width] :as grid} (:grid world)
        now (:wet world)]
    (if (field/fits? now grid) (/ (aget (field/cells now) (tile/idx width x y)) (double parts)) 0.0)))

(defn- water? [world [x y]]
  (:soaked? (defs/terrain (tile/tile-at (:grid world) x y))))

(defn share
  "How wet `cell` is, 0 to 1."
  ^double [world cell]
  (if (water? world cell)
    1.0
    (max (snow/depth world cell) (/ (units world cell) (double soaked)))))

(defn- change
  "`world` with (f i now) in place of what the field says of every cell, i being its index, held
   between dry and soaked."
  [world f]
  (let [{:keys [width height tiles] :as grid} (:grid world)
        now (:wet world)
        out (int-array (count tiles))
        in  (if (field/fits? now grid) (field/cells now) out)]
    (loop [i 0, wet? false]
      (if (< i (alength out))
        (let [units (max 0 (min (* (long soaked) (long parts)) (long (f i (aget in i)))))]
          (aset out i (int units))
          (recur (inc i) (or wet? (pos? units))))
        (assoc world :wet (when wet? (field/field width height out)))))))

(defn- wetted
  "`world` after `units` more on the cells `at`: a set of them, or :sky for all without a roof."
  [world at units]
  (let [width (:width (:grid world))
        more  (Math/round (* (double units) (long parts)))
        roofs (:cells (:roof-grid world))
        here? (if (= :sky at)
                #(nil? (nth roofs %))
                (into #{} (map (fn [[x y]] (tile/idx width x y))) at))]
    (change world (fn [i now] (if (here? i) (+ (long now) more) now)))))

(defn- dried
  "`world` after so many `steps` in which it only dried."
  [world steps]
  (let [degrees (field/cells (heat/of-world world))]
    (change world (fn [i now]
                    (- (long now)
                       (Math/round (* (long steps) (long parts) (double dries) (max 0.0 (min 100.0 (/ (aget degrees (int i)) 1000.0))))))))))

(defn wet-system
  "Normal band."
  [world _due]
  (if-not (schedule/due? (:clock world 0) every 0)
    world
    (reduce (fn [w {:keys [at units]}] (wetted w (if (= :sky at) at [at]) units))
            (cond-> world (:wet world) (dried 1))
            (mapcat #((:gives %) world) (plug/entries :wet)))))

(def ^:const ^:private rain
  "Units in a step of a good rain. It soaks dry ground in two hours, and has a wildfire down in
   two or three."
  40)

(defn- rained [world]
  (let [hard (weather/falling world)]
    (when (pos? hard)
      [{:at :sky :units (* (double rain) hard)}])))

(defn- note [world cell]
  (let [wet (units world cell)]
    (cond (<= 600 wet) "Soaked"
          (<= 100 wet) "Wet")))

(plug/add! :state {:id :wet :fresh (constantly nil)})
(plug/add! :wet {:id :buildings :order 10 :gives #(elements/given-by-buildings % :wet)})
(plug/add! :wet {:id :rain :order 20 :gives rained})
(plug/add! :element {:id :wet :order 20 :pour wetted})
(plug/add! :tile-note {:id :wet :order 6 :note note})
;; By how warm it is now, which was put right before.
(plug/add! :catch-up {:id :wet :order 70 :run (fn [world missed] (cond-> world (:wet world) (dried (quot (long missed) (long every)))))})
;; It dries by how warm it is in this tick.
(plug/add! :tick/normal {:id :wet :order 157 :run wet-system})
