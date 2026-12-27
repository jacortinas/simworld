(ns sim.farming
  "Fields: what a growing zone (sim.zone) wants done, by RimWorld's rules.

   A crop is any plant with :sow-work (things.edn). Each cell of a growing zone is to have
   the zone's :crop on it. Whatever stands there full grown is harvested without anybody
   asking, and the bare cell sown again; any other plant is cleared away first, and so is a
   tree right beside the cell, unless the zone says :cut? false. Nothing is sown in the
   cold, nor under a roof, where there is no light to grow by.

   Pure. sim.think hands the work out, sim.job does it."
  (:require
   [clojure.string :as str]
   [sim.defs     :as defs]
   [sim.flora    :as flora]
   [sim.research :as research]
   [sim.roof     :as roof]
   [sim.tile     :as tile]
   [sim.weather  :as weather]
   [sim.zone     :as zone]))

(set! *warn-on-reflection* true)

;; --- crops -----------------------------------------------------------------

(defn crops
  "The ids of everything that can be sown: the quickest first, then those that take skill."
  []
  (->> (defs/ids :thing)
       (filter #(:sow-work (defs/thing %)))
       (sort-by (juxt #(:sow-min-skill (defs/thing %) 0) #(:grow-days (defs/thing %)) identity))))

(defn known-crops
  "The crops the colony knows how to grow."
  [world]
  (remove #(research/locked-by world %) (crops)))

(defn locked-by
  "The research node that has to be finished before anything can be sown, or nil."
  [world]
  (when (empty? (known-crops world))
    (some #(research/locked-by world %) (crops))))

(defn first-crop
  "What a new growing zone is sown with until the player chooses: potatoes, which do well
   in poor soil too."
  [world]
  (let [known (known-crops world)]
    (or (some #{:potato-plant} known) (first known))))

(defn skilled-enough?
  "Can `pawn` sow `crop`?"
  [pawn crop]
  (>= (long (get-in pawn [:skills :plants :level] 0))
      (long (:sow-min-skill (defs/thing crop) 0))))

;; --- fields ----------------------------------------------------------------

(defn- wanted-in
  "The crop that growing zone `z` is to be sown with now, or nil. Whether the colony knows
   how is asked when the zone is painted and when its crop is chosen (sim.command)."
  [z]
  (when (and (:sow? z true) (:sow-work (defs/thing (:crop z))))
    (:crop z)))

(defn- sowable-ground?
  "Would `crop` live on `cell`: soil rich enough, and the open sky?"
  [world crop [x y]]
  (and (>= (tile/fertility (tile/tile-at (:grid world) x y))
           (double (:fertility-min (defs/thing crop) 0.0)))
       (not (roof/roofed? world x y))))

(defn sowing-weather?
  "Is it warm enough to sow?"
  [world]
  (pos? (weather/degrees world)))

(def ^:private beside
  [[-1 -1] [0 -1] [1 -1] [-1 0] [1 0] [-1 1] [0 1] [1 1]])

(defn blocks-sowing?
  "Does `plant` keep the cells around it from being sown too, as a tree does?"
  [plant]
  (boolean (:blocks-sowing? (defs/thing (:def plant)))))

(defn in-the-way
  "The plant that has to go before `cell` can be sown: whatever stands on it, or a tree
   beside it. nil when there is none."
  [world [x y :as cell]]
  (or (flora/plant-at world cell)
      (some (fn [[dx dy]]
              (let [plant (flora/plant-at world [(+ (long x) (long dx)) (+ (long y) (long dy))])]
                (when (blocks-sowing? plant) plant)))
            beside)))

(defn wants?
  "Is `cell` still to be sown with `crop`? A sower asks this all along."
  [world crop [x y :as cell]]
  (let [z (zone/zone-at world cell)]
    (and (= :growing (:kind z))
         (= crop (wanted-in z))
         (sowable-ground? world crop cell)
         (sowing-weather? world)
         (nil? (in-the-way world cell)))))

(defn to-harvest
  "The full grown plants in growing zones that give anything: the crop, and what else is
   ripe there as long as other plants may be cut."
  [world]
  (into []
        (mapcat (fn [z]
                  (filter #(and (flora/mature? %) (flora/ripe? %)
                                (or (:cut? z true) (= (:crop z) (:def %))))
                          (keep #(flora/plant-at world %) (:cells z)))))
        (zone/zones world :growing)))

(defn to-sow
  "What is to be sown, as [cell crop], leaving out the cells in `sites`, where there is or
   will be a building, and those with a plant in the way that is not to be cut."
  [world sites]
  (if-not (sowing-weather? world)
    []
    (into []
          (mapcat (fn [z]
                    (when-let [crop (wanted-in z)]
                      (for [cell (:cells z)
                            :when (and (not= crop (:def (flora/plant-at world cell)))
                                       (not (contains? sites cell))
                                       (sowable-ground? world crop cell)
                                       (or (:cut? z true) (nil? (in-the-way world cell))))]
                        [cell crop]))))
          (zone/zones world :growing))))

(defn crop-name
  "\"Rice\", what `crop` is called where it is clear that it is a plant."
  ^String [crop]
  (str/replace (defs/thing-label crop) #" plant$" ""))

(defn days
  "How many days `crop` takes in the soil of zone `z`, nights and all, on average over its cells."
  ^double [world z crop]
  (let [soils (frequencies (map (fn [[x y]] (tile/tile-at (:grid world) x y)) (:cells z)))]
    (/ (double (reduce + 0.0 (map (fn [[soil n]] (* (long n) (flora/days-to-grow crop soil))) soils)))
       (max 1 (count (:cells z))))))

(defn summary
  "What the player wants to know of growing zone `z`: how many :cells it has, how many of
   them are :sown with its crop, how far those are on average (:growth, 0..1), how many are
   :dark, under a roof where nothing grows, and why nothing is being sown (:held-up, :off or
   :cold), if so."
  [world z]
  (let [plants (filter #(= (:crop z) (:def %)) (keep #(flora/plant-at world %) (:cells z)))
        n      (count plants)]
    {:cells   (count (:cells z))
     :sown    n
     :growth  (if (zero? n) 0.0 (/ (double (transduce (map :growth) + 0.0 plants)) n))
     :dark    (count (filter (fn [[x y]] (roof/roofed? world x y)) (:cells z)))
     :held-up (cond (not (:sow? z true))         :off
                    (not (sowing-weather? world)) :cold)}))
