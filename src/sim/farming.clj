(ns sim.farming
  "Fields: what a growing zone (sim.zone) wants done, by RimWorld's rules.

   A crop is any plant with :sow-work (things.edn). Each cell of a growing zone is to have
   the zone's :crop on it. Whatever stands there full grown is harvested without anybody
   asking, and the bare cell sown again; any other plant is cleared away first, and so is a
   tree right beside the cell, unless the zone says :cut? false. Nothing is sown in the
   cold, nor under a roof, where there is no light to grow by. A crop that :needs-dark? wants the
   roof, and the cold of its own cell counts for it (fungus.edn).

   Pure. sim.think hands the work out, sim.job does it."
  (:require
   [clojure.string :as str]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.flora    :as flora]
   [sim.research :as research]
   [sim.roof     :as roof]
   [sim.tile     :as tile]
   [sim.text     :as text]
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

(defn- soil? "Does `crop` grow in soil, and not on a :bed laid for it?" [crop]
  (nil? (:bed (defs/thing crop))))

(defonce ^:private laid (atom nil))

(defn- beds
  "Every :bed that there is somewhere on the map."
  [world]
  (derived/kept laid [(:tiles (:grid world)) (defs/all :terrain)]
                (fn [_] (into #{} (keep #(:bed (tile/terrain-info %))) (into #{} (:tiles (:grid world)))))))

(defn locked-by
  "The research node that has to be finished before anything can be sown on this map, or nil. A crop
   that nobody has laid the ground for yet is none to be sown."
  [world]
  (let [known (known-crops world)]
    (when-not (or (some soil? known)
                  (some (beds world) (map #(:bed (defs/thing %)) known)))
      (some #(research/locked-by world %) (crops)))))

(defn first-crop
  "What a new growing zone on soil is sown with until the player chooses: potatoes, which do well
   in poor soil too."
  [world]
  (let [known (filter soil? (known-crops world))]
    (or (some #{:potato-plant} known) (first known))))

(defn first-crops
  "What new growing zones are sown with until the player chooses, one crop for each ground there is
   to grow on, soil first."
  [world]
  (concat (some-> (first-crop world) list)
          (->> (remove soil? (known-crops world))
               (group-by #(:bed (defs/thing %)))
               (sort-by key)
               (map (comp first val)))))

(defn choices
  "The known crops that would grow somewhere in zone `z`."
  [world z]
  (let [grounds (into #{} (map (fn [[x y]] (tile/tile-at (:grid world) x y))) (:cells z))]
    (filter (fn [crop] (some #(flora/takes? crop %) grounds)) (known-crops world))))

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
  "Would `crop` live on `cell`: the ground it wants, and the open sky or the dark?"
  [world crop [x y :as cell]]
  (and (flora/takes? crop (tile/tile-at (:grid world) x y))
       (nil? (flora/light-at-odds world crop cell))))

(defn warm-enough?
  "Is it warm enough to sow `crop` on `cell`?"
  [world crop cell]
  (pos? (flora/warmth-for world crop cell)))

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
         (warm-enough? world crop cell)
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
  (into []
        (mapcat (fn [z]
                  (when-let [crop (wanted-in z)]
                    (for [cell (:cells z)
                          :when (and (warm-enough? world crop cell)
                                     (not= crop (:def (flora/plant-at world cell)))
                                     (not (contains? sites cell))
                                     (sowable-ground? world crop cell)
                                     (or (:cut? z true) (nil? (in-the-way world cell))))]
                      [cell crop]))))
        (zone/zones world :growing)))

(defn crop-name
  "\"Rice\", what `crop` is called where it is clear that it is a plant."
  ^String [crop]
  (str/replace (defs/thing-label crop) #" plant$" ""))

(defn days
  "How many days `crop` takes in the ground of zone `z`, nights and all, on average over the cells
   where it grows."
  ^double [world z crop]
  (let [soils (frequencies (filter #(flora/takes? crop %)
                                   (map (fn [[x y]] (tile/tile-at (:grid world) x y)) (:cells z))))]
    (/ (double (reduce + 0.0 (map (fn [[soil n]] (* (long n) (flora/days-to-grow crop soil))) soils)))
       (double (max 1 (long (reduce + (vals soils))))))))

(defn summary
  "What the player wants to know of growing zone `z`: how many :cells it has, how many of
   them are :sown with its crop, how far those are on average (:growth, 0..1), how many are
   :dark, under a roof where its crop does not grow, and why nothing is being sown (:held-up, :off or
   :cold), if so. Where there are any, also how many are too :bright for what grows in the dark, or
   without a roof, and how many are :other ground than its crop wants."
  [world z]
  (let [crop   (:crop z)
        plants (filter #(= crop (:def %)) (keep #(flora/plant-at world %) (:cells z)))
        n      (count plants)
        light  (frequencies (map #(flora/light-at-odds world crop %) (:cells z)))
        bright (+ (long (:roof light 0)) (long (:light light 0)))
        other  (count (remove (fn [[x y]] (flora/takes? crop (tile/tile-at (:grid world) x y))) (:cells z)))]
    (cond-> {:cells   (count (:cells z))
             :sown    n
             :growth  (if (zero? n) 0.0 (/ (double (transduce (map :growth) + 0.0 plants)) n))
             :dark    (:dark light 0)
             :held-up (cond (not (:sow? z true))                            :off
                            (not-any? #(warm-enough? world crop %) (:cells z)) :cold)}
      (pos? bright) (assoc :bright bright)
      (pos? other)  (assoc :other other))))

(defn misplaced
  "What is wrong with where a field lies, by its `summary`, in a sentence; nil if nothing is."
  [{:keys [cells dark bright other]}]
  (let [say (fn [n one many end]
              (if (= n cells)
                (str "All of it " one end)
                (str (text/many n (str "cell " one) (str "cells " many)) end)))]
    (cond other              (say other "is" "are" " other ground than this grows on.")
          bright             (say bright "has" "have" " too much light or no roof. This grows in the dark.")
          (pos? (long dark)) (say dark "lies" "lie" " under a roof, where this does not grow."))))
