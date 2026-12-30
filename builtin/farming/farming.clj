(ns farming.farming
  "Fields: what a growing zone (sim.zone) wants done, by RimWorld's rules.

   A crop is any plant with :sow-work (things.edn). Each cell of a growing zone is to have
   the zone's :crop on it. Whatever stands there full grown is harvested without anybody
   asking, and the bare cell sown again; any other plant is cleared away first, and so is a
   tree right beside the cell, unless the zone says :cut? false. Nothing is sown in the
   cold, nor under a roof, where there is no light to grow by. A crop that :needs-dark? wants the
   roof, and the cold of its own cell counts for it (fungus.edn).

   Of a zone of the kind :growing the world keeps its :crop, :sow? false while the player wants nothing
   new sown there, and :cut? false to keep other plants there from being cut."
  (:require
   [clojure.string :as str]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.entity   :as entity]
   [sim.flora    :as flora]
   [sim.health   :as health]
   [sim.job      :as job]
   [sim.movement :as movement]
   [sim.plug     :as plug]
   [sim.research :as research]
   [sim.reservation :as reservation]
   [sim.schedule :as schedule]
   [sim.skill    :as skill]
   [sim.text     :as text]
   [sim.think    :as think]
   [sim.tick-delta :as td]
   [sim.tile     :as tile]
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

(defn- bed
  "The ground that is grown on in zone `z`, by the :bed its crop wants (fungus.edn), nil being soil."
  [z]
  (:bed (defs/thing (:crop z))))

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
   how is asked when the zone is painted (`first-crops`) and when its crop is chosen (`choices`)."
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
  "What is to be sown, as [cell crop], leaving out the cells in the set that the delay
   `sites` gives, where there is or will be a building, and those with a plant in the way that is not to be cut."
  [world sites]
  (into []
        (mapcat (fn [z]
                  (when-let [crop (wanted-in z)]
                    (for [cell (:cells z)
                          :when (and (warm-enough? world crop cell)
                                     (not= crop (:def (flora/plant-at world cell)))
                                     (not (contains? @sites cell))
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

;; --- the work ----------------------------------------------------------------

(defn sow
  "A job to SOW `crop` on `cell`, from `stand` beside it or on it. The work done banks on the
   JOB, so somebody called away starts over, as in RimWorld. Reserves the cell."
  [crop cell stand]
  {:type       :sow
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :crop       crop
   :cell       cell
   :stand      stand
   :phase      :go-to-cell    ; :go-to-cell | :sow
   :path       nil
   :path-index 0})

(def ^:private site-check-ticks
  "How often a sower looks whether something is to be built there, which takes a look at
   every building."
  50)

(defn- sow-delta
  [world pawn]
  (let [job  (:job pawn)
        pid  (:id pawn)
        {:keys [crop cell]} job]
    (cond
      (job/done? job) td/empty-delta

      ;; Another crop is wanted by now, or none, or something has come up there, or somebody
      ;; has planned a building.
      (or (not (wants? world crop cell))
          (and (schedule/due? (long (:clock world)) (long site-check-ticks) (long pid))
               (entity/building-at world cell)))
      (job/mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-cell
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (job/next-phase-delta pid :sow))
            :failed  (td/cat-delta d (job/mark-state-delta pawn :failed))
            :walking (td/cat-delta d (job/mark-in-progress-delta pawn))))

        :sow
        (let [done (+ (double (:sow-progress job 0)) (skill/work-speed world pawn :grow))]
          (td/cat-delta
           (job/work-xp-delta pawn :grow)
           (cond
             (< done (double (:sow-work (defs/thing crop))))
             (td/delta [(td/assoc-in-op pid [:job :sow-progress] done)])

             ;; Since the last look.
             (entity/building-at world cell)
             (job/mark-state-delta pawn :failed)

             :else
             (td/cat-delta
              {:ops [(td/add-op (entity/make-flora crop cell 0.0))]
               :log [{:type :job/sowed :pawn pid :crop crop :at cell}]}
              (job/mark-state-delta pawn :complete)))))))))

(defn- give-harvest
  "The nearest plant to harvest in a growing zone. Nobody has to order it."
  [world pawn ctx]
  (->> @(:to-harvest ctx)
       (filter #(reservation/reservable? (:claims ctx) (:id %) (:id pawn)))
       (sort-by (juxt #(think/manhattan (:pos pawn) (:pos %)) :id))
       (some #(some-> (think/chop-job world pawn ctx %) (assoc :unasked? true)))))

(defn- give-sow
  "The nearest bare cell of a growing zone to sow, or the plant in its way to clear. Anybody
   can fell a tree for a crop that is beyond them."
  [world pawn ctx]
  (let [free? #(reservation/reservable? (:claims ctx) % (:id pawn))]
    (->> @(:to-sow ctx)
         (filter (fn [[cell _]] (free? cell)))
         (sort-by (fn [[cell _]] [(think/manhattan (:pos pawn) cell) cell]))
         (some (fn [[cell crop]]
                 (let [plant (in-the-way world cell)
                       able? (skilled-enough? pawn crop)]
                   (cond
                     (and plant (or able? (blocks-sowing? plant)))
                     (when (free? (:id plant))
                       (think/clear-job world pawn ctx plant))

                     (and able? (nil? plant))
                     (when-let [stand (think/stand-at world pawn ctx cell)]
                       (sow crop cell stand)))))))))

(defn sower?
  "Is there anybody who can and will sow `crop`?"
  [world crop]
  (boolean (some #(and (not (health/downed? %))
                       (pos? (long (:grow (think/pawn-priorities %) 0)))
                       (skilled-enough? % crop))
                 (entity/colonists world))))

;; --- the zone ----------------------------------------------------------------

(defn- takes?
  "Can `cell` be part of field `z`: soil that crops grow in, or the bed that its crop wants?"
  [world z [x y]]
  (let [terrain (tile/tile-at (:grid world) x y)]
    (if-let [wanted (bed z)]
      (= wanted (:bed (tile/terrain-info terrain)))
      (>= (tile/fertility terrain) (double (defs/rule :farm-fertility))))))

(defn says
  "How field `z` does, as [s tone]."
  [world z]
  (let [{:keys [held-up] :as field} (summary world z)]
    (cond (= :off held-up)               ["Nothing new is being sown." nil]
          (not (sower? world (:crop z))) ["Nobody here can sow this. It takes [Grow](work) work, and skill." :warn]
          (= :cold held-up)              ["Too cold to sow." :warn]
          (misplaced field)              [(misplaced field) :warn]
          :else                          ["Sown and harvested without orders." nil])))

(defn- full [world z]
  (let [{:keys [cells sown growth]} (summary world z)]
    (str sown " of " (text/many cells "cell" "cells") " sown"
         (when (pos? (long sown)) (str ", " (Math/round (* 100.0 (double growth))) "% grown")))))

(defn- mended
  "When what field `z` was sown with is gone from the game: [the field with what else can grow there, or nil, what to say of it]."
  [world {:keys [crop cells] :as z}]
  (when (and crop (nil? (defs/thing crop)))
    (let [beds    (into #{} (map (fn [[x y]] (:bed (tile/terrain-info (tile/tile-at (:grid world) x y))))) cells)
          instead (first (filter #(contains? beds (:bed (defs/thing %))) (first-crops world)))]
      [(when instead (assoc z :crop instead))
       (str "what was sown in " (str/lower-case (zone/label z))
            (if instead (str " (now " (str/lower-case (crop-name instead)) ")") ", and the zone with it"))])))

(defn- under-way [world]
  (for [z (zone/zones world :growing)
        :let [{:keys [cells sown growth held-up] :as field} (summary world z)
              days (Math/ceil (* (days world z (:crop z)) (- 1.0 (double growth))))]
        :when (pos? (long sown))]
    {:key      [:field (:id z)]
     :label    (str (crop-name (:crop z)) " field")
     :shorter  [(crop-name (:crop z))]
     :sign     :grow
     :value    (cond (= :cold held-up) "too cold"
                     (< days 1.0)      "nearly ripe"
                     :else             (text/many (long days) "day" "days"))
     :progress growth
     :lines    [(str sown " of " cells " cells sown.")
                (cond (= :cold held-up)   "Nothing grows in this cold."
                      (misplaced field) (misplaced field)
                      :else               "Harvested by itself when it is ripe, by somebody with [Grow](work) work.")]
     :go       [:zone (:id z)]}))

(plug/add! :zone {:id :growing :order 20 :label "Growing zone" :color [0.36 0.22 0.10 0.42] :left "What grows there stays."
                  :takes? takes? :ground bed :fresh (fn [world] (for [crop (first-crops world)] {:crop crop}))
                  :says says :full full :mended mended
                  :note (fn [_world {:keys [crop]}] (some-> crop defs/thing-label))})

(plug/add! :think/view   {:id :to-harvest :view to-harvest})
(plug/add! :think/view   {:id :to-sow :view (fn [world] (to-sow world (delay (into #{} (mapcat entity/footprint) (entity/buildings world)))))})
(plug/add! :work/type    {:id :grow :order 60 :label "Grow" :sign :grow})
(plug/add! :work/giver   {:id :harvest :work {:grow 10} :give give-harvest})
(plug/add! :work/giver   {:id :sow     :work {:grow 20} :give give-sow})
(plug/add! :work/skilled {:id :sow :phase :sow :work :grow})
(plug/add! :job          {:id :sow :go-on sow-delta :claims (reservation/under :cell)})
(plug/add! :doing        {:id :sow :says (fn [_ _ {:keys [crop]}] (if crop (str "Sowing " (str/lower-case (defs/thing-label crop))) "Sowing"))})
(plug/add! :under-way    {:id :fields :order 30 :look under-way})
