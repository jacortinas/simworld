(ns sim.travel-plans
  "Where people from elsewhere go (sim.travelers): in at one edge of the map and out at the
   other, or to a place where they can stay by the colony. Pure, and seeded by the tick.

   A plan is the cell where a party comes in, and what goes into the party:
     [from {:errand :pass  :spot cell :out cell}]
     [from {:errand :visit :spot cell :fire id-or-nil}]"
  (:require
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.party    :as party]
   [sim.pathgrid :as pathgrid]
   [sim.regions  :as regions]
   [sim.rng      :as rng]
   [sim.trigger  :as trigger]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

(def ^:private salt {:in 8111 :out 8112 :spot 8113})

(defn- seed
  "The seed for one choice at this tick."
  [world choice]
  (rng/derive-seed (:rng-seed world 0) (:clock world 0) (salt choice)))

;; --- across the map --------------------------------------------------------

(def ^:private far-enough
  "Where nobody can get out at the other side of the map they go out at least this many cells
   from where they came in, or failing that, this many: two fifths of the side of a map and
   one fifth, as RimWorld's 100 and 50 cells are."
  [64 32])

(defn- across?
  "Are the edge cells `a` and `b` on opposite sides of the map?"
  [{:keys [width height]} [ax ay] [bx by]]
  (or (= #{0 (dec (long width))} (hash-set ax bx))
      (= #{0 (dec (long height))} (hash-set ay by))))

(defn- ways-through
  "The cells to go out by for somebody who comes in at `from`."
  [world from cells]
  (let [cells (filterv #(regions/reachable? world from %) cells)
        apart (fn [least] (filterv #(<= (double least) (party/distance from %)) cells))]
    (or (not-empty (filterv #(across? (:grid world) from %) cells))
        (some (comp not-empty apart) far-enough))))

(defn pass
  "The plan for crossing the map, or nil when there is no way through, or in the cold, in
   which nobody sets out."
  [world]
  (when-not (weather/cold-snap world)
    (let [cells     (party/ways-in world)
          [order _] (rng/shuffle (seed world :in) cells)]
      (first (for [from (take 20 order)
                   :let [out (first (rng/pick (seed world :out) (ways-through world from cells)))]
                   :when out]
               [from {:errand :pass :spot out :out out}])))))

;; --- to the colony ---------------------------------------------------------

(defn fires
  "What there is to sit around, for somebody who comes from `from`."
  [world from]
  (filterv #(and (entity/built? %)
                 (:gather-spot? (defs/thing (:def %)))
                 (regions/reachable? world from (:pos %))
                 (not (trigger/unsafe? world (:pos %))))
           (entity/buildings world)))

(def ^:private just-outside
  "[dx dy] to the cells that are near something without being on top of it."
  (vec (for [dy (range -14 15) dx (range -14 15)
             :when (<= 8.0 (party/distance [0 0] [dx dy]) 14.0)]
         [dx dy])))

(def ^:const ^:private tries 60)
(def ^:const ^:private elbow-room 6.0)

(defn- near-one-of
  "`tries` seeded cells, each just outside one of the cells `ours`."
  [seed ours]
  (->> [nil seed]
       (iterate (fn [[_ s]]
                  (let [[[x y] s]   (rng/pick s ours)
                        [[dx dy] s] (rng/pick s just-outside)]
                    [[(+ (long x) (long dx)) (+ (long y) (long dy))] s])))
       rest
       (take tries)
       (map first)))

(defn- outside-the-colony
  "A place in the open near something the colony has built, or, with nothing built yet, near
   one of its people, that one can get to from `from`; or nil. If possible it is not in the
   middle of what they have built."
  [world from]
  (let [ours    (or (not-empty (into [] (comp (filter #(and (entity/built? %) (not (:found-only? (defs/thing (:def %))))))
                                              (map :pos))
                                     (entity/buildings world)))
                    (into [] (keep :pos) (entity/colonists world)))
        doors   (pathgrid/for-world world)
        good?   (fn [[x y :as cell]]
                  (and (party/open-ground? world cell)
                       (regions/reachable? world from cell)
                       (not (pathgrid/portal? doors x y))
                       (not (trigger/unsafe? world cell))))
        spots   (when (seq ours) (filter good? (near-one-of (seed world :spot) ours)))
        apart?  (fn [cell] (every? #(<= (double elbow-room) (party/distance cell %)) ours))]
    (or (first (filter apart? spots)) (first spots))))

(defn where-to-stay
  "Where visitors who come from `from` go: {:fire id :spot cell}, or a :spot outside; nil if
   there is no place for them."
  [world from]
  (if-let [{:keys [id pos]} (first (rng/pick (seed world :spot) (fires world from)))]
    {:fire id :spot pos}
    (when-let [spot (outside-the-colony world from)]
      {:fire nil :spot spot})))

(defn visit
  "The plan for a visit, or nil when they cannot come to the colony, or in the cold."
  [world]
  (when-not (weather/cold-snap world)
    (when-let [from (first (rng/pick (seed world :in) (party/ways-in world)))]
      (when-let [place (where-to-stay world from)]
        [from (assoc place :errand :visit)]))))
