(ns sim.flora
  "Plants: how they grow, and how the land fills itself with them.

   Nothing seeds anything. Every cell of soil has a number of wild plants that belong on it
   (`soil`), and an empty one sooner or later gets one. So a felled wood comes back by
   itself, even when not one tree is left standing: saplings within a week or two, wood to
   build with in a month, the old forest in a month and a half.

   What comes up where is `wild-plant`'s choice. It knows no plant by name: whatever thing
   def says :wild takes part, with its own share, clustering and soil. World generation asks
   it about every cell once, `refill-system` about a few cells every hour. Most of what
   grows is the grass underfoot, which is only painted, so most answers are nil.

   Determinism: every roll derives from (world seed, clock, which cell of the hour)."
  (:require
   [sim.calendar :as calendar]
   [sim.curve    :as curve]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.fog      :as fog]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; What grows wild
;; ---------------------------------------------------------------------------

(def ^:const sprout-growth
  "The :growth of a plant that has just come up."
  0.15)

(defn wild-plants
  "[id def] of everything that grows wild, in a fixed order."
  []
  (vec (for [id (sort (defs/ids :thing))
             :let [d (defs/thing id)]
             :when (:wild d)]
         [id d])))

(defn soil
  "How many wild plants, all kinds together, belong on a cell of `terrain`: 0 to 1."
  ^double [terrain]
  (let [f (tile/fertility terrain)]
    (min 1.0 (* (double (defs/rule :plant-density)) f f))))

(def ^:private scarcity
  "How many there are of a kind, 1 = as many as there should be -> how much likelier it is
   to come up."
  [[0 3] [1 1] [1.5 0.25] [3 0.02]])

(defn- weight
  "How likely a kind of plant is to come up on a cell, all kinds together being 1. `crowd`
   is how many of it there are for each there should be on the map. What a clustering kind
   gains near its own it loses elsewhere, until there are more of it than there should be."
  ^double [{:keys [share cluster-radius cluster-weight]} crowd near?]
  (let [share (double share)
        w     (* share (curve/at scarcity crowd))]
    (if (or (nil? cluster-radius) (>= (double crowd) 1.1))
      w
      (let [r    (double cluster-radius)
            gain (double cluster-weight)
            in   (/ (* share gain) (+ (* share gain) (- 1.0 share)))   ; its share in a cluster
            out  (+ 1.0 (* (- (/ 1.0 (* Math/PI r r)) 1.0) (/ (- in share) (- 1.0 share))))]
        (* w (if near? gain out))))))

(defn wild-plant
  "The id of the wild plant that comes up on an empty cell of `terrain`, or nil. `kinds` is
   (wild-plants); `crowd` and `near?` answer, for an id, how many there are for each there
   should be, and whether one stands within its :cluster-radius; `roll` is 0..1."
  [kinds terrain crowd near? roll]
  (let [room (soil terrain)]
    (when (< (double roll) room)
      (let [fertility (tile/fertility terrain)
            odds      (for [[id d] kinds
                            :when (>= fertility (double (:fertility-min d 0.0)))]
                        [id (weight (:wild d) (crowd id) (near? id))])
            grass     (- 1.0 (double (transduce (map (comp :share :wild second)) + kinds)))
            total     (+ grass (double (transduce (map second) + odds)))]
        (loop [[[id w] & more] odds, left (* total (/ (double roll) room))]
          (when id
            (if (< left (double w)) id (recur more (- left (double w))))))))))

;; ---------------------------------------------------------------------------
;; Growing
;; ---------------------------------------------------------------------------

(def ^:private ^:const rare-ticks-a-day
  (/ (double calendar/ticks-per-day) (double (:rare schedule/bands))))

(defn mature?
  "Is the plant full grown?"
  [plant]
  (>= (double (:growth plant 1.0)) 1.0))

(defn ripeness
  "How far `plant` is past the :growth from which it gives anything, 0..1."
  ^double [plant]
  (let [from (double (:harvest-from (defs/thing (:def plant)) 0.0))]
    (max 0.0 (/ (- (double (:growth plant 1.0)) from) (- 1.0 from)))))

(defn ripe?
  "Would `plant` give anything if it were harvested now?"
  [plant]
  (boolean (and (:yield (defs/thing (:def plant))) (pos? (ripeness plant)))))

(defn stage
  "What a plant that gets picked looks like: 0 young, 1 grown but bare, 2 ripe."
  ^long [plant]
  (cond (ripe? plant) 2
        (< (double (:growth plant 1.0)) (double (:regrows-from (defs/thing (:def plant)) 0.0))) 0
        :else 1))

(defn order
  "The order that harvests `plant`: :harvest for one that stands there afterwards and grows
   again, :chop for one that is felled."
  [plant]
  (if (:regrows-from (defs/thing (:def plant))) :harvest :chop))

(defn grown
  "The plant's :growth after one more rare tick of growing in `terrain`."
  ^double [plant terrain]
  (let [{:keys [grow-days fertility-sensitivity] :or {fertility-sensitivity 1.0}} (defs/thing (:def plant))
        s (double fertility-sensitivity)]
    (min 1.0 (+ (double (:growth plant 1.0))
                (/ (+ (* s (tile/fertility terrain)) (- 1.0 s))
                   (* (double grow-days) rare-ticks-a-day))))))

(defn- growing-hours?
  "Plants rest from a little after 19:00 until 06:00."
  [world]
  (<= 0.25 (calendar/day-fraction world) 0.8))

(defn grow-system
  "Rare-band system: the plants among the entities `due` grow, by day and under the open
   sky."
  [world due]
  (if-not (growing-hours? world)
    world
    (reduce (fn [w {[x y] :pos :as plant}]
              (if (or (not= :tree (:kind plant)) (mature? plant) (roof/roofed? w x y))
                w
                (entity/update-entity w (:id plant) assoc
                                      :growth (grown plant (tile/tile-at (:grid w) x y)))))
            world
            due)))

;; ---------------------------------------------------------------------------
;; Coming back
;; ---------------------------------------------------------------------------

(def ^:const ^:private local
  "Nothing more of a kind comes up where there is enough of it within this many cells."
  20)

(defn- within
  "How many of `cells` lie within `radius` of [x y]."
  ^long [cells [x y] radius]
  (let [x (long x) y (long y) reach (* (double radius) (double radius))]
    (reduce (fn [^long n [cx cy]]
              (let [dx (- (long cx) x) dy (- (long cy) y)]
                (if (<= (+ (* dx dx) (* dy dy)) reach) (inc n) n)))
            0 cells)))

(defn- room-around
  "How many wild plants belong on the land within `local` cells of [x y]."
  ^double [grid [x y]]
  (let [x (long x) y (long y)]
    (reduce (fn [^double sum [cx cy]] (+ sum (soil (tile/tile-at grid cx cy))))
            0.0
            (for [dy (range (- local) (inc local))
                  dx (range (- local) (inc local))
                  :let  [cx (+ x (long dx)) cy (+ y (long dy))]
                  :when (and (<= (+ (* (long dx) (long dx)) (* (long dy) (long dy))) (* local local))
                             (tile/in-bounds? (:width grid) (:height grid) cx cy))]
              [cx cy]))))

(defn refill-system
  "Normal band, once an hour: a few cells picked at random each get the chance to bring forth
   a wild plant. Not under a roof, not where something stands or lies already, the painted
   grass included, and not where nobody has seen the land yet."
  [{:keys [grid clock rng-seed] :or {clock 0 rng-seed 0} :as world} _due]
  (if-not (zero? (mod (long clock) (long calendar/ticks-per-hour)))
    world
    (let [{:keys [width height tiles]} grid
          kinds   (wild-plants)
          share   (fn [id] (double (get-in (defs/thing id) [:wild :share])))
          cells   (update-vals (group-by :def (entity/trees world)) #(mapv :pos %))
          belong  (reduce-kv (fn [^double sum t n] (+ sum (* (double n) (soil t)))) 0.0 (frequencies tiles))
          crowd   (fn [id] (/ (count (cells id)) (max 1.0 (* (share id) belong))))
          full?   (fn [id cell] (>= (within (cells id) cell local) (* (share id) (room-around grid cell))))
          taken   (-> (into #{} (map :pos) (entity/trees world))
                      (into (keep :pos) (entity/items world))
                      (into (mapcat entity/footprint) (entity/buildings world)))
          tries   (Math/ceil (/ (double (* (long width) (long height)))
                                (* 24.0 (double (defs/rule :regrow-days)))))]
      (first
       (reduce (fn [[w taken :as acc] n]
                 (let [[x s]    (rng/next-int (rng/derive-seed rng-seed clock n 6100) width)
                       [y s]    (rng/next-int s height)
                       [roll s] (rng/next-double s)
                       [bare _] (rng/next-double s)
                       terrain  (tile/tile-at grid x y)
                       cell     [x y]
                       near?    (fn [id]
                                  (when-let [r (get-in (defs/thing id) [:wild :cluster-radius])]
                                    (pos? (within (cells id) cell r))))
                       id       (when-not (or (taken cell)
                                              (< (double bare) (soil terrain))   ; grass has the cell
                                              (roof/roofed? w x y)
                                              (fog/fogged? grid x y))
                                  (wild-plant kinds terrain crowd near? roll))]
                   (if (or (nil? id) (full? id cell))
                     acc
                     [(entity/add-entity w (entity/make-flora id cell sprout-growth)) (conj taken cell)])))
               [world taken]
               (range tries))))))
