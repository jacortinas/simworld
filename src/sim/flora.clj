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
   [sim.derived  :as derived]
   [sim.entity   :as entity]
   [sim.fog      :as fog]
   [sim.heat     :as heat]
   [sim.letters  :as letters]
   [sim.light    :as light]
   [sim.log      :as log]
   [sim.plug     :as plug]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]
   [sim.weather  :as weather]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Where it stands
;; ---------------------------------------------------------------------------

(defonce ^:private places (atom nil))   ; of each map {:ids :things :by-cell :climbed :under-no-roof}

(defn- where
  "What depends only on where which plants stand. They never move, and no two share a cell, so
   this only changes when one comes up or goes, or the defs do; it is kept until then. It has
   cells and ids and never a plant itself, for those grow all the time.
     :by-cell        cell -> id
     :climbed        delay of the cells of all that are not :standable?
     :under-no-roof  delay of the ids of all that :blocks-roof?, ascending"
  [world]
  (let [ids    (get-in world [:kinds :tree])
        things (defs/all :thing)
        c      (derived/latest places world)]
    (if (and c (some? ids) (identical? ids (:ids c)) (identical? things (:things c)))
      c
      (let [plants (entity/trees world)
            of     (fn [wanted? what]
                     (comp (filter #(wanted? (things (:def %)))) (map what)))]
        (derived/remember! places world
                {:ids           ids
                 :things        things
                 :by-cell       (into {} (map (juxt :pos :id)) plants)
                 :climbed       (delay (into #{} (of (complement :standable?) :pos) plants))
                 :under-no-roof (delay (into [] (of :blocks-roof? :id) plants))})))))

(defn plant-at
  "The plant on `cell`, or nil."
  [world cell]
  (some->> ((:by-cell (where world)) cell) (entity/entity world)))

(defn climbed-cells
  "The cells with a plant that has to be climbed over: nothing can be put down there."
  [world]
  @(:climbed (where world)))

(defn blocking-roofs
  "Cell -> the plant on it, as it is now, that has to go before the cell can be roofed."
  [world]
  (into {} (map (fn [id] (let [plant (entity/entity world id)] [(:pos plant) plant])))
        @(:under-no-roof (where world))))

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
  "What a bush or a crop looks like: 0 young, 1 bigger but bare, 2 ripe."
  ^long [plant]
  (cond (ripe? plant) 2
        (< (double (:growth plant 1.0)) (double (:regrows-from (defs/thing (:def plant)) 0.3))) 0
        :else 1))

(defn crop?
  "Is `plant` of a kind that is sown?"
  [plant]
  (some? (:sow-work (defs/thing (:def plant)))))

(defn order
  "The order that is for `plant`: :harvest for a crop, or a bush, which stands there
   afterwards and grows again; :chop for what is felled."
  [plant]
  (if (or (crop? plant) (:regrows-from (defs/thing (:def plant)))) :harvest :chop))

(def ^:const ^:private wakes 0.25)   ; plants rest from a little after 19:00 until 06:00
(def ^:const ^:private rests 0.8)

(defn- cave?
  "Does `plant` grow in the dark, and nowhere else?"
  [plant]
  (some? (:cave (defs/thing (:def plant)))))

(defn- no-nights?
  "Does a plant of def `d` grow at every hour, for want of any daylight?"
  [d]
  (boolean (or (:cave d) (:needs-dark? d))))

(defn takes?
  "Would a plant of def `id` grow on `terrain`: on the :bed it wants, or else in soil that is rich
   enough? Ground that is a :bed bears nothing but what wants it."
  [id terrain]
  (let [{:keys [bed fertility-min]} (defs/thing id)]
    (and (= bed (:bed (tile/terrain-info terrain)))
         (or (some? bed) (>= (tile/fertility terrain) (double (or fertility-min 0.0)))))))

(defn light-at-odds
  "What is wrong with the light at `cell` for a plant of def `id`, or nil: it is :dark there, under a
   roof; or, for one that grows in the dark, there is no :roof, or too much :light. The torch in
   somebody's hand does not count, or whoever comes to sow would spoil the cell by coming."
  [world id [x y :as cell]]
  (let [{:keys [cave needs-dark?]} (defs/thing id)
        roofed? (roof/roofed? world x y)]
    (cond (not (or cave needs-dark?)) (when roofed? :dark)
          (not roofed?)               :roof
          (and needs-dark? (<= (double light/dark-below) (light/standing-glow world cell))) :light)))

(defn warmth-for
  "The degrees that a plant of def `id` has at `cell`: those of the weather, or of the cell itself for
   one that grows in the dark."
  ^double [world id cell]
  (if (:needs-dark? (defs/thing id)) (heat/degrees world cell) (weather/degrees world)))

(defn days-to-grow
  "How many days a plant of def `id` takes from nothing to full grown in `terrain`, the
   nights included, for all that know any."
  ^double [id terrain]
  (let [{:keys [grow-days fertility-sensitivity] :as d :or {fertility-sensitivity 1.0}} (defs/thing id)
        s (double fertility-sensitivity)]
    (/ (double grow-days)
       (+ (* s (tile/fertility terrain)) (- 1.0 s))
       (if (no-nights? d) 1.0 (- (double rests) (double wakes))))))

(defn grown
  "The plant's :growth after one more rare tick of growing in `terrain`, at `warmth` times
   its full speed."
  (^double [plant terrain] (grown plant terrain 1.0))
  (^double [plant terrain warmth]
   (min 1.0 (+ (double (:growth plant 1.0))
               (/ (double warmth)
                  (* (days-to-grow (:def plant) terrain)
                     (if (no-nights? (defs/thing (:def plant))) 1.0 (- (double rests) (double wakes)))
                     rare-ticks-a-day))))))

(defn held-up
  "What keeps `plant` from growing, whatever the hour: what is wrong with the light (`light-at-odds`),
   :cold, or nil. No weather gets into the caves where the wild ones grow."
  [world {:keys [def pos] :as plant}]
  (when-not (mature? plant)
    (or (light-at-odds world def pos)
        (when (and (not (cave? plant)) (zero? (weather/growth-at (warmth-for world def pos)))) :cold))))

(defn grow-system
  "Rare-band system: the plants among the entities `due` grow, as far as they have the light they
   want and it is warm enough: by day under the open sky, or at any hour in the dark."
  [world due]
  (let [warmth (weather/growth-factor world)
        day?   (<= (double wakes) (calendar/day-fraction world) (double rests))]
    (reduce (fn [w {:keys [id def] [x y :as cell] :pos :as plant}]
              (if (or (not= :tree (:kind plant)) (mature? plant))
                w
                (let [d     (defs/thing def)
                      speed (cond (and (not (no-nights? d)) (or (not day?) (zero? warmth))) 0.0
                                  (light-at-odds w def cell)                                0.0
                                  (:cave d)                                                 1.0
                                  (:needs-dark? d) (weather/growth-at (heat/degrees w cell))
                                  :else                                                     warmth)]
                  (if (pos? (double speed))
                    (entity/update-entity w id assoc :growth (grown plant (tile/tile-at (:grid w) x y) speed))
                    w))))
            world
            due)))

(defn- dies-below
  "The temperature that kills `plant`, or nil: each has its own within the def's
   :frost-kills."
  [plant]
  (when-let [[lowest highest] (:frost-kills (defs/thing (:def plant)))]
    (let [[roll _] (rng/next-double (rng/derive-seed (:id plant) 6200))]
      (+ (double lowest) (* (double roll) (- (double highest) (double lowest)))))))

(defn frost-system
  "Rare-band system: the crops among the entities `due` that it has become too cold for die.
   The first of them in a cold snap is told of in a letter."
  [world due]
  (if-let [snap (weather/cold-snap world)]
    (let [degrees (weather/degrees world)
          dead    (filterv #(some-> (dies-below %) double (> degrees)) due)]
      (if (empty? dead)
        world
        (cond-> (reduce (fn [w {:keys [id def pos]}]
                          (-> (entity/remove-entity w id)
                              (log/append {:type :flora/frozen :plant id :def def :at pos})))
                        world dead)
          (not (:crops-told? snap))
          (-> (update :active-incidents
                      (fn [all] (mapv #(if (= snap %) (assoc % :crops-told? true) %) all)))
              (letters/post {:def :crops-frozen})))))
    world))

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

(defn- come-up
  "`world` after so many `hours` in which a few cells, picked at random, each got the chance to bring forth
   a wild plant. Not under a roof, not where something stands or lies already, the painted
   grass included, and not where nobody has seen the land yet."
  [{:keys [grid clock] :or {clock 0} :as world} hours]
  (let [{:keys [width height tiles]} grid
        kinds   (wild-plants)
        share   (fn [id] (double (get-in (defs/thing id) [:wild :share])))
        belong  (reduce-kv (fn [^double sum t n] (+ sum (* (double n) (soil t)))) 0.0 (frequencies tiles))
        taken   (-> (into #{} (map :pos) (entity/trees world))
                    (into (keep :pos) (entity/items world))
                    (into (mapcat entity/footprint) (entity/buildings world)))
        tries   (* (long hours)
                   (long (Math/ceil (/ (double (* (long width) (long height)))
                                       (* 24.0 (double (defs/rule :regrow-days)))))))]
    (first
     (reduce (fn [[w taken cells :as acc] n]
               (let [[x s]    (rng/next-int (rng/for-map world clock n 6100) width)
                     [y s]    (rng/next-int s height)
                     [roll s] (rng/next-double s)
                     [bare _] (rng/next-double s)
                     terrain  (tile/tile-at grid x y)
                     cell     [x y]
                     crowd    (fn [id] (/ (count (cells id)) (max 1.0 (* (share id) belong))))
                     full?    (fn [id] (>= (within (cells id) cell local) (* (share id) (room-around grid cell))))
                     near?    (fn [id]
                                (when-let [r (get-in (defs/thing id) [:wild :cluster-radius])]
                                  (pos? (within (cells id) cell r))))
                     id       (when-not (or (taken cell)
                                            (< (double bare) (soil terrain))   ; grass has the cell
                                            (roof/roofed? w x y)
                                            (fog/fogged? grid x y))
                                (wild-plant kinds terrain crowd near? roll))]
                 (if (or (nil? id) (full? id))
                   acc
                   [(entity/add-entity w (entity/make-flora id cell sprout-growth))
                    (conj taken cell)
                    (update cells id (fnil conj []) cell)])))
             [world taken (update-vals (group-by :def (entity/trees world)) #(mapv :pos %))]
             (range tries)))))

(defn refill-system
  "Normal band, once an hour: see `come-up`."
  [{:keys [clock] :or {clock 0} :as world} _due]
  (if (zero? (mod (long clock) (long calendar/ticks-per-hour)))
    (come-up world 1)
    world))

;; ---------------------------------------------------------------------------
;; A map that nobody was on for a while
;; ---------------------------------------------------------------------------

(defn- grown-by
  "`world` with its plants as they are after so many `ticks` more, of which it was too cold for those under
   the open sky in all but `mild`."
  [world ticks mild]
  (let [rare (double (:rare schedule/bands))
        lit  (- (double rests) (double wakes))]
    (reduce (fn [w {:keys [id def] [x y :as cell] :pos :as plant}]
              (let [d     (defs/thing def)
                    turns (cond (mature? plant)              0.0
                                (light-at-odds w def cell)   0.0
                                (:cave d)                    (/ (double ticks) rare)
                                (:needs-dark? d)             (* (weather/growth-at (heat/degrees w cell)) (/ (double ticks) rare))
                                :else                        (* lit (/ (double mild) rare)))]
                (if (pos? (double turns))
                  (entity/update-entity w id assoc :growth (grown plant (tile/tile-at (:grid w) x y) turns))
                  w)))
            world
            (entity/trees world))))

(defn- frozen-by
  "`world` without the crops that such a cold `snap` kills. Nobody was there to be told."
  [world {:keys [def hard]}]
  (let [worst (weather/worst (* (double (:warmer (defs/incident def) 0.0)) (double (or hard 1.0))))]
    (reduce entity/remove-entity world
            (for [plant (entity/trees world) :let [least (dies-below plant)] :when (and least (< worst (double least)))]
              (:id plant)))))

(defn- caught-up
  "What has grown in `missed` ticks, and what has come up: in up to twenty steps, so that what came up
   first is the tallest. After twice the time that it takes the land to fill up, it is full."
  [world missed]
  (let [day    (long calendar/ticks-per-day)
        clock  (long (:clock world 0))
        missed (min (long missed) (* 2 day (long (defs/rule :regrow-days))))
        since  (- clock missed)
        snap   (some #(when (= :cold-snap (:def %)) %) (:active-incidents world))
        cold   (if snap (max 0 (- (min clock (long (:until snap))) (max since (long (:since snap 0))))) 0)
        at-once (max day (quot missed 20))]
    (loop [w (cond-> world (pos? (long cold)) (frozen-by snap)), from (+ since (long cold))]
      (if (>= from clock)
        (assoc (grown-by w cold 0) :clock clock)
        (let [to (min clock (+ from at-once))]
          (recur (-> (grown-by w (- to from) (- to from))
                     (assoc :clock to)
                     (come-up (quot (- to from) (long calendar/ticks-per-hour))))
                 to))))))

;; Before the cold snap that was is forgotten, and before it is as warm as outside again.
(plug/add! :catch-up {:id :plants :order 10 :run caught-up})
