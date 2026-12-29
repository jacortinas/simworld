(ns sim.fire
  "Fire. It is as large as what it burns, the air round it and the wet let it be, and it gives
   back warmth (sim.heat). That is all there is to it: a burning room gets so hot that what
   stands in it lights by itself, an open door cools it, and in a hard frost a spark dies.

   `grown` is the rule. Everything else is what follows from it, at each look at a fire: it harms
   something on its cell (sim.damage), and from size 1 on throws a spark, to a cell beside it or
   two cells off, never further. Walls that burn down take their roof along by the rules there are
   for that. What burns, and how well, is content (sim.elements, :reacts).

   The numbers are RimWorld's, from 10 degrees up and in still, dry air. OURS:
     - cold holds a fire down, and kills it. There only rain does, and a little
     - wet does, however it got there
     - a cell is a hot or cool place of its own, there a whole room is one. So walls light by heat
       too, or a wooden hut would be safe
     - sparks go with the wind
   A great fire brings rain, as there.
     - grass is no thing here but part of the ground, on some cells of it, chosen by their place,
       and none under a roof or a building. Where it burnt the ground is black, and cannot burn
       until it is green again

   Two plain, saved values: (:fires world), {cell size}, and (:burnt world), {cell tick}."
  (:require
   [sim.calendar :as calendar]
   [sim.damage   :as damage]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.elements :as elements]
   [sim.entity   :as entity]
   [sim.field    :as field]
   [sim.flora    :as flora]
   [sim.heat     :as heat]
   [sim.light    :as light]
   [sim.plug     :as plug]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.rooms    :as rooms]
   [sim.schedule :as schedule]
   [sim.tile     :as tile]
   [sim.weather  :as weather]
   [sim.wet      :as wet]))

(set! *warn-on-reflection* true)

(def ^:const every "Ticks from one look at a fire to the next." 75)

(def ^:const smallest 0.1)
(def ^:const largest 1.75)

;; ---------------------------------------------------------------------------
;; The rule
;; ---------------------------------------------------------------------------

(defn- fares
  "How well fire does in air of so many `degrees`: 1 from 10 up, nothing at freezing, and the
   colder it is below that, the faster it dies."
  ^double [^double degrees]
  (min 1.0 (/ degrees 10.0)))

(defn grown
  "How large a fire is at the next look: by how well what is there `catches`, how warm the air
   beside it is, and how `wet` it is, 0 to 1. 0 is out."
  ^double [size catches degrees wet]
  (let [size (-> (double size)
                 (+ (* 0.0825 (double catches) (fares degrees)))
                 (- (* 0.3 (double wet))))]
    (if (or (zero? (double catches)) (< size (double smallest)))
      0.0
      (min size (double largest)))))

(defn spark-catches
  "The chance that a spark lights what `catches` so well."
  ^double [catches degrees wet]
  (* (double catches)
     (- 1.0 (double wet))
     (max 0.0 (/ (+ 1.0 (fares degrees)) 2.0))))

(def ^:const ^:private lights-at "The heat that lights things by itself, where they do not say." 240)

(defn heat-lights
  "The chance, at one look, that air of so many `degrees` lights what `reacts` so."
  ^double [reacts degrees]
  (let [over (- (double degrees) (double (:lights-at reacts lights-at)))]
    (if (pos? over)
      (* 0.063 (double (:catches reacts 0)) (min 1.0 (/ over 760.0)))
      0.0)))

;; ---------------------------------------------------------------------------
;; What there is to burn
;; ---------------------------------------------------------------------------

(defn- seed
  "For what happens on `cell` at this tick; another one for each `salt`."
  ^long [world [x y] salt]
  (rng/derive-seed (:rng-seed world 0) (:clock world 0) x y (hash salt)))

(defn- roll
  "A seeded number in [0,1)."
  ^double [world cell salt]
  (double (first (rng/next-double (seed world cell salt)))))

(defonce ^:private by-cell (atom nil))

(defn- buildings-on
  "The finished buildings on a cell."
  [world [x y]]
  (let [width    (:width (:grid world))
        standing (derived/standing world :building)
        ids      (derived/kept by-cell [standing]
                               (fn [_]
                                 (let [ids (volatile! {})]
                                   (derived/each-standing standing nil
                                                          (fn [i b] (vswap! ids update i (fnil conj []) (:id b))))
                                   @ids)))]
    (into [] (comp (keep #(entity/entity world %)) (filter entity/built?))
          (get ids (tile/idx width x y)))))

(defn blackness
  "How black the ground of `cell` still is from a fire, 1 to 0."
  ^double [world cell]
  (if-let [tick (get (:burnt world) cell)]
    (let [days (/ (- (long (:clock world 0)) (long tick)) (double calendar/ticks-per-day))]
      (max 0.0 (- 1.0 (/ days (double (defs/rule :burnt-days))))))
    0.0))

(defn- grass
  "How the ground of `cell` burns, or nil if there is nothing on it that does."
  [world [x y :as cell] buildings]
  (when-let [{:keys [covers] :as reacts} (:reacts (defs/terrain (tile/tile-at (:grid world) x y)))]
    (when (and (< (roll (dissoc world :clock) cell :grass) (double (or covers 1)))
               (empty? buildings)
               (zero? (blackness world cell))
               (not (roof/roofed? world x y)))
      reacts)))

(defn fuel
  "What there is to burn on `cell`: [[thing how-it-reacts] ...], without a thing for the ground.
   People are no part of it (sim.burning)."
  [world cell]
  (let [buildings (buildings-on world cell)
        ground    (grass world cell buildings)]
    (cond-> (into []
                  (comp (filter damage/holds-out)
                        (map (juxt identity elements/reacts))
                        (filter #(pos? (double (:catches (second %) 0)))))
                  (concat buildings (some-> (flora/plant-at world cell) list) (entity/items-at world cell)))
      ground (conj [nil ground]))))

(defn- catches
  "How well the best of `fuel` burns."
  ^double [fuel]
  (transduce (map #(double (:catches (second %)))) max 0.0 fuel))

(defn burns?
  "Is there anything on `cell` that would burn?"
  [world cell]
  (boolean (seq (fuel world cell))))

;; ---------------------------------------------------------------------------
;; A look at a fire
;; ---------------------------------------------------------------------------

(defn size
  "How large the fire on `cell` is; 0 for none."
  ^double [world cell]
  (get (:fires world) cell 0.0))

(defn- with-size [world cell size]
  (if (<= smallest (double size))
    (assoc-in world [:fires cell] size)
    (update world :fires dissoc cell)))

(defn- strike
  "A spark, or a flame so large, on `cell`: it lights what is there, or not, one chance a tick. One
   of less than nothing is a blow that beats a fire down."
  [world cell size]
  (let [now (get (:fires world) cell)]
    (cond
      (neg? (double size))
      (cond-> world now (with-size cell (+ (double now) (double size))))

      now
      (with-size world cell (max (double now) (double size)))

      (< (roll world cell :catches)
         (spark-catches (catches (fuel world cell)) (heat/degrees world cell) (wet/share world cell)))
      (with-size world cell size)

      :else world)))

(defn- beside
  "The cells of the map round about `cell`, eight at most."
  [world [x y]]
  (tile/neighbors-8 (:grid world) x y))

(def ^:private near (vec (for [dy [-1 0 1] dx [-1 0 1] :when (not= 0 dx dy)] [dx dy])))
(def ^:private far (vec (for [dy (range -2 3) dx (range -2 3) :when (<= 4 (+ (* dx dx) (* dy dy)) 5)] [dx dy])))

(defn- downwind
  "How likely a spark goes [dx dy], against 1 in still air."
  ^double [[wx wy] [dx dy]]
  (let [dx (double dx) dy (double dy)]
    (max 0.1 (+ 1.0 (* 0.3 (/ (+ (* dx (double wx)) (* dy (double wy)))
                              (Math/sqrt (+ (* dx dx) (* dy dy)))))))))

(defn- throw-spark
  "A spark from the fire on `cell` flies to a cell beside it, or one time in five two cells off,
   if nothing is in the way. `n` tells the sparks of one look apart."
  [world [x y :as cell] n]
  (let [{:keys [width height]} (:grid world)
        near?       (< (roll world cell [:near n]) 0.8)
        [[dx dy] _] (rng/pick-weighted (seed world cell [:way n])
                                       (if near? near far)
                                       #(downwind (weather/wind world) %))
        [tx ty :as to] [(+ (long x) (long dx)) (+ (long y) (long dy))]]
    (if (and (tile/in-bounds? width height tx ty)
             (or near? (light/sees? world cell to)))
      (strike world to smallest)
      world)))

(defn- sparks
  "How many sparks a fire of `size` throws from one look to the next, on average."
  ^double [^double size]
  (if (< 1.0 size) (/ (double every) (max 37.5 (- (double every) (* 20.0 (- size 1.0))))) 0.0))

(defn harm
  "What a fire of `size` does at one look to what it burns, in points of damage."
  ^double [size]
  (* 150.0 (min 0.05 (+ 0.0125 (* 0.0036 (double size))))))

(defn- consume
  "The fire on `cell` harms one of the things that feed it."
  [world cell fuel size]
  (let [harm                    (harm size)
        [thing {:keys [holds-out]}] (nth fuel (long (* (count fuel) (roll world cell :which))))]
    (cond
      thing                                             (damage/harm world (:id thing) harm)
      (< (roll world cell :gone) (/ harm (double holds-out))) (assoc-in world [:burnt cell] (:clock world 0))
      :else                                             world)))

(defn- fed
  "The size of the fire on `cell` at the next look, as things are now."
  ^double [world cell fuel]
  (grown (size world cell) (catches fuel) (heat/beside world cell) (wet/share world cell)))

(defn- look
  "What becomes of the fire on `cell` until the next look, and what it does."
  [world cell]
  (let [fuel (fuel world cell)
        now  (size world cell)
        next (fed world cell fuel)]
    (if (zero? next)
      (with-size world cell 0)
      (reduce #(throw-spark %1 cell %2)
              (consume (with-size world cell next) cell fuel now)
              (range (long (+ (sparks now) (roll world cell :sparks))))))))

;; ---------------------------------------------------------------------------
;; What lights by the heat alone
;; ---------------------------------------------------------------------------

(defonce ^:private least (atom nil))

(defn- least-heat
  "The lowest heat, in thousandths of a degree, that lights anything there is."
  ^long []
  (long (derived/kept least [(defs/content)]
                      (fn [_]
                        (* 1000 (long (transduce (comp (mapcat vals) (keep (comp :lights-at :reacts)))
                                                 min lights-at
                                                 (map (defs/content) [:thing :material :terrain]))))))))

(defn- hottest
  "The highest of cell `i` and the four beside it."
  ^long [^ints cells ^long width ^long i]
  (let [x    (rem i width)
        at   (aget cells i)
        west (if (pos? x) (aget cells (dec i)) at)
        east (if (< (inc x) width) (aget cells (inc i)) at)
        up   (if (<= width i) (aget cells (- i width)) at)
        down (if (< (+ i width) (alength cells)) (aget cells (+ i width)) at)]
    (max at west east up down)))

(defn- smoulder
  "What is on `cell`, where it is so hot, may light."
  [world cell degrees]
  (if (and (zero? (size world cell))
           (< (roll world cell :heat)
              (* (- 1.0 (wet/share world cell))
                 (double (transduce (map #(heat-lights (second %) degrees)) max 0.0 (fuel world cell))))))
    (with-size world cell smallest)
    world))

(defn- hot-row
  "The cells of row `y` that are hot enough to light something, or have such a one beside them:
   [[cell degrees] ...]."
  [{:keys [width] :as now} y]
  (let [cells (field/cells now)
        width (long width)
        from  (* (long y) width)
        least (least-heat)]
    (loop [i from, hot []]
      (if (< i (+ from width))
        (let [most (hottest cells width i)]
          (recur (inc i) (if (< least most) (conj hot [[(- i from) y] (/ most 1000.0)]) hot)))
        hot))))

;; ---------------------------------------------------------------------------
;; Through time
;; ---------------------------------------------------------------------------

(defn- green-again
  "`world` without the burnt cells that are green by now."
  [world]
  (update world :burnt #(reduce-kv (fn [m cell _] (if (zero? (blackness world cell)) (dissoc m cell) m)) % %)))

(defn fire-system
  "Normal band. Every cell has its own turn, once in `every` ticks, so that a great fire costs no
   more in one tick than in another."
  [{:keys [fires burnt heat grid] :as world} _due]
  (let [clock  (long (:clock world 0))
        turn?  (fn [[x y]] (schedule/due? clock every (+ (* 7 (long x)) (long y))))
        rows   (when (field/fits? heat grid)
                 (range (schedule/due-bucket clock every) (:height grid) every))
        hot    (into [] (mapcat #(hot-row heat %)) rows)
        world  (reduce look world (sort (filter turn? (keys fires))))]
    (cond-> (reduce (fn [w [cell degrees]] (smoulder w cell degrees)) world hot)
      (and (seq burnt) (schedule/due? clock calendar/ticks-per-hour 0)) green-again)))

;; ---------------------------------------------------------------------------
;; Who keeps away
;; ---------------------------------------------------------------------------

(def ^:const beside-it "Ticks of a detour that people take rather than pass beside a fire. RimWorld's." 75.0)

(defonce ^:private shunned (atom nil))

(defn- hot-cells
  "The indexes of the cells where the air burns people."
  [heat]
  (let [cells (field/cells heat)
        burns (* 1000 (long (defs/rule :air-burns-from)))]
    (areduce cells i found [] (if (< burns (aget cells i)) (conj found i) found))))

(defn- shun
  "Nobody goes into a fire, or into air that burns them, of their own accord, and they keep a cell
   away where they can."
  [{:keys [fires heat grid] :as world}]
  (derived/kept shunned [fires heat (defs/content)]
                (fn [_]
                  (let [{:keys [width height]} grid
                        hot (when (field/fits? heat grid) (hot-cells heat))]
                    (when (or (seq fires) (seq hot))
                      (let [out (double-array (* (long width) (long height)))]
                        (doseq [fire (keys fires), [x y] (beside world fire)]
                          (aset out (tile/idx width x y) (double beside-it)))
                        (doseq [i (concat hot (map (fn [[x y]] (tile/idx width x y)) (keys fires)))]
                          (aset out (int i) Double/POSITIVE_INFINITY))
                        out))))))

(defonce ^:private alight (atom nil))

(defn- burning-rooms
  "The ids of the closed rooms with a fire in them or in their walls, a set."
  [{:keys [fires] :as world}]
  (let [index (rooms/for-world world)]
    (derived/kept alight [fires index]
                  (fn [_]
                    (into #{}
                          (comp (mapcat #(cons % (beside world %)))
                                (filter (fn [[x y]] (rooms/enclosed? index x y)))
                                (map (fn [[x y]] (rooms/room-at index x y))))
                          (keys fires))))))

(defn burning-room?
  "Is `cell` in a closed room that is on fire? It is warm and dry there, and no place to go to for it."
  [world [x y]]
  (and (seq (:fires world))
       (contains? (burning-rooms world) (rooms/room-at (rooms/for-world world) x y))))

(defn danger
  "How much is on fire, all told."
  ^double [world]
  (transduce (map #(+ 0.5 (double %))) + 0.0 (vals (:fires world))))

(defn- brings-rain
  "How much likelier a fire makes this `kind` of weather: whatever falls, 15 times, once much burns."
  [world kind]
  (if (and (< 90.0 (danger world)) (:falls (defs/entry :weather kind))) 15.0 1.0))

;; ---------------------------------------------------------------------------
;; What it gives, and what it takes
;; ---------------------------------------------------------------------------

(def ^:const ^:private heat-of-one
  "Degrees in a step of sim.heat from a fire of size 1, on its cell. RimWorld gives 160 units a
   look, shared by the room."
  21.3)

(defn- warmth [world]
  (map (fn [[cell size]] {:at cell :degrees (* (double heat-of-one) (double size)) :until 1000})
       (:fires world)))

(def ^:const ^:private together "Cells on a side of the squares whose fires shine as one light." 4)

(defn- one-light
  "The light of `fires`, all that burn in the square [bx by]. It stands on one of them, the nearest
   to the middle, and grows by steps, for a light that has not changed costs nothing."
  [[bx by] fires]
  (let [side (long together)
        off  (fn [[x y]] (+ (abs (- (rem (long x) side) 1.5)) (abs (- (rem (long y) side) 1.5))))
        step (long (* 2.0 (Math/sqrt (transduce (map val) + 0.0 fires))))]
    {:id    (- (+ 1 (long bx) (* 4096 (long by))))
     :pos   (first (sort-by (juxt off identity) (map key fires)))
     :color [1.0 0.44 0.17] :intensity 0.7 :flame? true
     :radius (+ 5 (min 7 step))
     :smoke  (min 3.5 (+ 1.0 (* 0.5 step)))}))

(defonce ^:private shining (atom nil))

(defn- shine
  "There may be hundreds of fires and a screen has room for 128 lights, so they shine by squares."
  [{:keys [fires]}]
  (derived/kept shining [fires]
                (fn [_]
                  (->> (group-by (fn [[[x y] _]] [(quot (long x) (long together)) (quot (long y) (long together))]) fires)
                       (sort-by key)
                       (mapv (fn [[square of-it]] (one-light square of-it)))))))

(defn- at-once
  "What has come down on `cells` can only make a fire there smaller by itself. The heat may light
   what does not burn yet."
  [world cells _amounts]
  (reduce (fn [w cell]
            (let [now (size w cell)]
              (if (zero? now)
                (smoulder w cell (heat/degrees w cell))
                (with-size w cell (min now (fed w cell (fuel w cell)))))))
          world
          cells))

(defn- struck
  "Lightning, or what is like it: flames all round the place. RimWorld's reach and size."
  [world {:keys [at]}]
  (elements/pour world (elements/round world at 1.9) {:flame 0.4}))

(defn- torch-fell
  "One torch in four that somebody drops lights what lies there or beside it. OURS."
  [world {:keys [at]}]
  (if-let [there (when (< (roll world at :torch) 0.25)
                   (first (filter #(burns? world %) (cons at (beside world at)))))]
    (elements/pour world [there] {:flame smallest})
    world))

(defn- note [world cell]
  (cond
    (pos? (size world cell))         "On fire"
    (< 0.5 (blackness world cell))   "Burnt ground"))

;; ---------------------------------------------------------------------------

(defs/add-content! "defs/fire.edn")

(plug/add! :state {:id :fires :fresh (constantly {}) :going-on? #(seq (:fires %))})
(plug/add! :state {:id :burnt :fresh (constantly {})})
(plug/add! :weather-odds {:id :fires :factor brings-rain})
(plug/add! :shun {:id :fires :ticks shun})
(plug/add! :unfit-bed {:id :on-fire :unfit? burning-room?})
(plug/add! :heat {:id :fires :order 30 :gives warmth})
(plug/add! :light {:id :fires :order 30 :lights shine})
(plug/add! :element {:id :flame :order 30
                     :pour (fn [world cells size] (reduce #(strike %1 %2 size) world cells))})
(plug/add! :reaction {:id :fires :order 10 :react at-once})
(plug/add! :event {:id :lightning :on :struck :hear struck})
(plug/add! :event {:id :dropped-torch :on :torch-fell :hear torch-fell})
(plug/add! :tile-note {:id :fire :order 4 :note note})
;; By how warm and how wet it is in this tick.
(plug/add! :tick/normal {:id :fire :order 158 :run fire-system})
