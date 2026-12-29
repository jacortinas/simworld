(ns sim.traffic
  "Where our people walk, for whoever wants to know: the player, who can look at it
   (sim.render.layers.traffic), and whatever has to put something on the map that ought to be
   found, or ought not to be too near.

   STATE, plain and saved: (:traffic world),
     {:since tick, :work {:today [n ...] :past [n ...]}, :strolls {:today ... :past ...}}
   with one whole number for each cell of the map. Strolls are counted apart: they are half of
   all steps, and lead nowhere. So who asks where the WAYS are wants :work, and who asks where
   PEOPLE are wants both. Strangers do not count.
   :today are the steps begun on a cell since its row was last folded, and :past those of the
   days before, in sixteenths of a step, of which half is left after :traffic-half-life days.
   Row y is folded at tick y of each day, so that no tick has the whole map to do.

   QUESTIONS are pure functions of the world:
     steps, visits       how busy a cell is, and what is round it
     heat                the same for the whole map
     far                 how long it is on foot from where we live and work to every cell
     spots               the cells so and so far from us, and so and so busy
     crossings, ways     the busiest cells, and the busiest of those far from any dwelling
   What takes some work is kept for as long as the world is the same, never for a time: a rule
   that read an older map because an overlay had asked a moment before would make two games out
   of one.

   A system does not call this one. The storyteller asks the point :place for somewhere good
   to put a present. For a danger there is `out-of-reach`, which nobody asks yet as there is no
   combat: whoever brings it plugs that in at :place too, :for :danger.

   ONE THING MUST NOT ask: worn trails (sim.trails), which are only to look at and stay as they
   are.

   OURS, not RimWorld's, where cargo comes down anywhere."
  (:require
   [sim.calendar :as calendar]
   [sim.defs     :as defs]
   [sim.derived  :as derived]
   [sim.distance :as distance]
   [sim.entity   :as entity]
   [sim.job      :as job]
   [sim.pathgrid :as pathgrid]
   [sim.plug     :as plug]
   [sim.regions  :as regions]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private parts "What a step counts for in :past." 16)
(def ^:const near "Cells within which somebody who walks by sees what lies there." 8)

;; ---------------------------------------------------------------------------
;; Counting
;; ---------------------------------------------------------------------------

(defn- kept
  "The share of what was counted that still counts `days` later."
  ^double [days]
  (Math/pow 0.5 (/ (double days) (double (defs/rule :traffic-half-life)))))

(defn- counts
  "What `world` has counted so far, or, for a map that is new to us, nothing."
  [{:keys [traffic grid clock] :or {clock 0}}]
  (let [cells (* (long (:width grid)) (long (:height grid)))]
    (if (= cells (count (:today (:work traffic))))
      traffic
      (let [none (vec (repeat cells 0))
            none {:today none :past none}]
        {:since clock :work none :strolls none}))))

(defn- fold-row
  "`steps`, of one kind, with what row `y` had today put to what it had before."
  [steps ^long y ^long width]
  (let [keep (kept 1)]
    (loop [i (* y width), {:keys [today past] :as steps} steps]
      (if (= i (* (inc y) width))
        steps
        (let [n (long (nth today i))
              p (long (nth past i))]
          (recur (inc i)
                 (if (and (zero? n) (zero? p))
                   steps
                   ;; rounded down, or the last little bit would stay for ever
                   (assoc steps
                          :today (assoc today i 0)
                          :past  (assoc past i (long (+ (* keep p) (* (long parts) n))))))))))))

(defn count-steps
  "Those of `walkers` that are ours are counted on the cell they step on, and the row whose turn
   it is is folded."
  [world walkers]
  (let [{:keys [width height]} (:grid world)
        width (long width)
        row   (rem (long (:clock world 0)) (long calendar/ticks-per-day))
        tread (fn [traffic {:keys [pos job]}]
                (let [[x y] pos]
                  (update-in traffic [(if (job/stroll? job) :strolls :work) :today (tile/idx width x y)] inc)))
        traffic (reduce tread (counts world) (filter entity/ours? walkers))]
    (assoc world :traffic
           (if (< row (long height))
             (-> traffic (update :work fold-row row width) (update :strolls fold-row row width))
             traffic))))

(defn- nobody-walked
  "`world` with its steps as they count after `missed` ticks without any: every row is folded once a day,
   until there is nothing left in it."
  [{:keys [grid traffic] :as world} missed]
  (if-not (identical? traffic (counts world))      ; nobody has walked here yet
    world
    (let [{:keys [width height]} grid
          day   (long calendar/ticks-per-day)
          clock (long (:clock world 0))
          turns (fn [y] (- (Math/floorDiv (- clock (long y)) day) (Math/floorDiv (- clock (long missed) (long y)) day)))
          fold  (fn [steps y]
                  (loop [n (long (turns y)), steps steps]
                    (let [after (if (pos? n) (fold-row steps y width) steps)]
                      (if (identical? after steps) steps (recur (dec n) after)))))]
      (update world :traffic #(reduce (fn [t kind] (update t kind (fn [steps] (reduce fold steps (range height))))) % [:work :strolls])))))

(plug/add! :catch-up {:id :traffic :run nobody-walked})

;; ---------------------------------------------------------------------------
;; How busy
;; ---------------------------------------------------------------------------

(defn- a-day
  "What to multiply the steps in :today by to get steps a day. As long as there is no whole day
   to go by they stay what they are: the steps so far."
  ^double [{:keys [clock traffic] :or {clock 0}}]
  (let [age (/ (double (- (long clock) (long (:since traffic 0)))) (double calendar/ticks-per-day))]
    (/ (- 1.0 (kept 1)) (- 1.0 (kept (max 1.0 age))))))

(defn- fading
  "What a sixteenth in :past of row `y` is worth beside a step in :today."
  ^double [clock y]
  (/ (kept (/ (double (mod (- (long clock) (long y)) (long calendar/ticks-per-day)))
              (double calendar/ticks-per-day)))
     (double parts)))

(defn steps
  "Steps a day on `cell` lately: all, or only those of `kind`, :work or :strolls."
  (^double [world cell]
   (+ (double (steps world cell :work)) (double (steps world cell :strolls))))
  (^double [{:keys [grid clock traffic] :or {clock 0} :as world} [x y] kind]
   (let [{:keys [today past]} (get traffic kind)
         i (tile/idx (:width grid) x y)]
     (if (and today (tile/in-bounds? (:width grid) (:height grid) x y))
       (* (a-day world)
          (+ (double (nth today i)) (* (fading clock y) (double (nth past i)))))
       0.0))))

(defonce ^:private memos (atom nil))     ; of each map {what {:made-from [object ...] :value}}

(defn- remember
  "(make), or what it gave the last time for `what` on the map of `world` if that was made from the same
   objects."
  [world what made-from make]
  (let [m (get (derived/latest memos world) what)]
    (if (and m (every? true? (map identical? made-from (:made-from m))))
      (:value m)
      (let [value (make)]
        (derived/remember! memos world (assoc (derived/latest memos world) what {:made-from made-from :value value}))
        value))))

(defn- all-steps
  "Steps a day of `kind` on every cell, in tile order."
  ^doubles [{:keys [grid clock traffic] :or {clock 0} :as world} kind]
  (let [width (long (:width grid))
        out   (double-array (* width (long (:height grid))))
        times (a-day world)
        fades (double-array (map #(* times (fading clock %)) (range (:height grid))))
        {:keys [today past]} (get traffic kind)]
    (reduce-kv (fn [_ i n] (when (pos? (long n)) (aset out (int i) (* times (long n)))) nil) nil today)
    (reduce-kv (fn [_ i p]
                 (when (pos? (long p))
                   (let [i (long i)]
                     (aset out i (+ (aget out i) (* (long p) (aget fades (quot i width)))))))
                 nil)
               nil past)
    out))

(defn- summed
  "The sums of `values`, [0 0] to [x y] of a map this wide, with a row and a column of zeros in
   front: with four looks at them one has the sum over any rectangle."
  ^doubles [^doubles values ^long width]
  (let [height (quot (alength values) width)
        across (inc width)
        sums   (double-array (* across (inc height)))]
    (dotimes [y height]
      (loop [x 0, row 0.0]
        (when (< x width)
          (let [row (+ row (aget values (+ x (* y width))))]
            (aset sums (+ x 1 (* (inc y) across)) (+ row (aget sums (+ x 1 (* y across)))))
            (recur (inc x) row)))))
    sums))

(defn heat
  "How busy the whole map is, {:width :all :work :sums}: steps a day on every cell, in tile
   order, all and at work only; and what `around` asks for the visits."
  [{:keys [grid clock traffic] :as world}]
  (let [width (:width grid)]
    (remember world :heat [traffic clock width]
              (fn []
                (let [work (all-steps world :work)
                      all  (all-steps world :strolls)]
                  (dotimes [i (alength all)] (aset all i (+ (aget all i) (aget work i))))
                  {:width width :all all :work work :sums (summed all width)})))))

(defn- around
  "The visits of cell `i`, from the sums in a `heat`."
  ^double [^doubles sums ^long width ^long i]
  (let [across (inc width)
        height (dec (quot (alength sums) across))
        x      (rem i width)
        y      (quot i width)
        left   (max 0 (- x (long near)))
        top    (* across (max 0 (- y (long near))))
        right  (min width (+ x (long near) 1))
        bottom (* across (min height (+ y (long near) 1)))]
    ;; what is taken away is not quite what was put in
    (max 0.0 (+ (- (aget sums (+ right bottom)) (aget sums (+ left bottom)) (aget sums (+ right top)))
                (aget sums (+ left top))))))

(defn visits
  "Steps a day within `near` cells of `cell`, over a square. Under one, nobody comes there; from
   :traffic-busy on somebody does every day."
  ^double [world [x y]]
  (let [{:keys [width sums]} (heat world)]
    (around sums width (tile/idx width x y))))

;; ---------------------------------------------------------------------------
;; How far
;; ---------------------------------------------------------------------------

(defn- cell-of [^long i ^long width] [(rem i width) (quot i width)])

(defn- beds [world]
  (into [] (comp (filter #(and (= :bed (:def %)) (entity/built? %))) (map :pos)) (entity/buildings world)))

(defn- one-of-each
  "Of `cells` one for each part of the map that one can walk about in without leaving it."
  [world cells]
  (reduce (fn [out cell] (if (some #(regions/reachable? world % cell) out) out (conj out cell))) [] cells))

(defn haunts
  "The cells where our people are, where they sleep, and those in busy places that somebody steps
   on every day; as far as any of them can get there now. It has to be the very cells they step
   on: the visits are counted in a square, and that reaches through walls and mountains."
  [world]
  (let [{:keys [width all sums]} (heat world)
        width (long width)
        busy  (double (defs/rule :traffic-busy))
        ^doubles  all   all
        ^booleans stand (:stand (pathgrid/for-walking world))
        people (into [] (keep :pos) (entity/colonists world))
        ways-in (one-of-each world people)]
    (-> people
        (into (beds world))
        (into (comp (filter (fn [i] (and (<= 1.0 (aget all (int i))) (aget stand (int i)) (<= busy (around sums width i)))))
                    (map #(cell-of % width)))
              (range (alength stand)))
        (->> (filterv (fn [cell] (some #(regions/reachable? world % cell) ways-in)))))))

(defn far
  "Ticks on foot from the nearest of our `haunts` to every cell, in tile order; infinite where
   nobody can get to."
  ^doubles [world]
  (remember world :far [(:traffic world) (:clock world) (pathgrid/for-walking world) (:entities world)]
            #(distance/from world (haunts world))))

;; ---------------------------------------------------------------------------
;; Places
;; ---------------------------------------------------------------------------

(defn spots
  "The cells that somebody can stand on and ours can walk to, in tile order, with
     :walk    [least most] ticks on foot from our haunts, and
     :visits  [least most] steps a day near them.
   Either of the two numbers may be nil, and either of the ranges missing."
  [world {:keys [walk visits]}]
  (let [{:keys [width sums]} (heat world)
        width  (long width)
        ticks  (far world)
        ^booleans stand (:stand (pathgrid/for-walking world))
        within (fn [[least most]]
                 (let [least (double (or least 0.0)) most (double (or most Double/MAX_VALUE))]
                   (fn [^double n] (<= least n most))))
        near-enough? (within walk)
        busy-enough? (within visits)]
    (into []
          (comp (filter (fn [i]
                          (let [i (int i)]
                            (and (aget stand i)
                                 (near-enough? (aget ticks i))
                                 (busy-enough? (around sums width i))))))
                (map #(cell-of % width)))
          (range (alength ticks)))))

(defn within-sight
  "Where something that is meant for us is found within the day: `spots` that people go by, and
   not only on the other side of a wall or a ridge."
  [world]
  (spots world {:visits [(defs/rule :traffic-busy) nil]
                :walk   [nil (defs/rule :traffic-aside)]}))

(defn out-of-reach
  "Where a danger can begin that leaves us time: `spots` that are `least` ticks or more on foot
   from anywhere we live, work or are. At the usual speed 600 are 20 seconds."
  [world least]
  (spots world {:walk [least nil]}))

(defn crossings
  "The `n` cells that people cross most at work, busiest first, [{:cell :steps} ...]. Only cells
   that `ok?` says yes to, and no two within `apart` cells of each other, or they would all be
   in the same doorway."
  [world n apart ok?]
  (let [{:keys [width work]} (heat world)
        ^doubles work work
        apart (long apart)
        close? (fn [[ax ay] {[bx by] :cell}]
                 (<= (max (abs (- (long ax) (long bx))) (abs (- (long ay) (long by)))) apart))]
    (reduce (fn [out i]
              (let [cell (cell-of i width)]
                (cond
                  (= n (count out))                             (reduced out)
                  (or (some #(close? cell %) out) (not (ok? cell))) out
                  :else (conj out {:cell cell :steps (aget work (int i))}))))
            []
            (sort-by (fn [i] [(- (aget work (int i))) i])
                     (filter #(<= 1.0 (aget work (int %))) (range (alength work)))))))

(defn- dwellings
  "Where our people spend their time and do not only pass: the beds, and the ground they stroll
   on."
  [world]
  (let [{:keys [width work all]} (heat world)
        ^doubles work work
        ^doubles all  all]
    (into (beds world)
          (comp (filter #(< 0.5 (- (aget all (int %)) (aget work (int %))))) (map #(cell-of % width)))
          (range (alength all)))))

(defn ways
  "The `n` busiest `crossings` that lie `least` ticks or more on foot from any dwelling: on the
   way to the wood, the mine or the field, and not in front of the house."
  [world n least ok?]
  (let [ticks (distance/from world (dwellings world))
        width (long (:width (:grid world)))]
    (crossings world n near
               (fn [[x y :as cell]]
                 (and (<= (double least) (aget ticks (tile/idx width x y)) Double/MAX_VALUE) (ok? cell))))))

;; ---------------------------------------------------------------------------

(defs/add-content! "defs/traffic.edn")

(plug/add! :state {:id :traffic :fresh (constantly {})})
(plug/add! :step {:id :traffic :run count-steps})
(plug/add! :place {:id :traffic :for :present :cells within-sight})
