(ns sim.render.dirt
  "Which marks lie where on a dirty floor. PURE: the dirt itself is sim.dirt's business, and the
   drawing that of sim.render.layers.dirt.

   PRINTS follow the ways people came. A step goes from the middle of one cell to the middle of
   the next, or near it, as every cell has a spot of its own that all steps meet at: so the
   prints of two cells join into one track, and bend with it. More dirt on a way is more
   people, side by side in lanes, each of which comes up slowly.
   The rest says how much there is, whoever brought it: washes of thin mud, scuffs along the
   way most people take, grit and straw, which also blow into the cells round about, and lumps
   where it is thickest.

   A mark hangs on its cell and its number, never on time or chance, so none of them jumps, and
   as the dirt fades they go the way they came."
  (:require
   [sim.defs  :as defs]
   [sim.dirt  :as dirt]
   [sim.rng   :as rng]
   [sim.rooms :as rooms]))

(set! *warn-on-reflection* true)

(def passes "The graphics, from the lowest to the topmost." [:dirt/wash :dirt/scuff :dirt/print :dirt/grit :dirt/clods])

(def ^:const ^:private salt 8810)

(defn- roll
  "0 to 1, always the same for the same `ks`."
  ^double [seed ks]
  (first (rng/next-double (reduce (fn [s k] (rng/derive-seed s (long k))) (rng/derive-seed seed salt) ks))))

(defn- either-side "-1 to 1." ^double [seed ks] (dec (* 2.0 (roll seed ks))))

(defn- comes-up
  "0 to 1 as `units` go from `from` to `full`."
  ^double [units from full]
  (max 0.0 (min 1.0 (/ (- (double units) (double from)) (- (double full) (double from))))))

(defn- spot
  "Where the tracks through a cell meet, in tiles from the map's corner, y down."
  [seed x y]
  [(+ (double x) 0.5 (* 0.13 (either-side seed [x y 1])))
   (+ (double y) 0.5 (* 0.13 (either-side seed [x y 2])))])

(defn- heading "Degrees to turn a picture whose top is ahead, for going [dx dy], y down." ^double [dx dy]
  (Math/toDegrees (Math/atan2 (- (double dx)) (- (double dy)))))

(def ^:private lanes
  "[units from which a lane comes up, how far beside the middle it runs, in tiles]"
  [[0.02 0.0] [0.25 -0.17] [0.6 0.18] [1.2 -0.31] [2.2 0.32]])

(defn- prints
  "The prints of those who came into cell [x y] with the step [dx dy] and brought `units`."
  [seed [x y] [[dx dy] units]]
  (let [x (long x) y (long y) dx (long dx) dy (long dy)
        [ax ay] (spot seed (- x dx) (- y dy))
        [bx by] (spot seed x y)
        vx (- (double bx) (double ax)) vy (- (double by) (double ay))
        l  (max 0.01 (Math/hypot vx vy))
        n  (if (or (zero? dx) (zero? dy)) 3 4)]
    (for [[lane [from beside]] (map-indexed vector lanes)
          :let  [strong (comes-up units from (+ 0.12 (* 2.2 (double from))))]
          :when (pos? strong)
          i     (range n)
          :let  [ks   [x y dx dy lane i]
                 t    (/ (+ i 0.25 (* 0.5 (roll seed [x y dx dy lane]))) n)
                 foot (if (even? (+ i lane)) 1.0 -1.0)
                 off  (+ (double beside) (* 0.062 foot) (* 0.02 (either-side seed (conj ks 1))))]]
      {:graphic :dirt/print
       :x (+ (double ax) (* t vx) (* off (/ (- vy) l)))
       :y (+ (double ay) (* t vy) (* off (/ vx l)))
       :turn (+ (heading vx vy) (* -7.0 foot) (* 9.0 (either-side seed (conj ks 2))))
       :flip? (neg? foot)
       :which (long (* 1000 (roll seed (conj ks 3))))
       :size 1.0
       :alpha (* strong (+ 0.42 (* 0.45 (roll seed (conj ks 4)))))})))

(defn- scattered
  "One mark of `graphic`, number `i`, somewhere on the cell, `strong` 0 to 1."
  [seed [x y] graphic i strong {:keys [turn size reach] :or {size 1.0 reach 0.5}}]
  (let [ks [x y i (hash (name graphic))]]
    {:graphic graphic
     :x (+ (double x) 0.5 (* (double reach) (either-side seed (conj ks 1))))
     :y (+ (double y) 0.5 (* (double reach) (either-side seed (conj ks 2))))
     :turn (or turn (* 360.0 (roll seed (conj ks 3))))
     :flip? (< (roll seed (conj ks 4)) 0.5)
     :which (long (* 1000 (roll seed (conj ks 5))))
     :size (* (double size) (+ 0.75 (* 0.5 (roll seed (conj ks 6)))))
     :alpha strong}))

(defn- several
  "Marks of `graphic` for `units` of dirt: one comes up at each number of `froms`."
  [seed cell graphic units froms ramp opts]
  (for [[i from] (map-indexed vector froms)
        :let  [strong (comes-up units from (+ (double from) (double ramp)))]
        :when (pos? strong)]
    (scattered seed cell graphic i (* strong (double (:alpha opts 1.0))) opts)))

(defn marks
  "All marks on `cell` for the dirt `ways` that was walked in and `blown`, what is in the cells
   round about."
  [seed [x y :as cell] ways blown]
  (let [units (double (reduce + 0.0 (vals ways)))
        all   (+ units (* 0.5 (double blown)))
        [[dx dy]] (when (seq ways) (apply max-key val (sort-by key ways)))]
    (vec (concat
          (several seed cell :dirt/wash all [0.10 0.35 0.9 1.8] 0.8 {:alpha 0.62 :reach 0.42 :size 1.05})
          (when dx
            (several seed cell :dirt/scuff units [0.35 1.0 2.0] 0.8 {:alpha 0.7 :turn (+ (heading dx dy) (* 14.0 (either-side seed [x y 9])))}))
          (mapcat #(prints seed cell %) (sort-by key ways))
          (several seed cell :dirt/grit all [0.08 0.5 1.4] 0.4 {:alpha 0.9})
          (several seed cell :dirt/clods units [0.55 1.6 3.2] 0.4 {:alpha 0.95})))))

;; ---------------------------------------------------------------------------
;; The whole floor
;; ---------------------------------------------------------------------------

(def ^:private round-about (for [dy [-1 0 1] dx [-1 0 1] :when (not= [0 0] [dx dy])] [dx dy]))

(defn floor
  "{:made {cell {:marks [mark ...]}}} for all cells with any. Give it what it returned before,
   and it only looks at the cells whose dirt has changed since, and those beside them; at all
   of them when `look` or the buildings are others."
  [{:keys [dirt] :as world} look before]
  (let [seed   (long (:rng-seed world 0))
        look   [look seed (get-in world [:kinds :building])]
        old    (when (= look (:look before)) before)
        was    (:dirt old)
        near   (fn [[x y]] (for [[dx dy] round-about] [(+ (long x) (long dx)) (+ (long y) (long dy))]))
        anew   (into (into #{} (keep (fn [[cell lies]] (when-not (identical? lies (get was cell)) cell))) dirt)
                     (remove #(contains? dirt %)) (keys was))
        make   (fn [[x y :as cell]]
                 (let [blown (if (rooms/indoors? world x y)
                               ;; in tenths, or it would be made anew for every crumb next door
                               (/ (Math/round (* 1.25 (double (transduce (map #(dirt/units world %)) + 0.0 (near cell))))) 10.0)
                               0.0)
                       from  [(get dirt cell) blown]
                       made  (get-in old [:made cell])]
                   (if (= from (:from made))
                     made
                     (let [marks (marks seed cell (or (dirt/ways world cell) {}) blown)]
                       (when (seq marks) {:from from :marks marks})))))]
    {:look look
     :dirt dirt
     :made (reduce (fn [made cell] (if-let [m (make cell)] (assoc made cell m) (dissoc made cell)))
                   (:made old {})
                   (into anew (mapcat near) anew))}))

(defn size "How large `mark` is drawn, [w h] in tiles." [{:keys [graphic size]}]
  (mapv #(* (double size) (double %)) (:draw-size (defs/graphic graphic))))
