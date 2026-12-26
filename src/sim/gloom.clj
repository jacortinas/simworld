(ns sim.gloom
  "The dark inside a mountain, which no night outside comes near: nothing is seen there but
   what a light falls on.

   A cell is UNDERGROUND when it is open, has a roof, and that is an overhead mountain or the
   floor is one that is only found inside of one (terrain :underground?). So a vault, a cave and
   a tunnel somebody dug are, and a house is not, however dark it gets in there. Daylight
   reaches a few steps in from outside (`level`).

   What a light once fell on is remembered: (:seen (:gloom world)), and drawn faintly from then
   on. All else is HIDDEN: not drawn, and not to be told of by a click, a name or a dot on the
   map. Fog (sim.fog) is another thing: that is for what is shut up in the rock, and it lifts
   from a whole cave at once when somebody breaks in. Then this begins.

   OURS, not RimWorld's, where a cave is no darker than a room without a lamp."
  (:require
   [sim.entity   :as entity]
   [sim.fog      :as fog]
   [sim.light    :as light]
   [sim.plug     :as plug]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.tile     :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(def ^:const deepest "The level of a cell that no daylight reaches." 4)
(def ^:const ^:private dark-from "The level from which nothing can be made out without a light." 3)

(defn underground?
  "Is [x y] open, and inside a mountain?"
  [world x y]
  (let [terrain (tile/tile-at (:grid world) x y)
        roof    (roof/roof-at (:roof-grid world) x y)]
    (boolean (and terrain roof
                  (or (= :thick roof) (:underground? (tile/terrain-info terrain)))
                  (not (light/stops? world x y))))))

(defn- depths
  "The level of every cell, in tile order: 0 in the open and in all that is no part of a
   mountain's inside, then 1 more for each step in, up to `deepest`. The rock and the walls
   round a dark place are as dark as the lightest of the cells they face."
  ^bytes [world]
  (let [{:keys [width height] :as grid} (:grid world)
        w      (long width) h (long height)
        n      (* w h)
        level  (byte-array n)
        inside (boolean-array n)
        queue  (ArrayDeque.)]
    (dotimes [i n]
      (when (and (some? (nth (:cells (:roof-grid world)) i nil))
                 (underground? world (rem i w) (quot i w)))
        (aset inside i true)
        (aset level i (byte deepest))))
    (letfn [(beside [^long i f]
              (let [x (rem i w)]
                (when (pos? x)         (f (dec i)))
                (when (< (inc x) w)    (f (inc i)))
                (when (>= i w)         (f (- i w)))
                (when (< (+ i w) n)    (f (+ i w)))))
            (lighter! [i to]
              (let [i (int i) to (long to)]
                (when (and (aget inside i) (< to (aget level i)))
                  (aset level i (byte to))
                  (.add queue (long i)))))]
      (dotimes [i n]
        (when (aget inside i)
          (beside i (fn [j]
                      (let [j (long j)]
                        (when (and (not (aget inside j)) (not (light/stops? world (rem j w) (quot j w))))
                          (lighter! i 1)))))))
      (loop []
        (when-let [i (.poll queue)]
          (let [i (long i) next (inc (long (aget level i)))]
            (beside i #(lighter! % next)))
          (recur))))
    ;; the walls: only those that face a dark cell are of any interest
    (let [open (aclone level)]
      (dotimes [i n]
        (when (pos? (aget open i))
          (let [x (rem i w) y (quot i w)]
            (dotimes [k 9]
              (let [nx (+ x (dec (rem k 3))) ny (+ y (dec (quot k 3)))]
                (when (and (tile/in-bounds? w h nx ny) (light/stops? world nx ny))
                  (let [j (+ nx (* w ny))]
                    (when (zero? (aget level j))
                      (aset level j
                            (byte (reduce (fn [^long m q]
                                            (let [q  (long q)
                                                  mx (+ nx (dec (rem q 3))) my (+ ny (dec (quot q 3)))]
                                              (if (and (tile/in-bounds? w h mx my)
                                                       (not (light/stops? world mx my))
                                                       (not (fog/fogged? grid mx my)))
                                                (min m (long (aget open (+ mx (* w my)))))
                                                m)))
                                          (long deepest) (range 9)))))))))))))
    level))

(defn made-from
  "What the levels are made from. As long as these are the same objects, so are they."
  [world]
  [(:grid world) (:roof-grid world) (get-in world [:kinds :building])])

(defonce ^:private cache (atom nil))     ; {:made-from :levels}

(defn levels
  "How far the daylight is from every cell, in tile order, see `depths`."
  ^bytes [world]
  (let [now (made-from world)
        c   @cache]
    (if (and c (every? true? (map identical? now (:made-from c))))
      (:levels c)
      (let [levels (depths world)]
        (reset! cache {:made-from now :levels levels})
        levels))))

(defn level
  "0 where it is as light as outside, up to `deepest` where no daylight comes."
  ^long [world x y]
  (let [{:keys [width height]} (:grid world)]
    (if (tile/in-bounds? width height x y)
      (long (aget (levels world) (tile/idx width x y)))
      0)))

;; ---------------------------------------------------------------------------
;; What has been seen
;; ---------------------------------------------------------------------------

(def ^:const ^:private shows-within
  "The share of its radius within which a light shows what is there: further out one sees
   that something is lit, and no more."
  0.65)

(defn- shown-by
  "The indices of the dark cells that `light` shows and nobody had seen."
  [world seen ^bytes levels {:keys [pos radius]}]
  (let [{:keys [width height]} (:grid world)
        [lx ly] pos
        lx (long lx) ly (long ly)
        r  (* (double shows-within) (double radius))
        n  (long (Math/ceil r))]
    (for [y (range (- ly n) (+ ly n 1))
          x (range (- lx n) (+ lx n 1))
          :when (tile/in-bounds? width height x y)
          :let  [i (tile/idx width x y)]
          :when (and (pos? (aget levels i))
                     (<= (Math/hypot (- (double x) lx) (- (double y) ly)) r)
                     (not (contains? seen i))
                     (light/sees? world pos [x y]))]
      i)))

(def ^:const ^:private look-every 15)     ; ticks

(defn look-about
  "Normal-band system: whatever a light falls on now has been seen."
  [world _due]
  (if-not (schedule/due? (:clock world 0) look-every 0)
    world
    (let [levels (levels world)
          seen   (get-in world [:gloom :seen] #{})
          more   (reduce (fn [seen l] (into seen (shown-by world seen levels l))) seen (light/lights world))]
      ;; `into` hands back a new set even when it adds nothing, so compare sizes (`more` only
      ;; grows from `seen`): the drawing rebuilds the dim map whenever this set is another object.
      (cond-> world
        (< (count seen) (count more)) (assoc-in [:gloom :seen] more)))))

(defn hidden?
  "Is what is on cell [x y] unknown: shut up in the rock, or in the dark and never seen?"
  [world [x y]]
  (or (fog/fogged? (:grid world) x y)
      (and (<= dark-from (level world x y))
           (not (contains? (get-in world [:gloom :seen]) (tile/idx (:width (:grid world)) x y))))))

(defn diggable?
  "Can an order to mine stand on cell (x, y)? On rock, and on what nobody has seen, which may
   be rock for all they know: a hole in the plan would show what is in the mountain."
  [{{:keys [width height] :as grid} :grid :as world} x y]
  (and (tile/in-bounds? width height x y)
       (or (tile/mineable? (tile/tile-at grid x y))
           (hidden? world [x y]))))

(def ^:const ^:private faint 0.15)

(defn out-of-sight?
  "Is entity `e` somewhere nobody can see it? One's own people are never lost; a stranger is as
   soon as no light falls on them; anything else stays known where it was seen."
  [world {:keys [kind pos] :as e}]
  (boolean
   (when-let [[x y] pos]
     (cond
       (not= :pawn kind) (hidden? world pos)
       (entity/ours? e)  false
       :else             (and (<= dark-from (level world x y))
                              (< (light/glow-at world pos) faint))))))

(plug/add! :state {:id :gloom :fresh (constantly {:seen #{}})})
;; After everybody has moved, and before anything looks at what they found.
(plug/add! :tick/normal {:id :gloom :order 155 :run look-about})
