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
   [sim.defs         :as defs]
   [sim.derived      :as derived]
   [sim.entity       :as entity]
   [sim.fog          :as fog]
   [sim.light        :as light]
   [sim.plug         :as plug]
   [sim.rest         :as rest]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.schedule     :as schedule]
   [sim.tile         :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(def ^:const deepest "The level of a cell that no daylight reaches." 4)
(def ^:const ^:private dark-from "The level from which nothing can be made out without a light." 3)

(defn- mountain-over?
  "Is a cell of this terrain under this roof inside a mountain, if it is open?"
  [terrain roof]
  (boolean (and terrain roof
                (or (= :thick roof) (:underground? (tile/terrain-info terrain))))))

(defn underground?
  "Is [x y] open, and inside a mountain?"
  [world x y]
  (and (mountain-over? (tile/tile-at (:grid world) x y) (roof/roof-at (:roof-grid world) x y))
       (not (light/stops? world x y))))

(def ^:const ^:private felt
  "How far off a change is felt: daylight goes in three steps before it is at its `deepest`,
   and rock looks at the cells beside it."
  4)

(defn- lay-levels!
  "Writes into `out`, in tile order, the level of every cell from [x0 y0] to [x1 y1]: 0 in the
   open and in all that is no part of a mountain's inside, then 1 more for each step in, up to
   `deepest`. The rock and the walls round a dark place are as dark as the lightest of the
   cells they face. Looks at a window of the map that is `felt` cells wider on all sides."
  [^bytes out {:keys [grid] :as world} x0 y0 x1 y1]
  (let [{:keys [width height tiles]} grid
        width  (long width) height (long height)
        roofs  (:cells (:roof-grid world))
        holds  (roof-support/holders world)
        wx     (max 0 (- (long x0) felt))
        wy     (max 0 (- (long y0) felt))
        ww     (- (min width (+ (long x1) felt 1)) wx)
        wh     (- (min height (+ (long y1) felt 1)) wy)
        n      (* ww wh)
        stops  (boolean-array n)
        inside (boolean-array n)
        level  (byte-array n)
        queue  (ArrayDeque.)
        lighter! (fn [k to]
                   (let [k (int k) to (long to)]
                     (when (and (aget inside k) (< to (aget level k)))
                       (aset level k (byte to))
                       (.add queue k))))]
    (dotimes [k n]
      (let [i (+ wx (rem k ww) (* width (+ wy (quot k ww))))]
        (cond
          (aget holds i)                                   (aset stops k true)
          (mountain-over? (nth tiles i) (nth roofs i nil)) (do (aset inside k true)
                                                               (aset level k (byte deepest))))))
    (dotimes [k n]
      (when-not (or (aget inside k) (aget stops k))
        (derived/beside k ww n #(lighter! % 1))))
    (loop []
      (when-let [k (.poll queue)]
        (let [next (inc (aget level (int k)))]
          (derived/beside k ww n #(lighter! % next)))
        (recur)))
    (doseq [y (range y0 (inc (long y1))) x (range x0 (inc (long x1)))]
      (let [x (long x) y (long y)
            k (+ (- x wx) (* ww (- y wy)))]
        (aset out (tile/idx width x y)
              (byte (if-not (aget stops k)
                      (aget level k)
                      ;; of the walls only those that face a dark cell are of any interest
                      (loop [q 0 lightest (long deepest) dark? false]
                        (if (< q 9)
                          (let [mx (+ x (dec (rem q 3))) my (+ y (dec (quot q 3)))
                                m  (+ (- mx wx) (* ww (- my wy)))]
                            (if (or (not (tile/in-bounds? width height mx my)) (aget stops m))
                              (recur (inc q) lightest dark?)
                              (recur (inc q)
                                     (if (and (< (aget level m) lightest) (not (fog/fogged? grid mx my)))
                                       (long (aget level m))
                                       lightest)
                                     (or dark? (aget inside m)))))
                          (if dark? lightest 0))))))))
    out))

(defonce ^:private cache (atom nil))

(defn levels
  "How far the daylight is from every cell, in tile order, see `lay-levels!`."
  ^bytes [world]
  (let [{:keys [width height tiles] :as grid} (:grid world)
        width  (long width) height (long height)]
    (derived/kept cache [tiles (:cells (:roof-grid world)) (roof-support/holders world) (fog/seen grid)
                         width (defs/content)]
                  (fn [_] (lay-levels! (byte-array (* width height)) world 0 0 (dec width) (dec height)))
                  (fn [^bytes old cells _]
                    (let [out (aclone old)]
                      (derived/each-cell
                       cells 0
                       (fn [i]
                         (let [x (rem (long i) width) y (quot (long i) width)]
                           (lay-levels! out world (max 0 (- x felt)) (max 0 (- y felt))
                                        (min (dec width) (+ x felt)) (min (dec height) (+ y felt))))))
                      (if (java.util.Arrays/equals old out) old out))))))

(defn level
  "0 where it is as light as outside, up to `deepest` where no daylight comes."
  ^long [world x y]
  (let [{:keys [width height]} (:grid world)]
    (if (tile/in-bounds? width height x y)
      (long (aget (levels world) (tile/idx width x y)))
      0)))

;; ---------------------------------------------------------------------------
;; Eyes
;; ---------------------------------------------------------------------------

(def ^:const ^:private feels "Cells round them in which people make something out without any light." 3.0)

(defn eyesight
  "How many cells far `pawn` sees in the dark; 0 for whoever is asleep, and for strangers, who tell nobody.
   The one place that says so, for the rules and for the picture."
  ^double [pawn]
  (if (and (:pos pawn) (entity/ours? pawn) (not (rest/asleep? pawn))) feels 0.0))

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

(defn hider
  "`hidden?` for whoever asks about many cells: a function of their places in tile order."
  [world]
  (let [levels (levels world)
        fogged (fog/fogged-cells (:grid world))
        seen   (get-in world [:gloom :seen] #{})]
    (fn [i] (or (aget fogged (int i))
                (and (<= (long dark-from) (aget levels (int i))) (not (contains? seen i)))))))

(defn diggable?
  "Can an order to mine stand on cell (x, y)? On rock, and on what nobody has seen, which may
   be rock for all they know: a hole in the plan would show what is in the mountain."
  [{{:keys [width height] :as grid} :grid :as world} x y]
  (and (tile/in-bounds? width height x y)
       (or (tile/mineable? (tile/tile-at grid x y))
           (hidden? world [x y]))))

(def ^:const ^:private faint 0.15)

(defn hides?
  "(fn [e]), whether entity `e` is somewhere in `world` where nobody can see it. One's own people are
   never lost; a stranger is as soon as no light falls on them; anything else stays known where it
   was seen. To be asked about many: what the answer hangs on is looked up once, here."
  [world]
  (let [grid          (:grid world)
        width         (long (:width grid))
        height        (long (:height grid))
        ^bytes levels (levels world)
        seen          (get-in world [:gloom :seen] #{})]
    (fn [{:keys [kind pos] :as e}]
      (boolean
       (when pos
         (let [x     (long (nth pos 0)) y (long (nth pos 1))
               level (if (tile/in-bounds? width height x y) (long (aget levels (tile/idx width x y))) 0)]
           (cond
             (not= :pawn kind) (or (and (<= dark-from level) (not (contains? seen (tile/idx width x y))))
                                   (fog/fogged? grid x y))
             (entity/ours? e)  false
             :else             (and (<= dark-from level) (< (light/glow-at world pos) faint)))))))))

(defn out-of-sight?
  "Is entity `e` somewhere nobody can see it? See `hides?`."
  [world e]
  ((hides? world) e))

(plug/add! :state {:id :gloom :fresh (constantly {:seen #{}})})
;; After everybody has moved, and before anything looks at what they found.
(plug/add! :tick/normal {:id :gloom :order 155 :run look-about})
