(ns sim.render.ground
  "PURE ground-decoration math: the per-cell variation that makes the tile grid
   INVISIBLE. Terrain is drawn as one flat quad per cell, so a field of grass is
   literally one repeated color and the eye reads the lattice instantly. This ns
   is the antidote: brightness jitter and low-frequency mottling break the flat
   fill, and (later steps) edge fringes and scattered clutter break the seams and
   the emptiness.

   Same shape as sim.render.interp and sim.render.cull: render-support MATH with
   no GL imports, headless-tested, consumed by the layer that owns the drawing.
   Everything here is baked into the FBO terrain cache, so however expensive it
   gets, the per-frame cost stays one quad.

   DETERMINISM is the load-bearing rule. Every random-looking value derives from
   (rng/derive-seed (:rng-seed world) salt x y): a pure function of the cell's OWN
   coordinates, never of iteration order, a counter, wall-clock time, or
   Math/random. Consequences: the same seed bakes the same picture, re-baking
   after mining does not reshuffle the meadow, and the headless snapshot renderer
   reproduces the GL bake exactly (which is what makes (snap!) a usable judge)."
  (:require
   [sim.defs :as defs]
   [sim.rng  :as rng]
   [sim.tile :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Seeds. One world-level ground seed, then a salt per decoration channel so the
;; jitter octave, the mottling lattice and the clutter scatter are independent
;; streams: retuning one does not reshuffle the others.
;; ---------------------------------------------------------------------------

(def ^:private ^:const ground-salt  7301)
(def ^:private ^:const jitter-salt  1)
(def ^:private ^:const mottle-salt  2)
(def ^:private ^:const clutter-salt 3)

;; Tuning. Brightness ONLY for the high-frequency octave: a hue shift per cell
;; reads as chromatic noise (broken pixels), a value shift reads as texture.
(def ^:private ^:const cell-jitter   0.05)   ; +/- 5% per cell, high frequency
(def ^:private ^:const mottle-amp    0.10)   ; +/- 10% in slow patches
(def ^:private ^:const mottle-period 8)      ; cells per lattice node (1/8 frequency)
(def ^:private ^:const green-pull    0.06)   ; extra green swing where :mottle? is set

(defn ground-seed
  "The single seed every ground decoration of `world` hashes off, derived from
   the world's `:rng-seed` so two worlds with the same seed decorate identically
   and a world without a seed still decorates (falling back to 0) instead of
   throwing. The bake derives this ONCE and passes it down; the per-cell hashing
   happens inside the pure fns below."
  ^long [world]
  (rng/derive-seed (long (:rng-seed world 0)) ground-salt))

(defn- unit
  "Deterministic double in [0.0, 1.0) for `seed` mixed with `coords` (a vector,
   order sensitive). One draw off a per-coordinate stream, so the value depends
   only on its own coordinates: no threading, no order sensitivity, no shared
   state. Uses only sim.rng's public API (a derive-seed chain feeding one
   next-double), which is cheap enough for an occasional bake."
  ^double [seed coords]
  (double (first (rng/next-double (apply rng/derive-seed seed coords)))))

(defn- clamp01 ^double [^double v]
  (cond (< v 0.0) 0.0 (> v 1.0) 1.0 :else v))

(defn- fade
  "Smoothstep 3t^2 - 2t^3: an ease curve with zero slope at both ends. Applied to
   each interpolation axis so the mottling lattice does not show its edges as
   creases (plain linear interpolation has a slope discontinuity at every node,
   which the eye picks up as a faint diamond grid)."
  ^double [^double t]
  (* t t (- 3.0 (* 2.0 t))))

(defn- mottle
  "Low-frequency value noise in [0.0, 1.0) at cell (x, y): bilinear interpolation
   over the four corners of a coarse lattice with one node every `mottle-period`
   cells, faded per axis. This is the octave that turns a big grass field into a
   MEADOW (slow patches of lusher and drier growth) rather than a uniform sheet
   of one green. floorDiv/floorMod rather than quot/rem so negative coordinates
   (never generated today, but cheap insurance) still tile correctly."
  ^double [seed ^long x ^long y]
  (let [p   (long mottle-period)
        gx  (Math/floorDiv x p)
        gy  (Math/floorDiv y p)
        fx  (fade (/ (double (Math/floorMod x p)) (double p)))
        fy  (fade (/ (double (Math/floorMod y p)) (double p)))
        v00 (unit seed [mottle-salt gx gy])
        v10 (unit seed [mottle-salt (inc gx) gy])
        v01 (unit seed [mottle-salt gx (inc gy)])
        v11 (unit seed [mottle-salt (inc gx) (inc gy)])
        top (+ v00 (* fx (- v10 v00)))
        bot (+ v01 (* fx (- v11 v01)))]
    (+ top (* fy (- bot top)))))

(defn jitter-color
  "Vary a terrain's flat base `color` ([r g b], 0..1) for the cell at (x, y).
   TWO octaves multiplied together:

     1. high frequency: a per-cell hash scaling all three channels by
        1 +/- `cell-jitter`. Brightness only, so the terrain keeps its hue and
        the variation reads as surface texture.
     2. low frequency: `mottle` scaling by 1 +/- `mottle-amp` over ~8-cell
        patches. This is what removes the 'painted with one bucket' look.

   With `mottle?` (a terrain-def flag, grass today) the patch value additionally
   pulls the GREEN channel, so lush patches read greener and dry patches read
   browner instead of merely lighter and darker. Without it, channel ratios are
   preserved exactly, which is why stone and water stay their own color.

   Pure; the caller (the terrain layer, and the snapshot renderer for parity)
   feeds the result straight into the base-quad tint."
  ([seed x y color] (jitter-color seed x y color false))
  ([seed x y color mottle?]
   (let [seed    (long seed)
         x       (long x)
         y       (long y)
         [r g b] color
         hi      (+ 1.0 (* (- (* 2.0 (unit seed [jitter-salt x y])) 1.0) cell-jitter))
         m       (mottle seed x y)
         signed  (- (* 2.0 m) 1.0)                    ; patch value as -1..1
         f       (* hi (+ 1.0 (* signed mottle-amp)))
         gf      (if mottle? (* f (+ 1.0 (* signed green-pull))) f)]
     [(clamp01 (* (double r) f))
      (clamp01 (* (double g) gf))
      (clamp01 (* (double b) f))])))

;; ---------------------------------------------------------------------------
;; Edge blending. Two flat quads of different colors meeting along a cell border
;; is the single loudest grid tell, louder than the per-cell flatness A1 fixed.
;; The fix costs no assets: the higher-priority terrain feathers a translucent
;; band of its own color over its neighbor.
;; ---------------------------------------------------------------------------

;; Fringe geometry, shared with the snapshot renderer so both draw the same band.
(def ^:const fringe-depth 0.40)   ; how far into the receiving cell the band reaches (tile fraction)
(def ^:const fringe-alpha 0.55)   ; band opacity AT the shared border, fading to 0 inward

;; (The GL bake uses the ragged masks of graphics.edn :ground/edge instead.)

(def ^:private edge-dirs
  "[edge dx dy] toward the neighbor sitting on that edge, in a fixed order so the
   fringe list is deterministic. The compass is GRID space, not screen space:
   :n is the -y side and :s the +y side, full stop. Which way that points on
   screen is each renderer's own business (the GL world camera is y-up, so -y
   draws HIGHER; the snapshot's image rows are y-down, so -y draws LOWER), and
   each maps the edge onto its own rect."
  [[:n 0 -1] [:s 0 1] [:w -1 0] [:e 1 0]])

(def ^:private corner-dirs
  "[corner inner dx dy side side]. `corner` is for something that touches only
   there; `inner` for something on both sides beside it, which rounds the corner off."
  [[:nw :nw-in -1 -1 :n :w] [:ne :ne-in 1 -1 :n :e] [:sw :sw-in -1 1 :s :w] [:se :se-in 1 1 :s :e]])

(def masks
  "Direction -> [mask graphic, row] of the :ground/... mask images."
  {:n  [:ground/edge 0]   :s  [:ground/edge 1]   :w  [:ground/edge 2]   :e  [:ground/edge 3]
   :nw [:ground/corner 0] :ne [:ground/corner 1] :sw [:ground/corner 2] :se [:ground/corner 3]
   :nw-in [:ground/fillet 0] :ne-in [:ground/fillet 1] :sw-in [:ground/fillet 2] :se-in [:ground/fillet 3]})

(defn incoming
  "What creeps into cell (x, y) from around it: [[dir [nx ny] v] ...], sides then
   corners, where `v` is whatever `(over nx ny)` returns non-nil for that neighbor."
  [over x y]
  (let [x (long x) y (long y)
        look  (fn [[dir dx dy]]
                (let [nx (+ x (long dx)) ny (+ y (long dy))]
                  (when-some [v (over nx ny)] [dir [nx ny] v])))
        sides (into [] (keep look) edge-dirs)
        has   (into {} (map (fn [[dir _ v]] [dir v])) sides)]
    (into sides
          (keep (fn [[dir inner dx dy a b]]
                  (if (and (some? (has a)) (= (has a) (has b)))
                    [inner [(+ x (long dx)) (+ y (long dy))] (has a)]
                    (when-let [[_ _ v :as hit] (look [dir dx dy])]
                      (when-not (or (= v (has a)) (= v (has b))) hit)))))
          corner-dirs)))

(defn surface
  "The terrain to paint as the GROUND of cell (x, y): its own, except that rock
   (which is drawn on top, and does not fill its cell) stands on the open ground
   beside it. nil out of bounds."
  [grid x y]
  (let [t (tile/tile-at grid x y) x (long x) y (long y)]
    (if (and t (tile/opaque? t))
      (or (some (fn [[dx dy]]
                  (let [n (tile/tile-at grid (+ x (long dx)) (+ y (long dy)))]
                    (when (and n (not (tile/opaque? n)) (:blend-priority (defs/terrain n))) n)))
                [[0 1] [1 0] [-1 0] [0 -1] [1 1] [-1 1] [1 -1] [-1 -1]])
          t)
      t)))

(defn- blend-priority
  "Edge-blend rank of a terrain, or nil when it never blends. nil in means nil
   out: an out-of-bounds neighbor must not blend, and defs/terrain would happily
   fall back to the grass def for it."
  [terrain-key]
  (when terrain-key (:blend-priority (defs/terrain terrain-key))))

(defn blend-edges
  "Incoming fringes for the cell at (x, y): one entry per neighbor whose terrain
   outranks mine (a diagonal one only where no side already brings it), as
     {:dir <a key of `masks`>  :cell [nx ny]  :terrain <key>  :color [r g b]}
   in drawing order, lowest rank first.

   The RECEIVING cell computes its own fringes, which is what keeps this to one
   grid pass with no double-draw: each border is claimed by exactly one side (the
   lower-priority one) because the comparison is strictly greater. Equal
   priorities (the interior of any field) produce nothing, and a terrain with NO
   :blend-priority neither paints nor receives, so a built wall keeps its hard
   silhouette. Rock counts as the ground it stands on (`surface`).

   :cell rides along so the drawing side can jitter the fringe with the NEIGHBOR's
   coordinates: the band has to match the color of the cell it extends, otherwise
   the fringe itself becomes a visible seam."
  [grid x y]
  (let [x    (long x)
        y    (long y)
        mine (blend-priority (surface grid x y))]
    (if (nil? mine)
      []
      (->> (incoming (fn [nx ny]
                       (let [nt (surface grid nx ny)
                             np (blend-priority nt)]
                         (when (and np (> (long np) (long mine))) nt)))
                     x y)
           (sort-by (fn [[_ _ nt]] (blend-priority nt)))
           (mapv (fn [[dir cell nt]]
                   {:dir dir :cell cell :terrain nt :color (tile/terrain-color nt)}))))))

;; ---------------------------------------------------------------------------
;; Clutter. Jitter and blending make the ground stop looking like a grid; scatter
;; makes it stop looking EMPTY. Tiny decals at sub-cell offsets are also what
;; break the last grid tell, because they straddle cell borders.
;; ---------------------------------------------------------------------------

(def ^:private ^:const clutter-pair-share
  "Fraction of a terrain's density spent on PAIRS rather than singles. Keeping it
   small means most decorated cells hold one decal and the occasional cell holds a
   clump, which reads more organic than a uniform sprinkle. The thresholds below
   are arranged so the expected count per cell is exactly :density regardless."
  0.15)

(def ^:private ^:const clutter-max-offset
  "Largest sub-cell offset, in tile fractions. Paired with the quarter-tile decal
   size it is exactly the budget that lets a decal sit ANYWHERE in its cell,
   including flush against the far border (0.75 + 0.25 = 1), without ever
   spilling onto a neighbor. That matters at a rock face or a shoreline, where a
   spilled flower would draw on top of stone or water. The scatter still breaks
   the grid, because the placements are continuous while the cells are not."
  0.75)

(defn flower?
  "Does the clutter graphic `graphic-id` bear nectar, i.e. is it something a
   butterfly would visit? Reads the graphic def's `:nectar?` flag.

   A FLAG rather than an id-prefix match, because the ambient-life layer must not
   own a naming convention it cannot enforce: the blooms and the stalked flowers
   ship under two different id prefixes already, and a third art batch (or a mod's)
   would silently draw no butterflies under a prefix rule. Living here rather than
   in the particle code keeps the clutter vocabulary with Phase A, which owns it;
   an unknown id degrades to false like every other use-time content read."
  [graphic-id]
  (boolean (:nectar? (defs/graphic graphic-id))))

(defn clutter-at
  "Ground decals for the cell at (x, y): a vector of 0, 1 or 2 placements

     {:graphic <graphic-id> :offset [dx dy] :flip? <bool>}

   with `:offset` in TILE FRACTIONS from the cell's own anchor. The terrain def's
   `:clutter` table supplies the pool and the density (the expected count per
   cell); no table, no pool, or an out-of-bounds cell all yield no decals, so
   clutter is opt-in content per terrain.

   Every draw comes off the cell's own derived stream, so the scatter survives a
   re-bake unchanged: mining one cell does not reshuffle the meadow around it,
   and the snapshot renderer places the same decals in the same spots."
  [seed grid x y]
  (let [seed (long seed)
        x    (long x)
        y    (long y)
        t    (tile/tile-at grid x y)
        {:keys [density graphics]} (when t (:clutter (defs/terrain t)))
        d    (double (or density 0.0))
        pool (vec graphics)
        np   (count pool)]
    (if (or (zero? np) (not (pos? d)))
      []
      (let [pair (* d (double clutter-pair-share))
            roll (unit seed [clutter-salt x y])
            ;; expected = 1*(d - pair - pair) + 2*pair = d
            n    (cond (< roll pair)        2
                       (< roll (- d pair))  1
                       :else                0)]
        (into []
              (map (fn [i]
                     (let [gi (long (* (unit seed [clutter-salt x y i 1]) np))]
                       {:graphic (nth pool (min gi (dec np)))
                        :offset  [(* clutter-max-offset (unit seed [clutter-salt x y i 2]))
                                  (* clutter-max-offset (unit seed [clutter-salt x y i 3]))]
                        :flip?   (< (unit seed [clutter-salt x y i 4]) 0.5)})))
              (range n))))))
