(ns sim.render.artgen
  "Seeded, parametric sprite GENERATORS: the forge's bulk lever. A generator
   encodes the craft of one FAMILY once (flowers, fires, insects) and emits a
   grid + palette from a small argument map, so an asset costs a registry line
   instead of a hand-typed 32x32 text grid.

   Output is still a GRID (a vector of strings), which matters: a generated sprite
   stays inspectable, diffable, and hand-editable, exactly like the authored ones.
   Generators compose the pure transforms in sim.render.gridfx (outline,
   drop-shade, mirror-x) and take every color from sim.render.palette, so forged
   art shares one silhouette weight and one light direction (top-left) with the
   art already on screen.

   DETERMINISM. Every random choice derives from sim.rng/derive-seed with the
   sprite's PINNED seed plus a per-purpose salt. This is not sim determinism (no
   generator runs at sim time); it is so a good-looking roll is REPRODUCIBLE and
   committable: the registry pins {:gen :sunflower :seed 3} and (regenerate!)
   re-emits the identical PNG forever. Never Math/random, never wall-clock.

   Seeded irregularity (stem lean, leaf placement, flame sway) is also the
   antidote to the obvious failure mode of generated art, which is that twelve
   flowers read as one flower stamped twelve times.

   Char convention across generators (lowercase = shadow, plain = body,
   uppercase = light), so a grid stays readable as text:
     d g L  foliage (stems, leaves)     q p P  petals
     v c C  flower center / seed disc   b w W  bark (logs, stalks)
     r f F  fire                        s S H  stone
     #      silhouette outline"
  (:require
   [sim.render.gridfx :as gx]
   [sim.render.palette :as pal]
   [sim.rng :as rng]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Seeded draws. Each helper derives its OWN stream from (seed, salt), so adding
;; a draw to one part of a generator cannot shift the values another part sees
;; (the same per-coordinate discipline the sim's RNG uses, applied to authoring).
;; ---------------------------------------------------------------------------

(defn- ints-in
  "`n` deterministic ints in [lo hi] from the (seed, salt) stream."
  [seed salt n lo hi]
  (let [lo (long lo) hi (long hi) n (long n)]
    (loop [s (rng/derive-seed seed (hash salt)) i 0 acc []]
      (if (= i n)
        acc
        (let [[v s'] (rng/next-int s (inc (- hi lo)))]
          (recur s' (inc i) (conj acc (+ lo (long v)))))))))

(defn- one-in
  "One deterministic int in [lo hi] from the (seed, salt) stream."
  [^long seed salt ^long lo ^long hi]
  (first (ints-in seed salt 1 lo hi)))

(defn- unit
  "`n` deterministic doubles in [0.0 1.0) from the (seed, salt) stream."
  [^long seed salt ^long n]
  (loop [s (rng/derive-seed seed (hash salt)) i 0 acc []]
    (if (= i n)
      acc
      (let [[v s'] (rng/next-double s)]
        (recur s' (inc i) (conj acc v))))))

(defn- noise
  "A stable 0.0-1.0 value for a coordinate pair: a hash, not a stream, so it can
   be sampled per pixel in any order (speckle, mottle) without threading state."
  [seed salt a b]
  (let [v (rng/derive-seed seed (hash salt) (long a) (long b))]
    (/ (double (Math/floorMod (long v) 1000)) 1000.0)))

;; ---------------------------------------------------------------------------
;; Shape stamps (pure paint helpers over a gridfx cell surface).
;; ---------------------------------------------------------------------------

(defn- disc
  "Paint a filled circle of radius `r` centered on the FLOAT point [cx cy]."
  [cs cx cy r ch]
  (let [cx (double cx) cy (double cy) r (double r)]
    (reduce (fn [acc [x y]]
              (let [dx (- (double x) cx)
                    dy (- (double y) cy)]
                (if (<= (+ (* dx dx) (* dy dy)) (* r r)) (gx/paint acc x y ch) acc)))
            cs
            (for [y (range (Math/floor (- cy r)) (+ (Math/ceil (+ cy r)) 1))
                  x (range (Math/floor (- cx r)) (+ (Math/ceil (+ cx r)) 1))]
              [(long x) (long y)]))))

(defn- h-span
  "Paint the horizontal run [x0 x1] on row y."
  [cs x0 x1 y ch]
  (let [y (long y)]
    (reduce (fn [acc x] (gx/paint acc x y ch)) cs (range (long x0) (inc (long x1))))))

(defn- ray-head
  "Paint a radiating flower head: a `disc-r` center of `center-ch` ringed by
   `petals` tapering ray petals out to `outer-r`, in `petal-ch`.

   The petal test is polar: a cell belongs to a petal when its angle is within a
   half-width of the nearest petal axis, and that half-width SHRINKS with radius,
   which is what makes a ray taper to a point instead of reading as a pie slice.
   `phase` rotates the whole ring so two heads on one screen are not clones.

   (No primitive type hints: a fn taking primitives is capped at 4 args, so the
   numbers are coerced in the body instead. Same for `leaf`.)"
  [cs cx cy disc-r outer-r petals phase petal-ch center-ch]
  (let [cx      (double cx)
        cy      (double cy)
        disc-r  (double disc-r)
        outer-r (double outer-r)
        phase   (double phase)
        step (/ (* 2.0 Math/PI) (double petals))
        half (* 0.5 step 0.78)]                     ; 0.78 leaves a gap between rays
    (reduce
     (fn [acc [x y]]
       (let [dx (- (double x) cx)
             dy (- (double y) cy)
             rr (Math/sqrt (+ (* dx dx) (* dy dy)))]
         (cond
           (<= rr disc-r) (gx/paint acc x y center-ch)
           (<= rr outer-r)
           (let [t     (/ (- rr disc-r) (max 0.001 (- outer-r disc-r)))
                 th    (- (Math/atan2 dy dx) phase)
                 k     (Math/round (/ th step))
                 delta (Math/abs (- th (* k step)))]
             (if (<= delta (* half (- 1.0 (* 0.55 t))))
               (gx/paint acc x y petal-ch)
               acc))
           :else acc)))
     cs
     (for [y (range (Math/floor (- cy outer-r)) (+ (Math/ceil (+ cy outer-r)) 1))
           x (range (Math/floor (- cx outer-r)) (+ (Math/ceil (+ cx outer-r)) 1))]
       [(long x) (long y)]))))

(defn- leaf
  "Paint one lance-shaped leaf from [x0 y0] running `len` px in direction `dir`
   (-1 left, +1 right) with a slight upward tilt. The width envelope is a sine, so
   the leaf swells from the stem and tapers to a tip."
  [cs x0 y0 len dir thick ch]
  (reduce
   (fn [acc i]
     (let [t  (/ (double i) (double len))
           x0 (long x0) y0 (long y0) dir (long dir) thick (double thick)
           hw (* thick (Math/sin (* Math/PI (Math/pow t 0.75))))
           x  (+ x0 (* dir i))
           y  (- (double y0) (* 0.45 (double i)))]
       (reduce (fn [a dy] (gx/paint a x (long (Math/round (+ y (double dy)))) ch))
               acc
               (range (- (Math/round hw)) (inc (Math/round hw))))))
   cs
   (range (inc len))))

;; ---------------------------------------------------------------------------
;; Generators. Each returns {:rows grid :palette char->color}, the shape
;; sim.render.pixel-art's registry renders.
;; ---------------------------------------------------------------------------

(defn flower-stalk
  "A single stalked flower: seeded stem lean, seeded leaf placement, a ray head.

   Covers wildflowers at two scales from one code path (an 8x8 ground decal and a
   16x24 mid-scale plant differ only in arguments), and a ramp swap turns any of
   them into another species. Args (all optional but :seed):
     :width :height   canvas, px (the sprite IS this size; 1 art px = 1 screen px)
     :petals          ray count
     :petal :center :stem   palette ramp keys
     :outer-r :disc-r head radii, px
     :leaves          how many leaves to hang off the stem (0-2)
     :outline?        stamp the 1px silhouette (turn OFF below ~10px: a ring of
                      outline around a 6px head leaves no room for the head)
     :seed            pinned, drives lean / leaf heights / head phase"
  [{:keys [width height petals petal center stem outer-r disc-r leaves outline? seed]
    :or   {width 16 height 24 petals 7 petal :bloom-yellow center :seed-head
           stem :foliage outer-r 5.0 disc-r 2.0 leaves 2 outline? true seed 0}}]
  (let [w        (long width)
        h        (long height)
        cx       (/ (dec w) 2.0)
        cy       (+ (double outer-r) 0.5)
        lean     (long (one-in seed :lean -1 1))
        phase    (* (first (unit seed :phase 1)) 0.6)
        base-y   (dec h)
        stem-top (long (Math/round (- cy (* 0.3 (double outer-r)))))
        stem-x   (fn [^long y]
                   (let [t (/ (double (- base-y y)) (double (max 1 (- base-y stem-top))))]
                     (+ cx (* (double lean) (Math/pow t 1.4)))))
        thick    (if (> w 10) 1 0)                  ; a 3px stalk only on the big ones
        leaf-ys  (when (pos? (long leaves))
                   (ints-in seed :leaf-y (long leaves)
                            (long (+ stem-top (quot (- base-y stem-top) 3)))
                            (long (- base-y 2))))
        cs (as-> (gx/blank-cells w h) $
             ;; stem first, so the head and leaves paint over its top
             (reduce (fn [acc y]
                       (let [x (Math/round (double (stem-x y)))]
                         (h-span acc (- x thick) (+ x thick) y \g)))
                     $ (range stem-top h))
             (reduce (fn [acc [i y]]
                       (let [dir (if (even? (long i)) -1 1)
                             x   (long (Math/round (double (stem-x (long y)))))
                             len (long (Math/round (* 0.42 (double w))))]
                         (leaf acc (+ x dir) (long y) len dir
                               (if (> w 10) 1.6 1.0) \g)))
                     $ (map-indexed vector (or leaf-ys [])))
             (ray-head $ cx cy (double disc-r) (double outer-r) (long petals)
                       phase \p \c))]
    {:rows    (cond-> (-> (gx/rows cs)
                          (gx/drop-shade {\p [\q \P] \g [\d \L] \c [\v \C]}))
                outline? (gx/outline \#))
     :palette (pal/palette-of {"qpP" petal "vcC" center "dgL" stem} \# :bloom)}))

(defn sunflower
  "The flagship: a 32x64 (1x2 tile) sunflower anchored at its BASE cell, for the
   Phase B multi-tile flora slot.

   Built as three masses and then shaded by transform: a chunky leaning stalk, two
   alternating leaves, and a big ray head (dark seed disc + tapering petals). Two
   shading passes stack on purpose: gridfx/drop-shade puts rim light on every
   petal's up-left edge (LOCAL form), then a FORM SHADOW pass darkens the whole
   lower-right of the head one ramp step, so the head reads as a dome rather than
   as a flat ring of identically lit rays.

   The head stops 1px short of the canvas edge so the outline has room; a clipped
   outline is the classic way a big sprite loses its silhouette."
  [{:keys [seed] :or {seed 0}}]
  (let [w      32
        h      64
        cx     15.5
        cy     15.0
        outer  14.0
        rd     6.0
        lean   (long (one-in seed :lean -2 2))
        phase  (* (first (unit seed :phase 1)) 0.4)
        base-y 63
        top    24
        stem-x (fn [^long y]
                 (let [t (/ (double (- base-y y)) (double (- base-y top)))]
                   (+ cx (* (double lean) (Math/pow t 1.5)))))
        leaf-ys (map + [30 40 50] (ints-in seed :leaf-y 3 -3 3))
        cs (as-> (gx/blank-cells w h) $
             ;; stalk: 3px wide, leaning, and GREEN: a sunflower stalk is a stem,
             ;; not a trunk (bark here read as a sapling with a flower taped on)
             (reduce (fn [acc y]
                       (let [x (long (Math/round (double (stem-x y))))]
                         (h-span acc (dec x) (inc x) y \g)))
                     $ (range top h))
             ;; three big alternating leaves: they break up 34px of bare stalk,
             ;; which is what stops the silhouette reading as a lollipop
             (reduce (fn [acc [i y]]
                       (let [dir (if (even? (long i)) -1 1)
                             x   (long (Math/round (double (stem-x (long y)))))]
                         (leaf acc (+ x (* 2 dir)) (long y) (+ 11 (* 2 (long i)))
                               dir (+ 2.4 (* 0.3 (long i))) \g)))
                     $ (map-indexed vector leaf-ys))
             ;; head
             (ray-head $ cx cy rd outer 16 phase \p \c)
             ;; seed disc speckle: a stable per-pixel hash, not a stream
             (reduce (fn [acc [x y]]
                       (if (and (= \c (gx/at acc x y))
                                (< (noise seed :speckle x y) 0.34))
                         (gx/paint acc x y \v)
                         acc))
                     $ (for [y (range 6 26) x (range 6 26)] [(long x) (long y)])))
        shaded (-> (gx/rows cs)
                   (gx/drop-shade {\p [\q \P] \g [\d \L] \c [\v \C]}))
        ;; form shadow: one ramp step down across the head's lower-right quadrant
        formed (gx/rows
                (reduce (fn [acc [x y]]
                          (let [dx (- (double x) cx)
                                dy (- (double y) cy)]
                            (if (> (+ dx dy) (* 0.5 outer))
                              (case (gx/at acc x y)
                                \P (gx/paint acc x y \p)
                                \p (gx/paint acc x y \q)
                                \C (gx/paint acc x y \c)
                                acc)
                              acc)))
                        (gx/cells shaded)
                        (for [y (range 0 32) x (range 0 32)] [(long x) (long y)])))]
    {:rows    (gx/outline formed \#)
     :palette (pal/palette-of {"qpP" :bloom-yellow "vcC" :seed-head "dgL" :foliage}
                              \# :bark)}))

(defn campfire
  "A 32x32 campfire: a stone ring, two crossed logs, and a flame mass. The seed
   varies the flame's sway, per-row jitter and ember placement, so 2-3 pinned
   seeds give a cheap flicker (the layer picks a frame by wall clock) without any
   engine animation work.

   The flame is deliberately NOT drop-shaded: everything else in the game is lit
   from the top left, but a fire is lit from INSIDE, so it is painted as three
   concentric widths (shadow rim, body, light core). Breaking the global light
   rule for an emitter is the one place it is correct."
  [{:keys [seed] :or {seed 0}}]
  (let [w       32
        h       32
        cx      15.5
        base-y  24
        [u-sway u-max] (unit seed :flame 2)
        tip-y   (long (one-in seed :tip 2 6))
        maxw    (+ 5.6 (* 2.2 (double u-max)))
        sway    (- (* 2.6 (double u-sway)) 1.3)
        ;; A per-row lick: the flame narrows and swells on the way up instead of
        ;; being a smooth cone, which is most of what separates one frame from the
        ;; next when the seeds only nudge the envelope.
        lick    (+ 0.35 (* 0.5 (double u-max)))
        jitter  (unit seed :jitter 32)
        stones  [[3 28] [8 29] [23 29] [28 28] [14 30]]
        cs (as-> (gx/blank-cells w h) $
             ;; fire-pit stones
             (reduce (fn [acc [x y]] (disc acc (double x) (double y) 2.0 \S))
                     $ stones)
             ;; two crossed logs
             (reduce (fn [acc i]
                       (let [t  (/ (double i) 22.0)
                             x  (+ 5 i)
                             ya (Math/round (- 26.0 (* 5.0 t)))
                             yb (Math/round (+ 21.0 (* 5.0 t)))]
                         (-> acc
                             (h-span x x (long ya) \w)
                             (gx/paint x (long (inc ya)) \w)
                             (gx/paint x (long (+ 2 ya)) \b)
                             (h-span x x (long yb) \w)
                             (gx/paint x (long (inc yb)) \w)
                             (gx/paint x (long (+ 2 yb)) \b))))
                     $ (range 23))
             ;; flame: per-row width envelope + seeded sway and jitter
             (reduce (fn [acc y]
                       (let [t  (/ (double (- base-y y)) (double (- base-y tip-y)))
                             j  (- (double (nth jitter (mod y 32))) 0.5)
                             hw (max 0.0 (+ (* maxw (Math/pow (- 1.0 t) 0.55)
                                               (+ 1.0 (* lick 0.35
                                                         (Math/sin (* Math/PI t 2.4)))))
                                            (* 1.1 j)))
                             c  (+ cx (* sway 3.2 (Math/sin (* Math/PI t 0.9))))
                             x0 (long (Math/round (- c hw)))
                             x1 (long (Math/round (+ c hw)))
                             i0 (long (Math/round (- c (* 0.45 hw))))
                             i1 (long (Math/round (+ c (* 0.45 hw))))]
                         (-> acc
                             (h-span x0 x1 y \r)
                             (h-span (inc x0) (dec x1) y \f)
                             (cond-> (< t 0.75) (h-span i0 i1 y \F)))))
                     $ (range tip-y (inc base-y)))
             ;; embers drifting off the tip
             (reduce (fn [acc [x y]] (gx/paint acc x y \F))
                     $ (map vector
                            (ints-in seed :ember-x 3 11 20)
                            (ints-in seed :ember-y 3 0 5))))]
    {:rows    (-> (gx/rows cs)
                  (gx/drop-shade {\w [\b \W] \S [\s \H]})
                  (gx/outline \#))
     :palette (pal/palette-of {"rfF" :fire "bwW" :bark "sSH" :stone} \# :bark)}))

(def ^:private butterfly-halves
  "Left halves (4 px wide) of the two butterfly frames; gridfx/mirror-x makes the
   8x8 sprite. Hand-authored rather than computed: at 8px a wing is five pixels
   and there is no shape math worth the abstraction, but mirroring still halves
   the authoring and guarantees the symmetry an insect needs."
  {:up  ["..P."
         ".PP."
         ".PPb"
         ".Ppb"
         "..pb"
         "..pb"
         "...b"
         "...."]
   :out ["...."
         "..Pb"
         ".PPb"
         "PPPb"
         "pPpb"
         ".ppb"
         "...b"
         "...."]})

(defn butterfly
  "One 8x8 butterfly frame: :up (wings raised) or :out (wings spread). Two frames
   are all the ambient-life layer needs, since it flips between them on the wall
   clock rather than through the engine's sheet animation.

   Wings use the WHITE bloom ramp on purpose: the layer tints each particle (pale
   yellow, orange, white) at draw time, and a near-white sprite takes a tint
   cleanly, so one sprite pair reads as several species. No outline: at 8px a 1px
   ring would swallow the wings; the dark body gives the silhouette its anchor."
  [{:keys [frame] :or {frame :up}}]
  {:rows    (gx/mirror-x (butterfly-halves frame))
   :palette (pal/palette-of {"qpP" :bloom-white "bwW" :bark})})

(defn smoke-puff
  "A 16x16 smoke puff: five seeded lobes fused into a cauliflower mass, rim-lit
   from the top left and wrapped in a translucent fringe.

   THREE RULES, all learned from the first pass, which came out looking exactly
   like a pebble on the contact sheet:

   1. HIGH KEY. Smoke is lit gas. The ramp is pale (see :smoke), and the darkest
      value only ever appears as a thin under-rim, never as a mass.
   2. NO FORM SHADOW. Everything else here is drop-shaded light and dark; a puff
      takes only the LIGHT half (the shade map sends the shadow case back to the
      body char). A dark bottom edge is what made the first version read as a
      solid object sitting on the ground.
   3. BUMPY SILHOUETTE. Five overlapping lobes rather than one disc, because the
      thing that says 'smoke' at this size is a lumpy, asymmetric outline, not
      interior detail nobody can see.

   The FRINGE does the softening: a one-cell ring in the LIGHT value at ~40%
   alpha, so the edge dissolves instead of ending. That is the arc's hybrid rule
   applied to a 16px grid (smoothness is atmosphere, pixels are objects), and it
   is why the puff can be scaled and faded by the layer without going crunchy.

   Three pinned seeds give a column that is not one stamp repeated."
  [{:keys [seed] :or {seed 0}}]
  (let [w  16
        h  16
        u  (unit seed :lobes 10)
        n  (fn [i] (double (nth u i)))
        ;; one core plus four bumps around it, each seeded in place and size
        lobes [[(+ 7.4 (* 0.8 (n 0))) (+ 8.6 (* 0.7 (n 1))) 3.5]
               [(+ 4.8 (* 1.2 (n 2))) (+ 7.0 (* 1.2 (n 3))) (+ 2.0 (* 0.8 (n 4)))]
               [(+ 9.6 (* 1.1 (n 5))) (+ 7.4 (* 1.1 (n 6))) (+ 2.1 (* 0.8 (n 7)))]
               [(+ 6.6 (* 1.4 (n 8))) (+ 5.2 (* 0.9 (n 9))) (+ 1.9 (* 0.9 (n 0)))]
               [(+ 8.2 (* 1.2 (n 3))) (+ 11.0 (* 0.8 (n 5))) (+ 1.8 (* 0.9 (n 2)))]]
        mass   (reduce (fn [acc [cx cy r]] (disc acc cx cy r \m))
                       (gx/blank-cells w h)
                       lobes)
        ;; light rim only: the shadow case maps back to the body char
        formed (gx/drop-shade (gx/rows mass) {\m [\m \M]})]
    {:rows    (gx/outline formed \e true)
     :palette (assoc (pal/palette-of {"kmM" :smoke})
                     \e (conj (vec (pal/light :smoke)) 104))}))

(def generators
  "Generator id -> fn taking an args map (with :seed) and returning
   {:rows :palette}. sim.render.pixel-art's registry dispatches through this, so
   an asset is a pinned {:gen :args :seed} line."
  {:flower-stalk flower-stalk
   :sunflower    sunflower
   :campfire     campfire
   :butterfly    butterfly
   :smoke-puff   smoke-puff})

(defn generate
  "Run the generator named by `gen-id` with `args`. Throws on an unknown id (an
   authoring typo should fail loudly, like an unknown palette ramp)."
  [gen-id args]
  (if-let [f (generators gen-id)]
    (f args)
    (throw (ex-info "unknown generator" {:gen gen-id :known (sort (keys generators))}))))
