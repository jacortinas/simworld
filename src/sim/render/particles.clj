(ns sim.render.particles
  "PURE ambient-particle math: butterflies working a flower patch, and the smoke
   rising off a campfire. Render-only garnish. Nothing here is a sim entity: no
   ticks, no world writes, no saves, no determinism budget spent.

   TIME. Every motion fn takes `now-ms` and nothing else time-like. The layer passes the
   world's own time (sim.clock/world-ms), so all of it stops while the game is paused.

   THE ANCHOR RULE (spec, 2026-07-25). Butterflies are TIED TO THE FLOWERS: they
   hover at, and flit between, the nectar decals sim.render.ground scatters. They
   never wander empty airspace. That is what makes them read as life reacting to
   the world rather than as a screensaver drawn over it, and it means density
   scales with bloom density for free: a stone map gets no butterflies without a
   single branch, because it has no anchors.

   ANCHORS ARE A PARAMETER, which is why smoke costs almost nothing extra: flower
   points come from a clutter scan, fire points from the light query, and the
   motion code never learns the difference.

   COORDINATES. Everything is in TILE units, with the render Y-FLIP already
   applied (y grows UPWARD, like the world camera). Keeping the core resolution-
   independent means an amplitude reads as 'a quarter of a tile' instead of 'eight
   pixels at zoom 1', and the layer does the one multiply by tile-size at draw
   time (where it also rounds to whole pixels).

   RANDOMNESS is DERIVED HASHING, not a java.util.Random. A mutable RNG would be
   perfectly correct here (render-side randomness owes the sim nothing), but it
   would have to be injected and mutated, which would make `step` untestable as a
   value function. Every choice instead hashes (layer-seed, slot, hop counter)
   through sim.rng, so the whole core is pure and the layer's atom holds nothing
   but the pool vector."
  (:require
   [sim.render.ground :as ground]
   [sim.rng           :as rng]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Tuning. All of it is one screenful on purpose: these are the numbers a
;; playtest moves, and they should be findable without reading the code.
;; ---------------------------------------------------------------------------

(def ^:private ^:const max-particles
  "Hard cap on live butterflies. A swarm reads as an infestation, not as charm;
   the cap also bounds the per-frame draw cost no matter how flowery the map."
  12)

(def ^:private ^:const anchors-per-particle
  "Flowers needed per butterfly. Density is DERIVED from the bloom scatter, so
   retuning terrain.edn's :density silently moves the swarm size (a known,
   deliberate coupling: the payoff is that a meadow feels busier than a verge)."
  8)

(def ^:private ^:const hover-amp-x 0.20)   ; tile units, sideways bob
(def ^:private ^:const hover-amp-y 0.14)   ; tile units, vertical bob
(def ^:private ^:const hover-freq-x 0.7)   ; Hz
(def ^:private ^:const hover-freq-y 1.1)   ; Hz; incommensurate with x on purpose,
                                           ; so the pair never traces a tidy figure
                                           ; (their joint period is a full 10 s)

(def ^:private ^:const arc-height
  "Peak of the parabolic hop arc, in tiles. Without it a hop is a slide across the
   ground; with it the same lerp reads as a flutter."
  0.55)

(def ^:private ^:const hop-min-ms  600)
(def ^:private ^:const hop-span-ms 300)    ; hop takes 600-900 ms
(def ^:private ^:const rest-min-ms  1500)
(def ^:private ^:const rest-span-ms 2500)  ; then feeds for 1.5-4 s

(def ^:private ^:const near-radius
  "How far (tiles) a butterfly will look for its next flower. The near preference
   is what makes it read as working ONE patch instead of teleporting across the
   screen; the full-set fallback keeps a lone flower from stranding it."
  6.0)

(def ^:const decal-center
  "Half of a clutter decal's quarter-tile draw size: the offset from a decal's
   bottom-left anchor to its middle. Anchors point at the BLOOM, not at the corner
   of the quad it happens to be drawn in."
  0.125)

;; Independent hash streams, so retuning one channel does not reshuffle another.
(def ^:private ^:const hover-salt 11)
(def ^:private ^:const pick-salt  12)
(def ^:private ^:const hop-salt   13)
(def ^:private ^:const rest-salt  14)
(def ^:private ^:const spawn-salt 15)
(def ^:private ^:const flap-salt  16)
(def ^:private ^:const puff-salt  17)

(def ^:private ^:const tau 6.283185307179586)

;; ---------------------------------------------------------------------------
;; Small pure helpers
;; ---------------------------------------------------------------------------

(defn- unit
  "Deterministic double in [0.0, 1.0) for `seed` mixed with `coords` (order
   sensitive). The same one-draw-off-a-derived-stream discipline sim.render.ground
   uses for the scatter: a value that depends only on its own coordinates, never
   on iteration order or on how many draws came before."
  ^double [seed coords]
  (double (first (rng/next-double (apply rng/derive-seed seed coords)))))

(defn- clamp01 ^double [^double v]
  (cond (< v 0.0) 0.0 (> v 1.0) 1.0 :else v))

(defn- smoothstep
  "3t^2 - 2t^3: eased 0..1 with zero slope at both ends, so a hop leaves and
   arrives gently instead of starting and stopping at full speed."
  ^double [^double t]
  (* t t (- 3.0 (* 2.0 t))))

(defn- dist2 ^double [a b]
  (let [dx (- (double (nth a 0)) (double (nth b 0)))
        dy (- (double (nth a 1)) (double (nth b 1)))]
    (+ (* dx dx) (* dy dy))))

;; ---------------------------------------------------------------------------
;; Anchors
;; ---------------------------------------------------------------------------

(defn anchor-points
  "Flower positions inside the inclusive tile rect `bounds`, as [x y] points in
   tile units with the render Y-flip applied, ready to hover at.

   Reads the SAME sim.render.ground/clutter-at the terrain bake draws from, with
   the same seed, so a butterfly sits on a flower that is actually painted there.
   Deriving instead of storing spawn points is what keeps this free of state: no
   save, no invalidation, and re-baking the terrain cannot desynchronize it.

   Deterministic order (row-major, then a cell's own placement order), which the
   pool's index-based picking relies on."
  [seed grid bounds]
  (let [seed        (long seed)
        [x0 y0 x1 y1] bounds
        h           (long (:height grid))
        centre      (double decal-center)]
    (into []
          (for [y                        (range (long y0) (inc (long y1)))
                x                        (range (long x0) (inc (long x1)))
                {:keys [graphic offset]} (ground/clutter-at seed grid x y)
                :when                    (ground/flower? graphic)]
            (let [[dx dy] offset]
              [(+ (double x) (double dx) centre)
               (+ (double (- h (long y) 1)) (double dy) centre)])))))

(defn target-count
  "How many butterflies `anchor-count` flowers support: one per
   `anchors-per-particle`, capped. Zero flowers means zero butterflies, so a stone
   or snow map is quiet without a special case anywhere."
  ^long [anchor-count]
  (min (long max-particles)
       (quot (long anchor-count) (long anchors-per-particle))))

;; ---------------------------------------------------------------------------
;; Motion
;; ---------------------------------------------------------------------------

(defn hover-offset
  "Idle bob for particle `i` of stream `seed` at `now-ms`, as an
   [dx dy] tile-unit offset. Two sinusoids at incommensurate frequencies with
   per-particle phase, so no two butterflies bob in lockstep and a single one
   never traces a visible loop."
  [seed i now-ms]
  (let [t  (/ (double (long now-ms)) 1000.0)
        px (* tau (unit seed [hover-salt i 1]))
        py (* tau (unit seed [hover-salt i 2]))]
    [(* (double hover-amp-x) (Math/sin (+ px (* tau (double hover-freq-x) t))))
     (* (double hover-amp-y) (Math/sin (+ py (* tau (double hover-freq-y) t))))]))

(defn flit-pos
  "Position along a hop from `from` to `to` at progress `t` (clamped to 0..1):
   a smoothstep-eased lerp PLUS a parabolic arc 4t(1-t) * arc-height added to y.
   Exact endpoints at t=0 and t=1 (the arc term vanishes at both), so a hop lands
   on its flower rather than near it."
  [from to t]
  (let [t  (clamp01 (double t))
        e  (smoothstep t)
        fx (double (nth from 0)) fy (double (nth from 1))
        tx (double (nth to 0))   ty (double (nth to 1))]
    [(+ fx (* (- tx fx) e))
     (+ fy (* (- ty fy) e) (* 4.0 t (- 1.0 t) (double arc-height)))]))

(defn pick-anchor
  "The flower particle `i` visits on hop `hop-n`: a deterministic draw from the
   anchors within `near-radius` of `from`, excluding `from` itself; the whole set
   when that neighbourhood is empty, and `from` again only when it is the only
   flower there is. nil for no anchors at all.

   The near preference is the whole behavioural point: without it a butterfly
   crosses the screen every few seconds and reads as a bouncing sprite."
  [seed i hop-n anchors from]
  (let [v (vec anchors)
        n (count v)]
    (when (pos? n)
      (let [others (if from (filterv #(not= % from) v) v)
            near   (if from
                     (filterv #(<= (dist2 % from) (* (double near-radius) (double near-radius)))
                              others)
                     others)
            pool   (cond (seq near)   near
                         (seq others) others
                         :else        v)
            k      (count pool)
            idx    (min (dec k) (long (* (unit seed [pick-salt i hop-n]) k)))]
        (nth pool idx)))))

(defn particle-pos
  "Drawn position of particle `p` at `now-ms`, in tile units: its hop position (or
   its resting flower once the hop is done) plus the idle bob. The hop uses
   ABSOLUTE timestamps and clamps progress at 1.0, so after a stretch when nothing was
   drawn every hop in flight is simply complete: no dt accumulator, nothing to catch up."
  [p now-ms]
  (let [{:keys [seed i anchor from hop-start hop-dur]} p
        now  (long now-ms)
        dur  (long (or hop-dur 0))
        base (if (and from (pos? dur) (< now (+ (long hop-start) dur)))
               (flit-pos from anchor (/ (double (- now (long hop-start))) (double dur)))
               anchor)
        [hx hy] (hover-offset seed i now)]
    [(+ (double (nth base 0)) (double hx))
     (+ (double (nth base 1)) (double hy))]))

(defn flap-frame
  "Wing frame (0 or 1) for particle `p` at `now-ms`, at `fps` flaps per second.
   The per-particle `:flap` offset is what keeps a dozen butterflies from beating
   their wings as one organism. Engine animation only steps a sheet cell's column,
   so a two-image graphic flips here instead (one line, no engine change)."
  ^long [p now-ms fps]
  (let [t (+ (long now-ms) (long (:flap p 0)))]
    (mod (quot (* t (long fps)) 1000) 2)))

;; ---------------------------------------------------------------------------
;; The pool step
;; ---------------------------------------------------------------------------

(defn- hop-duration ^long [seed i hop-n]
  (+ (long hop-min-ms) (long (* (unit seed [hop-salt i hop-n]) (long hop-span-ms)))))

(defn- rest-duration ^long [seed i hop-n]
  (+ (long rest-min-ms) (long (* (unit seed [rest-salt i hop-n]) (long rest-span-ms)))))

(defn- spawn
  "A new butterfly in slot `i`, resting on a seeded flower until its first hop."
  [i now-ms anchors seed]
  (let [i   (long i)
        now (long now-ms)]
    {:i         i
     ;; the particle's OWN stream: mixing in the spawn time decorrelates a slot's
     ;; successive occupants, so a refill does not inherit the last one's bob
     :seed      (rng/derive-seed seed spawn-salt i now)
     :anchor    (pick-anchor seed i 0 anchors nil)
     :from      nil
     :hop-start now
     :hop-dur   0
     :hop-at    (+ now (rest-duration seed i 0))
     :hop-n     0
     :flap      (long (* (unit seed [flap-salt i]) 1000))}))

(defn- start-hop
  "Launch `p` toward its next flower at `now-ms`."
  [p now-ms anchors seed]
  (let [i     (long (:i p))
        hop-n (inc (long (:hop-n p)))
        now   (long now-ms)
        from  (:anchor p)
        to    (pick-anchor seed i hop-n anchors from)
        dur   (hop-duration seed i hop-n)]
    (assoc p
           :hop-n     hop-n
           :from      from
           :anchor    (or to from)
           :hop-start now
           :hop-dur   dur
           :hop-at    (+ now dur (rest-duration seed i hop-n)))))

(defn step
  "Advance `pool` to `now-ms` against the currently visible `anchors`. Pure:
   (step pool now anchors seed) is a value function of its arguments.

   Three jobs, in order: RETIRE particles whose flower left the visible set (the
   camera panned away, or the terrain changed under them) and those from the future (an
   earlier game was loaded: they would sit until its clock caught up with them); HOP
   anyone past their :hop-at; and SPAWN into free slots up to what the flower count
   supports. The result is slot-ordered, so the draw order is stable frame to frame."
  [pool now-ms anchors seed]
  (let [now    (long now-ms)
        av     (vec anchors)
        want   (target-count (count av))
        live   (set av)
        alive  (->> pool
                    (filterv #(and (contains? live (:anchor %))
                                   (<= (long (:hop-start %)) now)))
                    (sort-by :i)
                    (take want)                       ; the cap is an invariant,
                    vec)                              ; not merely a spawn limit
        hopped (mapv (fn [p] (if (>= now (long (:hop-at p)))
                               (start-hop p now av seed)
                               p))
                     alive)
        used   (set (map :i hopped))
        free   (remove used (range (long max-particles)))
        newborn (mapv #(spawn % now av seed) (take (- want (count hopped)) free))]
    (vec (sort-by :i (into hopped newborn)))))

;; ---------------------------------------------------------------------------
;; Smoke. Same anchors-as-a-parameter idea, but a puff has NO pool at all: the
;; stream is regular, so puff n was born at n * puff-interval-ms and the live set
;; is a pure function of (origin, now-ms, seed). No atom, no spawn bookkeeping,
;; nothing to retire, and a fire that scrolls off screen and back resumes its
;; column exactly where physics says it should be.
;; ---------------------------------------------------------------------------

(def ^:private ^:const puff-interval-ms 700)   ; one puff leaves the fire this often
(def ^:private ^:const puff-life-ms    2800)   ; ...and lives this long (=> ~4 alive)
(def ^:private ^:const puff-rise
  "Tiles a puff climbs over its life. Slow enough to read as smoke rather than as
   a launched projectile."
  2.0)
(def ^:private ^:const puff-drift
  "Widest sideways wander, in tiles, reached at the top of the climb: smoke frays
   as it rises."
  0.5)
(def ^:private ^:const wind-takes
  "Seconds of wind that a puff has gone along with at the end of its life. Less than it lives:
   smoke is never as fast as the wind."
  1.1)
(def ^:private ^:const puff-max-alpha 0.42)
(def ^:private ^:const puff-fade-in
  "Life fraction spent ramping to full opacity. Short: a puff appears AT the fire,
   it does not materialize above it."
  0.12)
(def ^:private ^:const puff-scale-min  0.55)   ; draw scale at birth (graphic units)
(def ^:private ^:const puff-scale-grow 0.85)   ; ...growing by this much over a life

(defn puff-alpha
  "Opacity of a puff at life fraction `f`: a quick ramp in, then a linear fade to
   nothing. Zero outside 0..1, so an expired puff costs a multiply and no branch
   at the call site."
  ^double [^double f]
  (if (or (< f 0.0) (>= f 1.0))
    0.0
    (* (double puff-max-alpha)
       (min 1.0 (/ f (double puff-fade-in)))
       (- 1.0 f))))

(defn puff-scale
  "Draw-scale multiplier at life fraction `f`. Smoke EXPANDS as it cools, which is
   most of what separates a smoke column from a string of rising dots."
  ^double [^double f]
  (+ (double puff-scale-min) (* (double puff-scale-grow) (clamp01 f))))

(defn puff-pos
  "Position of a puff at life fraction `f`, given its `origin` (tile units, y-up)
   and its own `phase` (0..1). Rises linearly and wanders sideways on a sine whose
   AMPLITUDE grows with height, so the column frays instead of drawing a
   ruler-straight line. The `wind`, tiles a second, y-up, carries it off."
  [origin f phase [wx wy]]
  (let [f  (clamp01 (double f))
        ox (double (nth origin 0))
        oy (double (nth origin 1))]
    [(+ ox (* (double puff-drift) f
              (Math/sin (* tau (+ (double phase) (* 1.5 f)))))
        (* f (double wind-takes) (double wx)))
     (+ oy (* f (+ (double puff-rise) (* (double wind-takes) (double wy)))))]))

(defn smoke-puffs
  "The live puffs above a fire at `origin` (tile units, y-up) at
   `now-ms`, in the `wind`, oldest first, as [{:pos [x y] :alpha :scale :variant} ...]. `:variant`
   is a 0..2 index into the layer's puff sprites, seeded per puff: a column of one
   repeated silhouette reads as a chain of dots rather than as smoke.

   Derived, not simulated: puff k counted back from the current one was born
   k * puff-interval-ms ago, which makes the whole column a pure function of the
   clock. `seed` should be per-emitter (mix the building id in), so two fires on
   screen do not smoke in lockstep."
  [origin now-ms seed wind]
  (let [now      (long now-ms)
        interval (long puff-interval-ms)
        life     (double puff-life-ms)
        n        (quot now interval)
        oldest   (long (Math/ceil (/ life (double interval))))]
    (into []
          (keep (fn [k]
                  (let [k     (long k)
                        idx   (- n k)
                        age   (- now (* idx interval))
                        f     (/ (double age) life)
                        alpha (puff-alpha f)]
                    (when (pos? alpha)
                      {:pos     (puff-pos origin f (unit seed [puff-salt idx]) wind)
                       :alpha   alpha
                       :scale   (puff-scale f)
                       :variant (long (* (unit seed [puff-salt idx 1]) 3))}))))
          (range oldest -1 -1))))
