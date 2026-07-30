(ns sim.worldgen
  "Procedural map generation -- the GAME layer. Composes a pipeline of pure
   `state -> state` passes over the gridnoise core. Two phases:
     - terrain phase: passes that write ONLY the cell grid (here: base-pass)
     - detail phase:  a 'fat pass' (scatter-pass) that reads finished terrain
                      and scatters entities (trees + haulable items)

   state = {:world <world> :seed <long> :opts <map> :reachable <set-or-nil>}

   Determinism: the terrain phase seeds gridnoise via the master seed; the
   detail phase derives its own java.util.Random from seed + offset, so passes
   are order-insensitive (see the spec's Determinism section)."
  (:require
   [gridnoise.noise :as noise]
   [gridnoise.grid  :as grid]
   [sim.defs        :as defs]
   [sim.rng         :as rng]
   [sim.tile        :as tile]
   [sim.roof        :as roof]
   [sim.entity      :as entity]))

(set! *warn-on-reflection* true)

(def default-opts
  "Tuning knobs. Override any via the opts arg to `generate`."
  {:width 160 :height 160 :seed 12345
   ;; lower freq -> larger, more coherent landmasses (mountain ranges, lakes) on
   ;; the bigger map, not fine scatter.
   :freq 0.06 :octaves 4 :persistence 0.5
   ;; terrain thresholds. Elevation drives water (low) and MOUNTAIN ROCK (high,
   ;; :stone, impassable, mineable); moisture splits the mid band into gravel/dirt/
   ;; grass, tuned so GRASS dominates (the green space trees grow in) with dirt and
   ;; rocky-gravel as accents. :clearing-radius carves a guaranteed-open disc at map
   ;; center so colonists never spawn boxed in by rock/water (connectivity guard).
   :water-level 0.30 :mountain-level 0.62 :moist-low 0.34 :moist-high 0.46
   :clearing-radius 7
   ;; detail-phase densities -- scaled for the 160x160 default (~5x the old 80x60
   ;; area) so the bigger map doesn't feel barren (tree placement is still capped by
   ;; spaced grass). wood/stone scatter as STACKS (one pile = :*-stack units), so a
   ;; single haul can fill a wall's bill, not one tedious trip per unit.
   :tree-count 200 :tree-spacing 2 :wood-count 50 :food-count 60 :stone-count 40
   ;; sunflowers: the taller-than-one-tile flora, scattered thinly so the depth
   ;; sort has something to prove itself against on a fresh map. Same :kind :tree
   ;; as an oak, so they respect the same spacing and self-seed the same way.
   :sunflower-count 60
   :wood-stack 6 :stone-stack 8})

;; --- terrain phase -------------------------------------------------------

(defn classify
  "Map an elevation + moisture sample to a terrain keyword. Elevation gates the
   extremes (low = :water, high = :stone mountain rock, impassable + mineable);
   moisture splits the passable mid band into gravel/dirt/grass. Because :stone is
   impassable, mountains can fragment the open map, so the pipeline carves an open
   spawn clearing (clearing-pass) as the connectivity guard."
  [^double elev ^double moist {:keys [water-level mountain-level moist-low moist-high]}]
  (cond
    (< elev water-level)              :water
    (>= elev (double mountain-level)) :stone
    (< moist moist-low)               :gravel
    (< moist moist-high)              :dirt
    :else                             :grass))

(defn build-terrain-grid
  "Pure: produce the game grid {:width :height :tiles [...]} from noise.
   Uses gridnoise to make the shape, then renames :cells -> :tiles for the
   game world (the only naming bridge between core and game)."
  [seed {:keys [width height freq octaves persistence] :as opts}]
  (let [elev  (noise/field {:seed (+ (long seed) 1) :freq freq
                            :octaves octaves :persistence persistence})
        moist (noise/field {:seed (+ (long seed) 2) :freq freq
                            :octaves octaves :persistence persistence})
        g     (grid/generate width height
                             (fn [x y] (classify (elev x y) (moist x y) opts)))]
    {:width width :height height :tiles (:cells g)}))

(defn base-pass
  "Terrain phase: write the cell grid from noise. Reads/writes only :world's
   :grid, nothing entity-related. Invokes (:on-phase opts) with :terrain
   before starting if present — the optional progress hook the screens layer
   uses for phase-by-phase reporting."
  [state]
  (when-let [cb (:on-phase (:opts state))] (cb :terrain))
  (assoc-in state [:world :grid]
            (build-terrain-grid (:seed state) (:opts state))))

(defn clearing-pass
  "Connectivity guard (terrain phase): carve a guaranteed-OPEN clearing at map
   center so colonists always land on passable ground, mountains/water can never
   box in the spawn. Sets a radius `:clearing-radius` disc of cells around center to
   :grass. Pure state -> state, writes only :grid. Runs after base-pass (so it
   overrides whatever terrain the noise put at center) and before scatter-pass (so
   trees/items can decorate the cleared ground)."
  [state]
  (let [{:keys [width height] :as grid} (:grid (:world state))
        r  (long (:clearing-radius (:opts state) 6))
        cx (quot (long width) 2) cy (quot (long height) 2)
        cells (for [dy (range (- r) (inc r)) dx (range (- r) (inc r))
                    :let [x (+ cx (long dx)) y (+ cy (long dy))]
                    :when (and (<= (+ (* dx dx) (* dy dy)) (* r r))
                               (tile/in-bounds? width height x y))]
                [x y])
        grid' (reduce (fn [g [x y]] (tile/set-tile g x y :grass)) grid cells)]
    (assoc-in state [:world :grid] grid')))

;; --- detail phase (the "fat pass" -- composed of lean helpers) -----------

(defn- chebyshev ^long [[ax ay] [bx by]]
  (max (Math/abs (long (- ax bx))) (Math/abs (long (- ay by)))))

(defn- shuffle-with
  "Deterministic Fisher-Yates using a seeded java.util.Random."
  [^java.util.Random rng coll]
  (let [arr (object-array coll)]
    (loop [i (dec (alength arr))]
      (if (pos? i)
        (let [j   (.nextInt rng (inc i))
              tmp (aget arr i)]
          (aset arr i (aget arr j))
          (aset arr j tmp)
          (recur (dec i)))
        (vec arr)))))

(defn- tiles-of
  "All [x y] coords whose terrain == kind, row-major (deterministic order)."
  [grid kind]
  (vec (for [y (range (:height grid)) x (range (:width grid))
             :when (= kind (tile/tile-at grid x y))]
         [x y])))

(defn- rejection-sample
  "Greedily pick up to n coords from candidates such that each accepted coord
   is >= min-dist (Chebyshev) from every other accepted coord. Deterministic
   given rng."
  [rng candidates n min-dist]
  (reduce (fn [acc c]
            (if (>= (count acc) n)
              acc
              (if (every? #(>= (chebyshev c %) min-dist) acc)
                (conj acc c)
                acc)))
          []
          (shuffle-with rng candidates)))

(defn scatter-pass
  "Detail phase: read the finished terrain and decorate it. Trees on grass
   (spaced), wood near trees, food on grass, stone on gravel. Derives its own
   Random so it's independent of any other pass's draws. Invokes
   (:on-phase opts) with :detail before starting if present."
  [state]
  (when-let [cb (:on-phase (:opts state))] (cb :detail))
  (let [world (:world state)
        grid  (:grid world)
        opts  (:opts state)
        rng   (java.util.Random. (+ (long (:seed state)) 1000))
        grass (tiles-of grid :grass)
        trees (rejection-sample rng grass (:tree-count opts) (:tree-spacing opts))
        ;; place trees
        world (reduce (fn [w pos] (entity/add-entity w (entity/make-tree pos)))
                      world trees)
        ;; wood on a passable neighbor of the first N trees
        world (reduce (fn [w [tx ty]]
                        (if-let [spot (->> (tile/neighbors-8 grid tx ty)
                                           (filter (fn [[nx ny]]
                                                     (tile/passable?
                                                      (tile/tile-at grid nx ny))))
                                           first)]
                          (entity/add-entity w (entity/make-item :wood spot (:wood-stack opts)))
                          w))
                      world (take (:wood-count opts) trees))
        ;; food on grass (reuse a fresh deterministic shuffle of grass)
        food  (take (:food-count opts) (shuffle-with rng grass))
        world (reduce (fn [w pos] (entity/add-entity w (entity/make-item :food pos)))
                      world food)
        ;; stone on gravel (a later plan retargets this to rock adjacency)
        gravel (tiles-of grid :gravel)
        stone  (take (:stone-count opts) (shuffle-with rng gravel))
        world  (reduce (fn [w pos] (entity/add-entity w (entity/make-item :stone pos (:stone-stack opts))))
                       world stone)
        ;; sunflowers LAST, so every draw above keeps the rng sequence it always
        ;; had (adding flora cannot move an existing tree or item). Spacing is
        ;; enforced against the trees too, not just against each other, since both
        ;; are :kind :tree and share the map's flora spacing rule.
        spacing (:tree-spacing opts)
        flora   (->> (rejection-sample rng grass (:sunflower-count opts 0) spacing)
                     (remove (fn [c] (some #(< (chebyshev c %) (long spacing)) trees))))
        world   (reduce (fn [w pos] (entity/add-entity w (entity/make-flora :sunflower pos)))
                        world flora)]
    (assoc state :world world)))

(defn roof-pass
  "Roof phase: seed the world's :roof-grid with :thick over every opaque rock
   cell (overhead mountain), so a freshly-generated mountain reads INDOORS and a
   mined-out interior stays roofed (the roof persists when the rock below is dug
   out). Runs AFTER the terrain phase has settled. Reads/writes only :world."
  [state]
  (assoc-in state [:world :roof-grid] (roof/from-grid (:grid (:world state)))))

(defn name-pass
  "Detail phase: christen the colony. A seeded pick from the :colony name pool
   (names.edn) via the pure sim.rng stream (salt 2000, clear of scatter-pass's
   +1000 Random), so the same seed founds the same-named settlement. A missing
   pool keeps initial-world's default name: content degrades, never crashes."
  [state]
  (let [pool   (:names (defs/name-pool :colony))
        [nm _] (rng/pick (+ (long (:seed state)) 2000) pool)]
    (cond-> state nm (assoc-in [:world :colony-name] nm))))

;; --- pipeline ------------------------------------------------------------

(defn init-state
  "Build the initial pipeline state. Seed resolution: opts :seed, else the
   world's :rng-seed, else the default. The resolved seed is CAPTURED back into
   the world's :rng-seed, so the generated world's sim-time RNG and its terrain
   share one seed (previously decoupled: the world kept initial-world's stale
   default). Resolution reads the INPUT world's :rng-seed, so the capture is not
   self-referential."
  [world opts]
  (let [seed (or (:seed opts) (:rng-seed world) (:seed default-opts))
        opts (merge default-opts opts {:seed seed})]
    {:world (assoc world :rng-seed (long seed)) :seed (long seed) :opts opts :reachable nil}))

(def default-pipeline
  "Ordered vector of passes: terrain phase (base-pass writes noise terrain,
   clearing-pass carves the open spawn) then detail phase (scatter-pass adds
   entities). The pipeline is DATA -- add/remove/reorder by editing this vector, or
   override per-call with the :passes opt."
  [base-pass clearing-pass scatter-pass roof-pass name-pass])

(defn generate
  "Pure: (world opts) -> world'. Runs the pipeline (or opts :passes) by
   reducing each pass over the initial state."
  ([world] (generate world {}))
  ([world opts]
   (let [passes (:passes opts default-pipeline)]
     (:world (reduce (fn [s pass] (pass s)) (init-state world opts) passes)))))
