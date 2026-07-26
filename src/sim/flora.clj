(ns sim.flora
  "Tree growth + propagation: the renewable SUPPLY half of the wood loop.

   A tree carries a :growth 0.0-1.0 (sim.entity/make-tree). On its staggered rare
   bucket (RimWorld's plant ticking model), `grow-trees-system` MATURES immature
   trees toward 1.0 and lets MATURE trees occasionally self-seed a sapling on a
   nearby empty GRASS cell (green space), so a chopped forest regrows on its own.

   Determinism: every random choice derives a per-(seed, clock, tree-id) stream
   via sim.rng/derive-seed (never a global mutable RNG), so the forest's evolution
   is a pure function of (world): bit-identical per seed and independent of the
   order due trees are visited. A sprout-cell collision between two trees in one
   tick is resolved by id (lower id sprouts first), so even the propagation is
   order-free, the discipline the parallel tick needs."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.rng    :as rng]
   [sim.tile   :as tile]))

(set! *warn-on-reflection* true)

(defn mature?
  "Is the tree fully grown (ready to self-seed and to yield full wood)?"
  [tree]
  (>= (double (:growth tree 1.0)) 1.0))

(defn grown-growth
  "The tree's :growth advanced one rare tick toward 1.0 by its def's :growth-rate
   (capped at 1.0). Pure."
  ^double [tree]
  (let [rate (double (:growth-rate (defs/thing (:def tree)) 0.0))]
    (min 1.0 (+ (double (:growth tree 1.0)) rate))))

(defn- tree-cells
  "Set of every tree's cell. Threaded through a system run so a just-sprouted
   sapling both blocks and crowds later sprouts this tick."
  [world]
  (set (map :pos (entity/trees world))))

(defn- building-cells
  "Set of every building footprint cell (static during a system run). A sprout
   must avoid these too. Items/pawns may share a tree's cell, so they do NOT block."
  [world]
  (into #{} (mapcat entity/footprint) (entity/buildings world)))

(defn nearby-tree-count
  "How many trees (cells in `tcells`) lie within Chebyshev `radius` of `pos`,
   excluding `pos` itself. The crowd metric: a tree stops self-seeding once its
   neighborhood is this dense, so a forest fills in to a cap rather than packing."
  [tcells [x y] radius]
  (let [x (long x) y (long y) r (long radius)]
    (count (for [dx (range (- r) (inc r))
                 dy (range (- r) (inc r))
                 :let [c [(+ x dx) (+ y dy)]]
                 :when (and (not (and (zero? dx) (zero? dy))) (tcells c))]
             c))))

(defn grass-cells-near
  "Empty GRASS cells within Chebyshev `radius` of `pos` (excluding `pos` itself)
   that no tree/building occupies, given the precomputed `occupied` set, the
   green space a sapling may sprout into. Returns a vector in a fixed scan order
   (so a seeded pick is reproducible)."
  [world occupied pos radius]
  (let [{:keys [width height] :as grid} (:grid world)
        [x y] pos
        x (long x) y (long y) r (long radius)]
    (vec
     (for [dx (range (- r) (inc r))
           dy (range (- r) (inc r))
           :let [nx (+ x dx) ny (+ y dy) c [nx ny]]
           :when (and (not (and (zero? dx) (zero? dy)))
                      (tile/in-bounds? width height nx ny)
                      (= :grass (tile/tile-at grid nx ny))
                      (not (occupied c)))]
       c))))

(defn- step-tree
  "Returns a reducer (over `[world tcells]`, closing over the static building
   cells `bcells`) that advances one due tree by one rare tick: an immature tree
   MATURES (its :growth climbs by :growth-rate); a mature tree may self-seed, with
   seeded probability :reproduce-chance, a sapling on a nearby empty grass cell
   (:sprout-growth start), UNLESS its neighborhood already holds :crowd-limit trees
   within :reproduce-radius (then it holds, keeping the forest from packing). The
   roll and the cell come from one per-(seed, clock, tree-id) stream, so the choice
   is independent of visit order. Returns [world' tcells']."
  [bcells]
  (fn [[world tcells] tree]
    (let [tid (:id tree)]
      (if-not (mature? tree)
        [(entity/update-entity world tid assoc :growth (grown-growth tree)) tcells]
        (let [d        (defs/thing (:def tree))
              chance   (double (:reproduce-chance d 0.0))
              radius   (long (:reproduce-radius d 1))
              crowd    (long (:crowd-limit d Long/MAX_VALUE))
              sprout-g (double (:sprout-growth d 0.05))
              seed     (rng/derive-seed (:rng-seed world 0) (:clock world 0) tid)
              [roll s] (rng/next-double seed)]
          (if (or (>= roll chance)
                  (>= (nearby-tree-count tcells (:pos tree) radius) crowd))
            [world tcells]
            (let [cells    (grass-cells-near world (into bcells tcells) (:pos tree) radius)
                  [cell _] (rng/pick s cells)]
              (if cell
                ;; a sprout is the PARENT's species (:def), not a hardcoded oak:
                ;; sunflowers seed sunflowers.
                [(entity/add-entity world (entity/make-flora (:def tree) cell sprout-g))
                 (conj tcells cell)]
                [world tcells]))))))))

(defn grow-trees-system
  "Rare-band system: mature + propagate the trees in this tick's rare bucket.
   `due` is the rare bucket's entities; we keep only trees and step them in id
   order, threading [world tcells] so a just-sprouted sapling both BLOCKS and
   CROWDS later sprouts this tick. The id ordering makes the result independent of
   bucket-set iteration order. New saplings are NOT in `due`, so they wait their
   own bucket."
  [world due]
  (let [trees (->> due (filter #(= :tree (:kind %))) (sort-by :id))
        step  (step-tree (building-cells world))]
    (first (reduce step [world (tree-cells world)] trees))))
