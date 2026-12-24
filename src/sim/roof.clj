(ns sim.roof
  "Roofs: what is overhead, cell by cell. Whether a cell is INDOORS takes a whole room and
   is sim.rooms' question; what falls from the sky, and what grows, asks about the one cell.

   Unlike fog/regions/pathgrid (PURE projections of the grid), the roof grid is
   AUTHORITATIVE, STORED world state. Mining a :stone cell turns the terrain
   passable but leaves the thick roof overhead, so roof state deliberately
   DIVERGES from terrain the moment you mine. It is player-altered persistent
   state (the sim.fog `revealed`-mask reasoning), so it cannot be derived. It
   lives in the world under :roof-grid and saves with it.

   Per-cell values:
     nil    open to the sky
     :thin  built by colonists, or thin rock near the edge of a mountain
     :thick overhead mountain, deep inside one

   The grid mirrors sim.tile's {:width :height :cells} shape and linear index, so
   it nippy-saves as plain data and a future array migration keeps the indexing.
   Depends only on sim.tile."
  (:require
   [sim.tile :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Construction
;; ---------------------------------------------------------------------------

(defn make-roof-grid
  "An all-open (nil) roof grid of the given dimensions (mirrors tile/make-grid)."
  [^long width ^long height]
  {:width  width
   :height height
   :cells  (vec (repeat (* width height) nil))})

(defn from-grid
  "A roof grid for a TERRAIN grid of which nothing more is known: :thick over every opaque
   cell, nil elsewhere. (World generation goes by how deep in the mountain a cell is.)"
  [{:keys [width height tiles] :as _terrain-grid}]
  {:width  width
   :height height
   :cells  (mapv (fn [t] (when (tile/opaque? t) :thick)) tiles)})

;; ---------------------------------------------------------------------------
;; Cell access (mirrors sim.tile tile-at / set-tile)
;; ---------------------------------------------------------------------------

(defn roof-at
  "Roof value (nil | :thin | :thick) at (x, y); nil out of bounds (open sky)."
  [{:keys [width height cells] :as _roof-grid} x y]
  (when (tile/in-bounds? width height x y)
    (nth cells (tile/idx width x y))))

(defn set-roof
  "Return a new roof grid with (x, y) set to `v` (nil | :thin | :thick).
   Out-of-bounds writes are silently ignored (mirrors tile/set-tile)."
  [{:keys [width height cells] :as grid} x y v]
  (if (tile/in-bounds? width height x y)
    (assoc grid :cells (assoc cells (tile/idx width x y) v))
    grid))

;; ---------------------------------------------------------------------------
;; World-level queries + mutators
;; ---------------------------------------------------------------------------

(defn ensure-grid
  "World with a :roof-grid present: seed :thick from the terrain grid when absent
   (a world or save that predates roofs), else leave it. Idempotent."
  [world]
  (if (:roof-grid world)
    world
    (assoc world :roof-grid (from-grid (:grid world)))))

(defn roofed?
  "True iff (x, y) is under any roof (thin or thick) in `world`. False when the
   world has no roof grid (pre-roof world) or the cell is out of bounds."
  [world x y]
  (boolean (some-> (:roof-grid world) (roof-at x y))))

(defn set-roof-in
  "World with the roof grid's (x, y) cell set to `v`. The world-threading mutator
   the :build-roof job and collapse logic use."
  [world x y v]
  (update world :roof-grid set-roof x y v))
