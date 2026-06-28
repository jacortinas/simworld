(ns sim.roof
  "Roofs: the per-cell overhead layer that decides INDOORS vs OUTDOORS.

   Unlike fog/regions/pathgrid (PURE projections of the grid), the roof grid is
   AUTHORITATIVE, STORED world state. Mining a :stone cell turns the terrain
   passable but leaves the thick roof overhead, so roof state deliberately
   DIVERGES from terrain the moment you mine. It is player-altered persistent
   state (the sim.fog `revealed`-mask reasoning), so it cannot be derived. It
   lives in the world under :roof-grid and saves with it.

   Per-cell values:
     nil    open to sky          -> OUTDOORS
     :thin  constructed roof      (pawn-built; needs support; collapses)
     :thick overhead mountain     (seeded from natural rock; heavy)

   The grid mirrors sim.tile's {:width :height :cells} shape and linear index, so
   it nippy-saves as plain data and a future array migration keeps the indexing.
   `indoors?` is the public shelter signal: it SUPERSEDES sim.rooms/enclosed? for
   weather/temperature (rooms stays the room-grouping concept, this is per-cell
   shelter). Depends only on sim.tile."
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
  "Seed a roof grid from a TERRAIN grid: :thick over every opaque cell (natural
   rock = overhead mountain), nil elsewhere. The worldgen hook that makes
   mountains read indoors. Same dimensions and linear index as the terrain grid."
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

(defn indoors?
  "True iff (x, y) is sheltered (roofed). The public indoor/outdoor signal that
   supersedes the wall-based sim.rooms/enclosed? for weather/temperature."
  [world x y]
  (roofed? world x y))

(defn outdoors?
  "True iff (x, y) is in-bounds (per the terrain grid) and NOT roofed (open to
   sky). False out of bounds, there is no cell there to be outdoors at."
  [world x y]
  (let [{:keys [width height]} (:grid world)]
    (and (tile/in-bounds? width height x y)
         (not (roofed? world x y)))))

(defn set-roof-in
  "World with the roof grid's (x, y) cell set to `v`. The world-threading mutator
   the :build-roof job and collapse logic use."
  [world x y v]
  (update world :roof-grid set-roof x y v))
