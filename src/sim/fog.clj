(ns sim.fog
  "Rock fog of war: RimWorld's mountain model. The SOLID interior of natural rock
   is hidden until mining exposes it.

   A cell is FOGGED iff it is opaque rock AND every 8-neighbor is also opaque, i.e.
   it is interior rock with no exposed face. Open ground is always visible; the
   exposed rock FACE (a rock cell touching any non-opaque cell) is visible. Because
   this is a PURE function of the terrain grid, mining a cell to open floor flips
   its formerly-buried neighbors to exposed on the very next frame -- the
   reveal-as-you-dig behavior falls out with NO stored fog state and NO flood fill.

   Mirrors sim.pathgrid / sim.regions: a derived projection of the grid, never in
   the world and never saved. It cannot go stale because sim.tile/set-tile returns
   a fresh grid, so the only input changes identity exactly when terrain changes.

   Off-map reads as solid, so a mountain that runs to the map border stays fogged
   there: there is no 'outside' vantage to see the rock face from.

   Depends ONLY on sim.tile (vision opacity is a terrain property), no entity or
   world coupling."
  (:require
   [sim.tile :as tile]))

(set! *warn-on-reflection* true)

(defn- solid?
  "Is (x,y) opaque (vision-blocking) rock? Off-map counts as solid (see ns doc).
   No primitive arg hints: 5 args would exceed the 4-arg primitive-fn cap, so the
   longs are coerced in the body (see CLAUDE.md)."
  [grid width height x y]
  (let [width (long width) height (long height) x (long x) y (long y)]
    (if (tile/in-bounds? width height x y)
      (tile/opaque? (tile/tile-at grid x y))
      true)))

(def ^:private deltas
  "The 8 neighbor offsets (corner-inclusive), so a diagonal open cell still exposes
   the rock face it touches, matching the spatial layer's 8-direction adjacency."
  [[-1 -1] [0 -1] [1 -1] [-1 0] [1 0] [-1 1] [0 1] [1 1]])

(defn- exposed?
  "Does opaque cell (x,y) have at least one non-solid (open) 8-neighbor? Such a cell
   is a visible rock FACE, not fogged interior. Longs coerced in-body (5-arg cap)."
  [grid width height x y]
  (let [x (long x) y (long y)]
    (boolean
     (some (fn [[dx dy]]
             (not (solid? grid width height (+ x (long dx)) (+ y (long dy)))))
           deltas))))

(defn fogged?
  "Is cell (x,y) hidden by rock fog? True iff it is opaque rock with NO open
   8-neighbor (buried interior). Open ground and exposed rock faces are visible
   (false); out-of-bounds is not fogged (nothing to draw). Pure."
  [grid x y]
  (let [{:keys [width height]} grid
        width (long width) height (long height)
        x (long x) y (long y)]
    (and (tile/in-bounds? width height x y)
         (solid? grid width height x y)
         (not (exposed? grid width height x y)))))
