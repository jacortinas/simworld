(ns sim.render.cull
  "Pure viewport-culling + level-of-detail helpers for the render layers.

   The terrain layer is O(cells), so on a large map it must draw ONLY the cells the
   camera can see (cull), and it must skip per-tile DETAIL sprites once a tile
   shrinks below a few on-screen pixels (LOD): a 2-3px textured sprite is wasted
   work and invisible anyway, so at extreme zoom-out we draw just the base color
   quads. Culling wins when zoomed IN (few cells on screen); LOD wins when zoomed
   OUT (whole map on screen, but no sub-pixel detail). All pure + headless-tested;
   the layers are dumb consumers of `visible-bounds` and `detail?`.")

(set! *warn-on-reflection* true)

(defn tile-screen-px
  "On-screen pixels per tile at this camera `zoom`. OrthographicCamera semantics: a
   LARGER zoom shows more world, so each tile is SMALLER on screen. tile-size / zoom."
  ^double [zoom tile-size]
  (/ (double tile-size) (double zoom)))

(defn cell-count
  "Number of cells in the inclusive [x0 y0 x1 y1] bounds (how much terrain is on
   screen, the real driver of draw cost, independent of display resolution)."
  ^long [[x0 y0 x1 y1]]
  (* (inc (- (long x1) (long x0)))
     (inc (- (long y1) (long y0)))))

(def ^:const ^:private detail-cell-budget
  "Draw per-tile DETAIL sprites only while fewer than this many cells are visible
   (i.e. zoomed in). The sprites are the expensive textured draws, so capping them
   by on-screen count keeps panning smooth at any zoom/viewport."
  4000)

(def ^:const ^:private quad-budget
  "Target ceiling on base-color quads per frame. When more cells than this are
   visible, terrain draws in NxN blocks (block-size) so the cheap quads stay bounded
   too, the LOD that keeps far zoom-out fast."
  8000)

(defn detail?
  "Should per-tile DETAIL sprites be drawn for these visible `bounds`? Only when few
   enough cells are on screen that the textured draws stay cheap (zoomed in)."
  [bounds]
  (< (cell-count bounds) (long detail-cell-budget)))

(defn block-size
  "Terrain-draw block edge (in cells) for these visible `bounds`: 1 when zoomed in
   (per-cell), growing so the drawn quad count stays near `quad-budget` when zoomed
   out. ceil(sqrt(cells / budget)), floored at 1. A block draws as ONE color quad
   sampling its corner cell, invisible loss at far zoom."
  ^long [bounds]
  (max 1 (long (Math/ceil (Math/sqrt (/ (double (cell-count bounds)) (double quad-budget)))))))

(defn visible-bounds
  "Inclusive [x0 y0 x1 y1] TILE range the camera can see, clamped to the grid, with
   a 1-tile margin so edge tiles don't pop in/out. `camera` is {:x :y :zoom} (world
   center + zoom); `vw`/`vh` are the viewport size in pixels; `tile-size` is pixels
   per tile at zoom 1; `gw`/`gh` are the grid dimensions.

   The visible world rect is cx +/- vw*zoom/2 by cy +/- vh*zoom/2. Tile x =
   floor(worldx / ts). The layers draw tile y at world py = (gh-1-y)*ts, so the
   visible y TILE range INVERTS the world-y range (high world-y -> low tile-y)."
  [{:keys [x y zoom]} vw vh tile-size gw gh]
  (let [ts  (double tile-size)
        z   (double zoom)
        hw  (/ (* (double vw) z) 2.0)
        hh  (/ (* (double vh) z) 2.0)
        wx0 (- (double x) hw) wx1 (+ (double x) hw)
        wy0 (- (double y) hh) wy1 (+ (double y) hh)
        gw  (long gw) gh (long gh)
        cx  (fn [v] (max 0 (min (dec gw) (long v))))
        cy  (fn [v] (max 0 (min (dec gh) (long v))))
        fx0 (long (Math/floor (/ wx0 ts)))
        fx1 (long (Math/floor (/ wx1 ts)))
        fy0 (long (Math/floor (/ wy0 ts)))
        fy1 (long (Math/floor (/ wy1 ts)))]
    [(cx (dec fx0))
     (cy (dec (- (dec gh) fy1)))
     (cx (inc fx1))
     (cy (inc (- (dec gh) fy0)))]))

(defn in-bounds?
  "Is cell [x y] within the inclusive [x0 y0 x1 y1] bounds? (For entity-layer culling
   once entity counts justify it.)"
  [[x0 y0 x1 y1] [x y]]
  (and (<= (long x0) (long x) (long x1))
       (<= (long y0) (long y) (long y1))))
