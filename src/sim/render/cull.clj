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
  "Number of cells in the inclusive [x0 y0 x1 y1] bounds (the actual draw set after
   clamping to the grid). NOT used for the LOD decision, that uses nominal-cells, so
   it stays pan-stable, see below."
  ^long [[x0 y0 x1 y1]]
  (* (inc (- (long x1) (long x0)))
     (inc (- (long y1) (long y0)))))

(defn nominal-cells
  "Pan-INVARIANT estimate of how many cells are on screen, from zoom + viewport
   ONLY (not the clamped visible-bounds, which gain/lose a row as you pan across a
   tile boundary and would make the LOD decision oscillate). Constant during a pan;
   changes only when you zoom, so detail/block don't flicker while you move."
  ^long [zoom vw vh tile-size]
  (let [ts (double tile-size)]
    (* (long (Math/ceil (/ (* (double vw) (double zoom)) ts)))
       (long (Math/ceil (/ (* (double vh) (double zoom)) ts))))))

(def ^:const ^:private detail-on-cells
  "At/below this many (nominal) cells, terrain detail sprites are ON (zoomed in)."
  4000)
(def ^:const ^:private detail-off-cells
  "At/above this many (nominal) cells, detail sprites are OFF. BETWEEN the two is a
   sticky dead band (hysteresis): a small zoom wobble can't flip detail back and
   forth, killing the high/low-detail jitter at the threshold."
  5500)

(def ^:const ^:private quad-budget
  "Target ceiling on base-color quads per frame. Above it, terrain draws in NxN
   blocks (block-size) so the cheap quads stay bounded when zoomed far out."
  8000)

(defn detail-decide
  "Hysteresis LOD decision: detail ON at/below detail-on-cells, OFF at/above
   detail-off-cells, else keep `prev?` (sticky, the dead band). Pure; the caller
   threads prev? through a per-frame atom. Fed by nominal-cells (pan-invariant), the
   result is stable while panning and only a deliberate zoom across the band can
   change it, once, not a flip-flop."
  [nominal prev?]
  (cond
    (<= (long nominal) (long detail-on-cells))  true
    (>= (long nominal) (long detail-off-cells)) false
    :else (boolean prev?)))

(defn block-size
  "Terrain-draw block edge (in cells) for `nominal` visible cells: 1 when zoomed in,
   growing so the drawn quad count stays near quad-budget when zoomed out.
   ceil(sqrt(nominal / budget)), floored at 1. Pan-invariant (takes nominal), so the
   block size doesn't change as you pan. A block draws as ONE color quad sampling its
   corner cell, invisible loss at far zoom."
  ^long [nominal]
  (max 1 (long (Math/ceil (Math/sqrt (/ (double nominal) (double quad-budget)))))))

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

(defn visible-world-rect
  "World-PIXEL rect [x y w h] the camera can see: the bottom-left corner plus the
   viewport's world size at this zoom. `camera` is {:x :y :zoom} (world center),
   `vw`/`vh` the viewport in pixels.

   Deliberately UNCLAMPED to the grid, unlike visible-bounds: a full-viewport quad
   (the day/night tint) must cover the screen even where the camera overhangs the
   map edge, so a clamped rect would leave an un-tinted margin. Callers that index
   cells want visible-bounds; callers that paint the screen want this."
  [{:keys [x y zoom]} vw vh]
  (let [z (double zoom)
        w (* (double vw) z)
        h (* (double vh) z)]
    [(- (double x) (/ w 2.0))
     (- (double y) (/ h 2.0))
     w h]))

(defn in-bounds?
  "Is cell [x y] within the inclusive [x0 y0 x1 y1] bounds? (For entity-layer culling
   once entity counts justify it.)"
  [[x0 y0 x1 y1] [x y]]
  (and (<= (long x0) (long x) (long x1))
       (<= (long y0) (long y) (long y1))))
