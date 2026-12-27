(ns sim.render.layers.terrain
  "Terrain layer: per tile, a base color quad (the terrain's :color, varied by
   sim.render.ground) then the detail sprite on top, resolved through the terrain
   def's :graphic: sparse marks that let the base show for open ground, a joined
   face for walls. Rock is not here: this paints the ground it stands on, and
   sim.render.layers.rock goes on top. Each cell picks its own variant by position.

   TWO PATHS, chosen by the caller's cull inputs:

   - CELL path (`detail?` and block 1, which is what everything that is kept passes):
     three sub-passes over the visible rect, base quads, then edge fringes, then
     detail sprites. The order is the point: a fringe must sit over the flat
     ground of BOTH cells it spans but under the sprites, otherwise it smears the
     art it is supposed to be hiding the seam beneath.
   - BLOCK path (the zoomed-out LOD of the retired live path): one flat quad per
     block sampling its corner cell, no jitter (a block-wide brightness sampled
     from one cell would flicker as you pan), no fringes, no sprites.

   Ground decoration (jitter, fringes, clutter) is expensive per cell and free
   per frame: it is baked once into sim.render.terrain-cache's FrameBuffer and
   blitted as one quad thereafter."
  (:require
   [sim.tile :as tile]
   [sim.defs :as defs]
   [sim.render.graphic :as graphic]
   [sim.render.ground  :as ground]
   [sim.render.sprites :as sprites]
   [sim.render.walls   :as walls])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(defn- draw-cells
  "The zoomed-in path: three sub-passes over the inclusive rect [x0 y0 x1 y1].
   The bounds are re-bound to longs in the body rather than hinted in the arg
   list: primitive-hinted fns cap at 4 args (see CLAUDE.md)."
  [world ^SpriteBatch batch tile-size ^Texture pixel x0 y0 x1 y1]
  (let [ts     (long tile-size)
        x0     (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        grid   (:grid world)
        height (long (:height grid))
        seed   (ground/ground-seed world)
        white  (TextureRegion. pixel)
        ;; the tint of terrain `t` at grid CORNER (cx, cy). Cells share corners, so
        ;; the color runs on from one to the next.
        tint   (memoize
                (fn [t cx cy]
                  (ground/jitter-color seed cx cy (tile/terrain-color t)
                                       (boolean (:mottle? (defs/terrain t))))))
        ;; grid y runs down the screen: a cell's bottom corners are at y + 1
        shades (fn [t ^long x ^long y]
                 [(tint t x (inc y)) (tint t x y) (tint t (inc x) y) (tint t (inc x) (inc y))])
        anchor (fn [^long x ^long y] [(* x ts) (* (- height y 1) ts)])]
    ;; 1. base quads
    (doseq [y (range y0 (inc y1))
            x (range x0 (inc x1))
            :let [[px py] (anchor x y)]]
      (sprites/draw-shaded! batch white px py ts (shades (ground/surface grid x y) x y)))
    ;; 2. ragged fringes, where a higher-priority terrain creeps over a lower one
    ;;    (sim.render.ground/blend-edges decides where)
    (doseq [y (range y0 (inc y1))
            x (range x0 (inc x1))
            {:keys [dir terrain]} (ground/blend-edges grid x y)
            :let [[mask row] (ground/masks dir)
                  variant (rem (graphic/cell-seed x y) 4)
                  region  (sprites/graphic-region (defs/graphic mask) {:index (+ (* 4 (long row)) variant)})
                  [px py] (anchor x y)]
            :when region]
      (sprites/draw-shaded! batch region px py ts (shades terrain x y)))
    (.setColor batch Color/WHITE)
    ;; 3. detail sprites last, never smeared by a fringe
    (doseq [y (range y0 (inc y1))
            x (range x0 (inc x1))]
      (let [t (ground/surface grid x y)]
        ;; joins look one cell out and read the GRID only: a built wall does not
        ;; repaint the ground, so the ground must not depend on it
        (sprites/draw-graphic! batch (:graphic (defs/terrain t)) (anchor x y) ts
                               {:seed  (graphic/cell-seed x y)
                                :links (when (walls/joins? (:graphic (defs/terrain t)))
                                         (walls/ground-links grid x y))})))))

(defn- draw-blocks
  "The zoomed-out LOD path: one flat quad per `b`-by-`b` block, sampling the
   block's corner cell. No per-cell decoration (see the ns docstring)."
  [world ^SpriteBatch batch tile-size ^Texture pixel x0 y0 x1 y1 block]
  (let [ts     (long tile-size)
        b      (long block)
        x0     (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        grid   (:grid world)
        height (long (:height grid))
        ;; snap the block iteration to a GLOBAL block grid so a block's sampled
        ;; corner cell is stable as you pan (else the colors shimmer at far zoom).
        sx (- x0 (mod x0 b)) sy (- y0 (mod y0 b))]
    (loop [y sy]
      (when (<= y y1)
        (let [bh (min b (inc (- y1 y)))]              ; clamp block to the visible edge
          (loop [x sx]
            (when (<= x x1)
              (let [bw       (min b (inc (- x1 x)))
                    t        (tile/tile-at grid x y)   ; corner cell represents the block
                    px       (* x ts)
                    py       (* (- height y bh) ts)    ; Y-flip: block bottom row = y+bh-1
                    [r g b'] (tile/terrain-color t)]
                (.setColor batch (float r) (float g) (float b') (float 1.0))
                (.draw batch pixel (float px) (float py) (float (* bw ts)) (float (* bh ts))))
              (recur (+ x b))))
          (recur (+ y b)))))))

(defn draw-clutter
  "Scatter the ground decals (sim.render.ground/clutter-at) over the visible rect,
   each at its seeded sub-cell offset and mirroring. A SEPARATE entry point rather
   than a fourth sub-pass of `draw`, because it belongs between two layers: the
   bake calls it after terrain and before fog, so a decal sits on the ground but
   buried rock still hides whatever grew there before the mountain did.

   Bake-only by construction: nothing on the live per-frame path calls this, so
   however dense the scatter gets, it costs zero frames."
  [world ^SpriteBatch batch tile-size [x0 y0 x1 y1]]
  (let [ts     (long tile-size)
        grid   (:grid world)
        height (long (:height grid))
        seed   (ground/ground-seed world)]
    (doseq [y (range (long y0) (inc (long y1)))
            x (range (long x0) (inc (long x1)))
            {:keys [graphic offset flip?]} (ground/clutter-at seed grid x y)]
      (let [[dx dy] offset
            px      (+ (* (long x) ts) (* (double dx) ts))
            py      (+ (* (- height (long y) 1) ts) (* (double dy) ts))]
        (sprites/draw-graphic! batch graphic [px py] ts
                               {:seed (graphic/cell-seed (+ (long x) (long (* 8 (double dx)))) y) :flip? flip?})))))

(defn draw
  "Draw the terrain over the visible tile rect `[x0 y0 x1 y1]` (viewport culling:
   only on-screen cells). `detail?` and `block` come from sim.render.cull and pick
   the path: full per-cell decoration when detail? and block is 1, else the flat
   block LOD. The FBO bake always asks for the cell path over the whole map."
  [world ^SpriteBatch batch tile-size ^Texture pixel [x0 y0 x1 y1] detail? block]
  (let [ts (long tile-size)
        b  (long block)
        x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)]
    (if (and detail? (= b 1))
      (draw-cells  world batch ts pixel x0 y0 x1 y1)
      (draw-blocks world batch ts pixel x0 y0 x1 y1 b))))
