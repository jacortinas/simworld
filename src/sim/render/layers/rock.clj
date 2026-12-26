(ns sim.render.layers.rock
  "Mountain rock, drawn over the ground and its clutter and under the fog. Pixels
   come from sim.render.rock; this uploads them, a block of cells at a time. Bake
   only (sim.render.terrain-cache): never on the per-frame path."
  (:require
   [sim.render.ground :as ground]
   [sim.render.rock   :as rock])
  (:import
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const ^:private block "Cells per side of one uploaded texture." 16)

(defn- draw-block!
  "Draw `cells` ([[x y] pixels] ...), all inside the block whose first cell is
   [bx by] and which is `bw` x `bh` cells."
  [^SpriteBatch batch tile-size height [bx by bw bh] cells]
  (let [ts  (long tile-size) bx (long bx) by (long by) w (* ts (long bw)) h (* ts (long bh))
        pix (Pixmap. (int w) (int h) Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.getPixels pix))]
    (doseq [[[x y] ^ints px] cells
            row (range ts)]
      (.position buf (int (+ (* ts (- (long x) bx)) (* w (+ (long row) (* ts (- (long y) by)))))))
      (.put buf px (int (* ts (long row))) (int ts)))
    (let [tex (Texture. pix)]
      (.draw batch tex (float (* ts bx)) (float (* ts (- (long height) by (long bh)))))
      (.flush batch)                    ; before the texture goes away
      (.dispose tex)
      (.dispose pix))))

(defn draw
  "Paint the rock over the inclusive cell rect [x0 y0 x1 y1]."
  [world ^SpriteBatch batch tile-size [x0 y0 x1 y1]]
  (let [grid (:grid world)
        seed (ground/ground-seed world)
        x1   (long x1) y1 (long y1)]
    (.setColor batch Color/WHITE)
    (doseq [[[bx by :as at] cells]
            ;; one block of cells per task: big enough to be worth a thread
            (pmap (fn [[bx by]]
                    [[bx by (min (long block) (- (inc x1) (long bx))) (min (long block) (- (inc y1) (long by)))]
                     (vec (for [y (range by (min (inc y1) (+ (long by) (long block))))
                                x (range bx (min (inc x1) (+ (long bx) (long block))))
                                :when (rock/shows? grid x y)]
                            [[x y] (rock/cell-pixels grid seed x y tile-size)]))])
                  (for [by (range y0 (inc y1) block) bx (range x0 (inc x1) block)] [bx by]))
            :when (and bx by (seq cells))]
      (draw-block! batch tile-size (:height grid) at cells))))
