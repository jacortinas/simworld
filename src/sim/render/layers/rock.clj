(ns sim.render.layers.rock
  "Mountain rock, drawn over the ground and its clutter and under the fog. Pixels
   come from sim.render.rock; this uploads them, a block of cells at a time. Only
   for pictures that are kept (sim.render.terrain-cache, sim.render.sharp): never on the
   per-frame path."
  (:require
   [sim.render.ground :as ground]
   [sim.render.rock   :as rock])
  (:import
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const ^:private block "Cells per side of one uploaded texture." 16)
(def ^:const ^:private share "Cells that are worth a thread, of a rect that is waited for." 4)

(defn pixels
  "The rock in the inclusive cell rect [x0 y0 x1 y1] at `n` pixels a cell, or nil if there is none.
   Takes a millisecond a cell at 128, needs no window and may run on any thread. Whoever asks
   disposes of it. `side-by-side?`: on many threads, for whoever waits for it."
  ^Pixmap [grid seed [x0 y0 x1 y1] n side-by-side?]
  (let [n     (long n) x0 (long x0) y0 (long y0)
        shown (vec (for [y (range y0 (inc (long y1))) x (range x0 (inc (long x1))) :when (rock/shows? grid x y)] [x y]))]
    (when (seq shown)
      (let [w   (* n (inc (- (long x1) x0)))
            pix (Pixmap. (int w) (int (* n (inc (- (long y1) y0)))) Pixmap$Format/RGBA8888)
            buf (.asIntBuffer (.getPixels pix))
            done (fn [cells] (mapv (fn [[x y]] [x y (rock/cell-pixels grid seed x y n)]) cells))]
        (doseq [[x y px] (if side-by-side?
                           (mapcat identity (pmap done (partition-all share shown)))
                           (eduction (mapcat #(done [%])) shown))
                :let [^ints px px]
                row (range n)]
          (.position buf (int (+ (* n (- (long x) x0)) (* w (+ (long row) (* n (- (long y) y0)))))))
          (.put buf px (int (* n (long row))) (int n)))
        pix))))

(defn paint!
  "Draw `pix`, the `pixels` of the cell rect, where it belongs, and dispose of it."
  [^SpriteBatch batch tile-size height [x0 y0 x1 y1] ^Pixmap pix]
  (let [ts  (double tile-size)
        tex (Texture. pix)]
    (.setColor batch Color/WHITE)
    (.draw batch tex (float (* ts (long x0))) (float (* ts (- (long height) (long y1) 1)))
           (float (* ts (inc (- (long x1) (long x0))))) (float (* ts (inc (- (long y1) (long y0))))))
    (.flush batch)                      ; before the texture goes away
    (.dispose tex)
    (.dispose pix)))

(defn draw
  "Paint the rock over the inclusive cell rect [x0 y0 x1 y1]."
  [world ^SpriteBatch batch tile-size [x0 y0 x1 y1]]
  (let [grid (:grid world)
        seed (ground/ground-seed world)
        x1   (long x1) y1 (long y1) step (dec (long block))
        one? (and (< (- x1 (long x0)) block) (< (- y1 (long y0)) block))]
    ;; one block of cells per task: big enough to be worth a thread
    (doseq [[at pix] (pmap (fn [at] [at (pixels grid seed at tile-size one?)])
                           (for [by (range y0 (inc y1) block) bx (range x0 (inc x1) block)]
                             [bx by (min x1 (+ (long bx) step)) (min y1 (+ (long by) step))]))
            :when pix]
      (paint! batch tile-size (:height grid) at pix))))
