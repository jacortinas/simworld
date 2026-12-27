(ns sim.render.layers.tint
  "Cells under a thin color: zones, plans and marks. Only those in sight, and without anything made
   for each cell, as a colony can have thousands of them."
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn bottom
  "How high the lower edge of row `y` lies in the world, in rows: there y goes up, on the map down."
  ^long [^long y ^long height]
  (- height 1 y))

(defn cells!
  "Lay `color` over those of `cells` that are within `bounds`. The batch is white again after it."
  [^SpriteBatch batch ^Texture pixel ^Color color cells [x0 y0 x1 y1] tile-size height]
  (let [ts (double tile-size) side (float ts) height (long height)
        x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)]
    (.setColor batch color)
    (reduce (fn [_ cell]
              (let [x (long (nth cell 0)) y (long (nth cell 1))]
                (when (and (<= x0 x) (<= x x1) (<= y0 y) (<= y y1))
                  (.draw batch pixel (float (* ts x)) (float (* ts (bottom y height))) side side))))
            nil
            cells)
    (.setColor batch Color/WHITE)))
