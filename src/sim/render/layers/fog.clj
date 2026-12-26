(ns sim.render.layers.fog
  "Rock fog of war overlay: paints an opaque dark quad over every FOGGED cell in the
   visible bounds (sim.fog/fogged?), so the interior of natural rock, and any cave sealed
   in it, reads as solid black until somebody digs there. Pure `fogged-cells` (the
   geometry) is headless-tested; the GL fill mirrors mine-overlay and is not unit-tested.

   Drawn just above the rock: nothing else is ever in a hidden cell (nothing grows, falls
   or is laid out where nobody has looked, and nobody can get in), so painting fog
   early is visually equivalent to painting it last, and lets the mine-designation
   overlay, the build cursor, and dev overlays still read on top of the dark."
  (:require
   [sim.fog  :as fog]
   [sim.render.rock :as rock])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private ^Color fog-color
  (let [[r g b] rock/fog-rgb]
    (Color. (float (/ (double r) 255)) (float (/ (double g) 255)) (float (/ (double b) 255)) (float 1.0))))

(defn fogged-cells
  "Seq of [x y] fogged cells within the inclusive visible bounds [x0 y0 x1 y1].
   Bounds come from sim.render.cull, so only on-screen cells are tested (the same
   culling the terrain layer uses). Pure."
  [world [x0 y0 x1 y1]]
  (let [grid (:grid world)]
    (for [y (range (long y0) (inc (long y1)))
          x (range (long x0) (inc (long x1)))
          :when (fog/fogged? grid x y)]
      [x y])))

(defn draw
  "Paint each visible fogged cell solid dark (sim.render.rock carries the dark on
   raggedly over the rock around it). Resets the batch tint. `bounds` is the cull rect from
   sim.render.cull."
  [world ^SpriteBatch batch tile-size ^Texture pixel bounds]
  (let [height (long (:height (:grid world)))
        ts     (double tile-size)
        cells  (fogged-cells world bounds)]
    (when (seq cells)
      (.setColor batch ^Color fog-color)
      (doseq [[cx cy] cells]
        (let [px (* (double cx) ts)
              py (* (double (- height 1 (long cy))) ts)]   ; world-layer Y-flip
          (.draw batch pixel (float px) (float py) (float ts) (float ts))))
      (.setColor batch Color/WHITE))))
