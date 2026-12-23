(ns sim.render.layers.fog
  "Rock fog of war overlay: paints an opaque dark quad over every FOGGED cell in the
   visible bounds (sim.fog/fogged?), so the interior of natural rock reads as solid
   black until mining exposes it. Pure `fogged-cells` (the geometry) is headless-
   tested; the GL fill mirrors mine-overlay and is not unit-tested.

   Drawn just above terrain: nothing else legitimately occupies a solid-rock cell
   (items/pawns/buildings/blueprints all require passable ground), so painting fog
   early is visually equivalent to painting it last, and lets the mine-designation
   overlay, the build cursor, and dev overlays still read on top of the dark."
  (:require
   [sim.fog  :as fog]
   [sim.tile :as tile]
   [sim.render.graphic :as graphic]
   [sim.render.ground  :as ground]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private fog-color
  "Deep rock, fully opaque: dark enough to say unexplored, light enough that a
   mountain reads as a solid mass and not a hole in the map."
  (Color. 0.135 0.125 0.135 1.0))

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
  "Paint each visible fogged cell solid dark, and let the dark creep raggedly onto
   the rock faces around it. Resets the batch tint. `bounds` is the cull rect from
   sim.render.cull."
  [world ^SpriteBatch batch tile-size ^Texture pixel bounds]
  (let [height (long (:height (:grid world)))
        ts     (double tile-size)
        grid   (:grid world)
        [x0 y0 x1 y1] bounds
        cells  (fogged-cells world bounds)]
    ;; faces first: a small patch can hold a face whose fogged neighbor is outside it
    (doseq [y (range (long y0) (inc (long y1)))
            x (range (long x0) (inc (long x1)))
            :when (and (tile/opaque? (tile/tile-at grid x y)) (not (fog/fogged? grid x y)))
            [dir] (ground/incoming (fn [nx ny] (when (fog/fogged? grid nx ny) true)) x y)
            :let [[mask row] (ground/masks dir)]]
      (sprites/draw-graphic! batch mask [(* (double x) ts) (* (double (- height 1 (long y))) ts)] ts
                             {:index (+ (* 4 (long row)) (rem (graphic/cell-seed x y) 4))
                              :color fog-color}))
    (when (seq cells)
      (.setColor batch ^Color fog-color)
      (doseq [[cx cy] cells]
        (let [px (* (double cx) ts)
              py (* (double (- height 1 (long cy))) ts)]   ; world-layer Y-flip
          (.draw batch pixel (float px) (float py) (float ts) (float ts))))
      (.setColor batch Color/WHITE))))
