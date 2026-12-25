(ns sim.render.layers.mine-overlay
  "Translucent marker over every cell designated for MINING (:mine-cells), so the
   player sees what is queued to dig (RimWorld's mining designation). Drawn just
   above terrain, so the mark sits on the rock. Pure `marked-cells` is headless-
   tested; the GL fill mirrors chop-overlay/build-cursor and is not unit-tested."
  (:require
   [sim.gloom :as gloom])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private mark-color (Color. 0.95 0.85 0.25 0.40))   ; translucent yellow

(defn marked-cells
  "Cells [x y] designated for mining, without those that turned out to be open. Pure."
  [{:keys [mine-cells] :as world}]
  (filter (fn [[x y]] (gloom/diggable? world x y)) mine-cells))

(defn- cell-rect
  "Bottom-left [x y w h] pixel rect for tile (tx, ty) with the world layers'
   (height-1-y) Y-flip."
  [tx ty height tile-size]
  (let [ts (double tile-size)]
    [(* (double tx) ts)
     (* (double (- (long height) 1 (long ty))) ts)
     ts ts]))

(defn draw
  "Tint each mine-marked cell. No-op when nothing is marked. Resets tint."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (let [height (long (:height (:grid world)))
        cells  (marked-cells world)]
    (when (seq cells)
      (.setColor batch ^Color mark-color)
      (doseq [[cx cy] cells]
        (let [[x y w h] (cell-rect cx cy height ts)]
          (.draw batch pixel (float x) (float y) (float w) (float h))))
      (.setColor batch Color/WHITE))))
