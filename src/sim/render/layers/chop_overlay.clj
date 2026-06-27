(ns sim.render.layers.chop-overlay
  "Translucent marker over every chop-DESIGNATED tree (:chop?), so the player sees
   what is queued for felling (RimWorld's designation tint). Drawn just above the
   flora layer, so the mark sits on the tree. Pure `marked-cells` is headless-
   tested; the GL fill mirrors build-cursor/zones and is not unit-tested."
  (:require
   [sim.entity :as entity])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private mark-color (Color. 0.95 0.55 0.1 0.40))   ; translucent orange

(defn marked-cells
  "Cells [x y] of every chop-designated tree. Pure."
  [world]
  (->> (entity/trees world)
       (filter :chop?)
       (map :pos)))

(defn- cell-rect
  "Bottom-left [x y w h] pixel rect for tile (tx, ty) with the world layers'
   (height-1-y) Y-flip."
  [tx ty height tile-size]
  (let [ts (double tile-size)]
    [(* (double tx) ts)
     (* (double (- (long height) 1 (long ty))) ts)
     ts ts]))

(defn draw
  "Tint each chop-marked tree's cell. No-op when nothing is marked. Resets tint."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (let [height (long (:height (:grid world)))
        cells  (marked-cells world)]
    (when (seq cells)
      (.setColor batch ^Color mark-color)
      (doseq [[cx cy] cells]
        (let [[x y w h] (cell-rect cx cy height ts)]
          (.draw batch pixel (float x) (float y) (float w) (float h))))
      (.setColor batch Color/WHITE))))
