(ns sim.render.layers.chop-overlay
  "Translucent marker over everything that is to come down: every chop-DESIGNATED tree
   (:chop?) and every building to be deconstructed (:deconstruct?), so the player sees
   what is queued (RimWorld's designation tint). Drawn just above the bodies, so the
   mark sits on them. The pure cell readers are headless-tested; the GL fill mirrors
   build-cursor/zones and is not unit-tested."
  (:require
   [sim.entity :as entity])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private mark-color (Color. 0.95 0.55 0.1 0.40))        ; translucent orange
(def ^:private condemned-color (Color. 0.90 0.20 0.15 0.40))  ; translucent red

(defn marked-cells
  "Cells [x y] of every chop-designated tree. Pure."
  [world]
  (->> (entity/trees world)
       (filter :chop?)
       (map :pos)))

(defn condemned-cells
  "Every cell of every building that is to be deconstructed. Pure."
  [world]
  (->> (entity/buildings world)
       (filter :deconstruct?)
       (mapcat entity/footprint)))

(defn- cell-rect
  "Bottom-left [x y w h] pixel rect for tile (tx, ty) with the world layers'
   (height-1-y) Y-flip."
  [tx ty height tile-size]
  (let [ts (double tile-size)]
    [(* (double tx) ts)
     (* (double (- (long height) 1 (long ty))) ts)
     ts ts]))

(defn draw
  "Tint each marked cell. No-op when nothing is marked. Resets tint."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (let [height (long (:height (:grid world)))]
    (doseq [[color cells] [[mark-color (marked-cells world)]
                           [condemned-color (condemned-cells world)]]]
      (.setColor batch ^Color color)
      (doseq [[cx cy] cells]
        (let [[x y w h] (cell-rect cx cy height ts)]
          (.draw batch pixel (float x) (float y) (float w) (float h)))))
    (.setColor batch Color/WHITE)))
