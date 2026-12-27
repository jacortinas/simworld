(ns sim.render.layers.chop-overlay
  "Translucent marker over every tree to be felled and bush to be picked (:chop?), every
   container to be opened (:open?) and every building to be deconstructed (:deconstruct?), so the player sees what is queued
   (RimWorld's designation tint). Drawn just above the bodies, so the mark sits on them.
   The pure cell readers are headless-tested; the GL fill mirrors build-cursor/zones and
   is not unit-tested."
  (:require
   [sim.entity :as entity]
   [sim.render.blocks :as blocks])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private mark-color (Color. 0.95 0.55 0.1 0.40))        ; translucent orange
(def ^:private condemned-color (Color. 0.90 0.20 0.15 0.40))  ; translucent red

(defn marked-cells
  "Cells [x y] of every marked plant. Pure."
  [world]
  (map :pos (blocks/everywhere (blocks/of world) :trees :chop?)))

(defn- building-cells [world mark]
  (mapcat entity/footprint (blocks/everywhere (blocks/of world) :buildings mark)))

(defn condemned-cells
  "Every cell of every building that is to be deconstructed. Pure."
  [world]
  (building-cells world :deconstruct?))

(defn to-open-cells
  "Every cell of every container that is to be opened, and not taken down as well. Pure."
  [world]
  (building-cells world #(and (:open? %) (entity/sealed? %) (not (:deconstruct? %)))))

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
    (doseq [[color cells] [[mark-color (concat (marked-cells world) (to-open-cells world))]
                           [condemned-color (condemned-cells world)]]]
      (.setColor batch ^Color color)
      (doseq [[cx cy] cells]
        (let [[x y w h] (cell-rect cx cy height ts)]
          (.draw batch pixel (float x) (float y) (float w) (float h)))))
    (.setColor batch Color/WHITE)))
