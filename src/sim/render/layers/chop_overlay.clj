(ns sim.render.layers.chop-overlay
  "Translucent marker over every tree to be felled and bush to be picked (:chop?), every
   container to be opened (:open?) and every building to be deconstructed (:deconstruct?), so the player sees what is queued
   (RimWorld's designation tint). Drawn just above the bodies, so the mark sits on them.
   The pure cell readers are headless-tested; the GL fill is not."
  (:require
   [sim.derived :as derived]
   [sim.entity :as entity]
   [sim.render.ahead :as ahead]
   [sim.render.blocks :as blocks]
   [sim.render.layers.tint :as tint])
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

(defonce ^:private kept (atom nil))

(defn- marks
  "[[color cells] ...] of everything that is marked."
  [world]
  (derived/of-world kept world
                    (fn [_ world] [[mark-color (vec (marked-cells world))] [mark-color (vec (to-open-cells world))]
                                   [condemned-color (vec (condemned-cells world))]])))

(ahead/look-at! :marks marks)

(defn draw
  "Tint each marked cell. No-op when nothing is marked."
  [world ^SpriteBatch batch ts bounds ^Texture pixel]
  (doseq [[color cells] (marks world)
          :when (seq cells)]
    (tint/cells! batch pixel color cells bounds ts (:height (:grid world)))))
