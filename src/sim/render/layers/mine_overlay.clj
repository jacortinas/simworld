(ns sim.render.layers.mine-overlay
  "Translucent marker over every cell designated for MINING (:mine-cells), so the
   player sees what is queued to dig (RimWorld's mining designation). Drawn just
   above terrain, so the mark sits on the rock. Pure `marked-cells` is headless-
   tested; the GL fill is not."
  (:require
   [sim.gloom              :as gloom]
   [sim.render.cull        :as cull]
   [sim.render.layers.tint :as tint])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private mark-color (Color. 0.95 0.85 0.25 0.40))   ; translucent yellow

(defn marked-cells
  "Cells [x y] designated for mining within `bounds`, without those that turned out to be open. Pure."
  [{:keys [mine-cells] :as world} bounds]
  (filter (fn [[x y :as cell]] (and (cull/in-bounds? bounds cell) (gloom/diggable? world x y))) mine-cells))

(defn draw
  "Tint each mine-marked cell. No-op when nothing is marked."
  [world ^SpriteBatch batch ts bounds ^Texture pixel]
  (when-let [cells (seq (marked-cells world bounds))]
    (tint/cells! batch pixel mark-color cells bounds ts (:height (:grid world)))))
