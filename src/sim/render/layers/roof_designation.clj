(ns sim.render.layers.roof-designation
  "Translucent markers over the player's ROOF-AREA (:roof-cells, build a roof here)
   and NO-ROOF-AREA (:no-roof-cells, forbid/strip roof) designations, so the player
   sees what is queued before a pawn acts (RimWorld's roof-zone overlays). Drawn
   just above terrain like the mine/chop overlays."
  (:require
   [sim.render.layers.tint :as tint])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private roof-color    (Color. 0.80 0.66 0.40 0.35))   ; tan: build a roof here
(def ^:private no-roof-color (Color. 0.85 0.30 0.30 0.35))   ; red: no roof / tear down

(defn draw
  "Tint roof-area cells tan and no-roof-area cells red. No-op when neither is set."
  [world ^SpriteBatch batch ts bounds ^Texture pixel]
  (doseq [[color cells] [[roof-color (:roof-cells world)] [no-roof-color (:no-roof-cells world)]]
          :when (seq cells)]
    (tint/cells! batch pixel color cells bounds ts (:height (:grid world)))))
