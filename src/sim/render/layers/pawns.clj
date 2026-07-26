(ns sim.render.layers.pawns
  "Pawn bodies: one pawn drawn through its :graphic at its interpolated position,
   facing derived from its in-flight :move segment (idle faces down). Pawns draw
   untinted; selection feedback is the world-space box layer.

   Like flora and buildings, pawns are no longer a layer of their own: they are
   one case of the depth-sorted standing pass (sim.render.layers.standing), which
   is what lets a pawn walking north pass BEHIND a tall plant instead of always
   drawing on top of the world."
  (:require
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw-one
  "Blit `pawn` at its interpolated anchor, facing along its in-flight move."
  [^SpriteBatch batch pawn tile-size height now-ms]
  (sprites/draw-graphic! batch (:graphic pawn)
                         (interp/draw-pos pawn tile-size height) tile-size now-ms
                         (graphic/facing-for (get-in pawn [:job :move]))))
