(ns sim.render.layers.pawns
  "Pawn bodies: one colonist, composed from their look (sim.render.people), at
   their interpolated position, facing the way they walk (idle faces the viewer).
   Pawns draw untinted; selection feedback is the world-space box layer.

   Like flora and buildings, pawns are no longer a layer of their own: they are
   one case of the depth-sorted standing pass (sim.render.layers.standing), which
   is what lets a pawn walking north pass BEHIND a tall plant instead of always
   drawing on top of the world."
  (:require
   [sim.render.people :as people])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw-one
  "Blit `pawn` at its interpolated anchor, facing along its in-flight move."
  [^SpriteBatch batch pawn tile-size height]
  (people/draw-standing! batch pawn tile-size height))
