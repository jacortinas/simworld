(ns sim.render.layers.flora
  "Flora bodies: one tree/plant drawn through its :graphic at its tile anchor.

   Flora is no longer a LAYER of its own. It is one case of the depth-sorted
   standing pass (sim.render.layers.standing), which is what lets a taller-than-
   one-tile plant occlude a pawn behind it and be occluded by one in front. What
   remains here is the per-entity blit, kept in its own namespace so the standing
   pass reads as a dispatch table rather than a pile of inlined draw code."
  (:require
   [sim.render.interp :as interp]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw-one
  "Blit flora entity `t` at its interpolated anchor. Oversized art (a 1x2
   sunflower) grows upward from that anchor, handled entirely by the graphic
   def's :draw-size in sim.render.graphic/draw-rect."
  [^SpriteBatch batch t tile-size height now-ms]
  (sprites/draw-graphic! batch (:graphic t)
                         (interp/draw-pos t tile-size height) tile-size now-ms))
