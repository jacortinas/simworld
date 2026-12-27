(ns sim.render.layers.standing
  "The ONE depth-sorted body pass: walks what sim.render.bodies has for
   this frame (already culled and sorted far-to-near) and blits each entity
   through the body draw for its kind.

   This layer replaced the fixed flora -> items -> buildings -> pawns stack. It
   owns no policy: membership and order are zsort's (pure, headless-tested), the
   per-entity blits are the kind layers' (flora/pawns/buildings/items draw-one),
   and what is left here is the dispatch. Adding a new standing kind is a case
   branch plus a draw-one, with the sort untouched.

   Cost note: objects share one atlas page and colonists share others, so
   SpriteBatch only flushes where the sorted order crosses between the two."
  (:require
   [sim.render.bodies]
   [sim.render.layers.buildings :as buildings]
   [sim.render.layers.flora     :as flora]
   [sim.render.layers.items     :as items]
   [sim.render.layers.pawns     :as pawns])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (sim.render.bodies Body)))

(set! *warn-on-reflection* true)

(defn draw
  "Blit `standing`, an array of sim.render.bodies/Body, in order."
  [world ^SpriteBatch batch ^objects standing tile-size height now-ms]
  (let [ts (long tile-size)
        h  (long height)]
    (dotimes [i (alength standing)]
      (let [^Body b (aget standing i) e (.-e b)]
        (case (:kind e)
          :pawn     (pawns/draw-one world batch (.-person b) ts h)
          :tree     (flora/draw-one batch e ts h)
          :building (buildings/draw-one world batch e ts h now-ms)
          (items/draw-one batch e ts h))))))
