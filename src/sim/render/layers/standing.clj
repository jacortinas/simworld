(ns sim.render.layers.standing
  "The ONE depth-sorted body pass: walks the vector sim.render.zsort produced for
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
   [sim.render.crowd            :as crowd]
   [sim.render.layers.buildings :as buildings]
   [sim.render.layers.flora     :as flora]
   [sim.render.layers.items     :as items]
   [sim.render.layers.pawns     :as pawns])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw
  "Blit `standing` (from sim.render.zsort/standing-entities) in order."
  [world ^SpriteBatch batch standing tile-size height now-ms]
  (let [ts (long tile-size)
        h  (long height)
        crowd (crowd/of world)]
    (doseq [e standing]
      (case (:kind e)
        :pawn     (pawns/draw-one world batch crowd e ts h)
        :tree     (flora/draw-one batch e ts h)
        :building (buildings/draw-one world batch e ts h now-ms)
        (items/draw-one batch e ts h)))))
