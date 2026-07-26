(ns sim.render.layers.standing
  "The ONE depth-sorted body pass: walks the vector sim.render.zsort produced for
   this frame (already culled and sorted far-to-near) and blits each entity
   through the body draw for its kind.

   This layer replaced the fixed flora -> items -> buildings -> pawns stack. It
   owns no policy: membership and order are zsort's (pure, headless-tested), the
   per-entity blits are the kind layers' (flora/pawns/buildings/items draw-one),
   and what is left here is the dispatch. Adding a new standing kind is a case
   branch plus a draw-one, with the sort untouched.

   Cost note: sorting interleaves textures, and every loose graphic PNG is its own
   Texture (there is no atlas yet), so SpriteBatch flushes on each switch. Fine at
   today's entity counts; the fix if it ever bites is a TextureAtlas page, which
   would speed up the old layered path too."
  (:require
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
        h  (long height)]
    (doseq [e standing]
      (case (:kind e)
        :pawn     (pawns/draw-one batch e ts h now-ms)
        :tree     (flora/draw-one batch e ts h now-ms)
        :building (buildings/draw-one world batch e ts h now-ms)
        (items/draw-one batch e ts h now-ms)))))
