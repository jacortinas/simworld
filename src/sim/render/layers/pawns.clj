(ns sim.render.layers.pawns
  "Pawn bodies: one colonist, composed from their look (sim.render.people), at
   their interpolated position, facing the way they walk (idle faces the viewer).
   Pawns draw untinted; selection feedback is the world-space box layer.

   Like flora and buildings, pawns are no longer a layer of their own: they are
   one case of the depth-sorted standing pass (sim.render.layers.standing), which
   is what lets a pawn walking north pass BEHIND a tall plant instead of always
   drawing on top of the world."
  (:require
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.health         :as health]
   [sim.render.interp  :as interp]
   [sim.render.layers.buildings :as buildings]
   [sim.render.people  :as people]
   [sim.render.sprites :as sprites]
   [sim.rest           :as rest])
  (:import
   (com.badlogic.gdx.graphics Color)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn- draw-in-bed!
  "`pawn` lying in `bed`: their head on its pillow, then the bed's :cover over the rest."
  [^SpriteBatch batch pawn bed tile-size height]
  (let [ts      (double tile-size)
        [x y]   (:pos bed)
        [_ h]   (:size bed [1 1])
        foot    [(* (double x) ts) (* ts (- (double height) (double y) (double h)))]]
    (people/draw-tucked-in! batch pawn foot tile-size)
    (some->> (:cover (defs/graphic (:graphic bed)))
             (#(sprites/draw-graphic! batch % foot tile-size {:seed (buildings/variant bed)})))))

(defn draw-one
  "Blit `pawn` at its interpolated anchor, facing along its in-flight move; or lying down,
   asleep or downed, in bed or on the ground. Nothing for somebody being carried: they are
   drawn with their carrier, in front of them."
  [world ^SpriteBatch batch pawn tile-size height]
  (cond
    (:carried-by pawn)
    nil

    (health/lying? pawn)
    (if-let [bed (entity/entity world (rest/bed-of pawn))]
      (draw-in-bed! batch pawn bed tile-size height)
      (people/draw-lying! batch pawn :asleep Color/WHITE tile-size height))

    :else
    (do
      (people/draw-standing! batch pawn tile-size height)
      (when-let [held (entity/entity world (:carrying pawn))]
        (when (= :pawn (:kind held))
          (people/draw-lying! batch (interp/as-carried world held)
                              :asleep Color/WHITE tile-size height))))))
