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
   [sim.render.body    :as body]
   [sim.render.crowd   :as crowd]
   [sim.render.interp  :as interp]
   [sim.render.layers.buildings :as buildings]
   [sim.render.people  :as people]
   [sim.render.sprites :as sprites]
   [sim.rest           :as rest])
  (:import
   (com.badlogic.gdx.graphics Color)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(defn- draw-in-bed!
  "`pawn` lying in `bed`: their head on its pillow, then the bed's :cover over the rest."
  [^SpriteBatch batch pawn bed tile-size height]
  (let [corner (body/bed-corner bed tile-size height)]
    (people/draw-tucked-in! batch pawn corner tile-size)
    (some->> (:cover (defs/graphic (:graphic bed)))
             (#(sprites/draw-graphic! batch % corner tile-size {:seed (buildings/variant bed)})))))

(defn draw-one
  "Blit `pawn`, one of `crowd`, at its interpolated anchor, facing along its in-flight move; or lying down,
   asleep or downed, in bed or on the ground. Nothing for somebody being carried: they are
   drawn with their carrier, in front of them."
  [world ^SpriteBatch batch crowd pawn tile-size height]
  (when-not (:carried-by pawn)
    (let [^Person p (crowd/person crowd pawn)]
      (case (.-pose p)
        :tucked-in (draw-in-bed! batch pawn (entity/entity world (rest/bed-of pawn)) tile-size height)
        :lying     (people/draw-lying! batch pawn :asleep Color/WHITE tile-size height)
        :standing
        (do
          (people/draw-standing! batch pawn (.-facing p) (crowd/corner p tile-size height) tile-size)
          (when-let [held (some->> (:carrying pawn) (entity/entity world))]
            (when (= :pawn (:kind held))
              (people/draw-lying! batch (interp/as-carried world held)
                                  :asleep Color/WHITE tile-size height))))))))
