(ns sim.render.layers.shadows
  "What seats things on the ground: a soft ellipse under every plant and fire, and a soft edge
   round where people, furniture and goods touch it (sim.render.contact). Walls have theirs from the light
   (sim.render.layers.lighting).

   Drawn as one sub-pass immediately BEFORE the bodies: a shadow drawn after them would land on
   top of one already blitted. It walks the SAME vector the body pass walks (sim.render.zsort
   produced it once for this frame), and all the math is pure and elsewhere, so this layer is a
   dumb blitter. The two pictures are two textures, hence one round for each.

   Degrades to a no-op before sprites/load! has run, like every other layer."
  (:require
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.render.body    :as body]
   [sim.render.contact :as contact]
   [sim.render.cull    :as cull]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.render.layers.buildings :as buildings]
   [sim.render.sprites :as sprites]
   [sim.render.zsort   :as zsort])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:private shadow-color
  "Black at low alpha. Biased LOW on purpose: shadows are meant to seat bodies on
   the ground, and a heavier value pools into a gray haze at far zoom and
   double-darkens cells that already carry a zone or designation tint."
  (Color. 0.0 0.0 0.0 0.26))

(def ^:private box-color (Color. 0.03 0.02 0.07 (float contact/box-strength)))

(defn- draw-boxes!
  "The soft edge round each of `boxes`, see sim.render.contact."
  [^SpriteBatch batch boxes tile-size]
  (when-let [^Texture corner (sprites/corner)]
    (.setColor batch ^Color box-color)
    (doseq [box boxes
            [x y w h u0 v0 u1 v1] (contact/patches box tile-size)]
      (.draw batch corner (float x) (float y) (float w) (float h) (float u0) (float v0) (float u1) (float v1)))
    (.setColor batch Color/WHITE)))

(defn draw-under-goods
  "The shadows of what lies on the ground in the cells `bounds`, before any of it is drawn."
  [world ^SpriteBatch batch tile-size bounds]
  (let [height (:height (:grid world))]
    (draw-boxes! batch
                 (for [e (entity/items world)
                       :when (and (:pos e) (cull/in-bounds? bounds (:pos e)))]
                   (if (= :corpse (:def e))
                     (contact/person-box (body/lying-rect (interp/draw-pos e tile-size height) tile-size) true tile-size)
                     (let [gr (defs/graphic (:graphic e))]
                       (contact/stack-box (graphic/draw-rect gr (interp/draw-pos e tile-size height) tile-size)
                                          (sprites/drawn (:graphic e) {:count (:count e 1)})
                                          tile-size))))
                 tile-size)))

(defn- box-of
  "Where `e` touches the ground, if it is a person or furniture. Nobody does in a bed, or when
   carried."
  [world e tile-size height]
  (cond
    (contact/box? e)    (contact/furniture-box e (sprites/drawn (:graphic e) {:seed (buildings/variant e) :opened? (:opened? e)}) tile-size height)
    (= :pawn (:kind e)) (let [pose (body/pose world e)]
                          (when-not (or (= :tucked-in pose) (:carried-by e))
                            (contact/person-box (body/rect world e tile-size height) (= :lying pose) tile-size)))))

(defn draw
  "The shadows of `standing`, the frame's sorted vector. What lies on the ground has its own
   already."
  [world ^SpriteBatch batch standing tile-size]
  (when-let [^TextureRegion blob (sprites/blob-region)]
    (let [height (:height (:grid world))]
      (.setColor batch ^Color shadow-color)
      (doseq [e standing
              :when (and (#{:tree :building} (:kind e)) (not (contact/wall? e)) (not (contact/box? e)))]
        (let [[x y w h] (zsort/shadow-rect e tile-size height)]
          (.draw batch blob (float x) (float y) (float w) (float h))))
      (draw-boxes! batch (keep #(box-of world % tile-size height) standing) tile-size))))
