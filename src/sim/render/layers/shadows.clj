(ns sim.render.layers.shadows
  "What seats things on the ground: a soft ellipse under everybody and every plant, and a soft
   edge all round a piece of furniture (sim.render.contact). Walls have theirs from the light
   (sim.render.layers.lighting).

   Drawn as one sub-pass immediately BEFORE the bodies: a shadow drawn after them would land on
   top of one already blitted. It walks the SAME vector the body pass walks (sim.render.zsort
   produced it once for this frame), and all the math is pure and elsewhere, so this layer is a
   dumb blitter. The two pictures are two textures, hence one round for each.

   Degrades to a no-op before sprites/load! has run, like every other layer."
  (:require
   [sim.render.contact :as contact]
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

(defn draw
  "The shadows of `standing`, the frame's sorted vector."
  [^SpriteBatch batch standing tile-size height]
  (when-let [^TextureRegion blob (sprites/blob-region)]
    (.setColor batch ^Color shadow-color)
    (doseq [e standing :when (not (contact/box? e))]
      (let [[x y w h] (zsort/shadow-rect e tile-size height)]
        (.draw batch blob (float x) (float y) (float w) (float h))))
    (.setColor batch ^Color box-color)
    (let [^Texture corner (sprites/corner)]
      (doseq [e standing :when (contact/box? e)
              [x y w h u0 v0 u1 v1] (contact/patches e (sprites/drawn (:graphic e)) tile-size height)]
        (.draw batch corner (float x) (float y) (float w) (float h) (float u0) (float v0) (float u1) (float v1))))
    (.setColor batch Color/WHITE)))
