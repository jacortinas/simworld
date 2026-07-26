(ns sim.render.layers.shadows
  "Blob shadows: one soft translucent ellipse under every standing body, drawn as
   a single sub-pass immediately BEFORE the bodies. Order matters twice over: a
   shadow drawn after the bodies would land on top of one already blitted, and
   drawing every blob in one pass means one texture bind and one batch flush no
   matter how many entities are on screen.

   It walks the SAME vector the body pass walks (sim.render.zsort produced it once
   for this frame), and the rect math is that pure ns's shadow-rect, so this layer
   is a dumb blitter. The texture is the runtime-generated radial gradient in
   sim.render.sprites (Linear filtered: low-frequency atmosphere is where
   smoothness is allowed, per the hybrid art rule).

   Degrades to a no-op before sprites/load! has run, like every other layer."
  (:require
   [sim.render.sprites :as sprites]
   [sim.render.zsort   :as zsort])
  (:import
   (com.badlogic.gdx.graphics Color)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:private shadow-color
  "Black at low alpha. Biased LOW on purpose: shadows are meant to seat bodies on
   the ground, and a heavier value pools into a gray haze at far zoom and
   double-darkens cells that already carry a zone or designation tint."
  (Color. 0.0 0.0 0.0 0.26))

(defn draw
  "Blit one blob per standing entity. `standing` is the frame's sorted vector."
  [^SpriteBatch batch standing tile-size height]
  (when-let [^TextureRegion blob (sprites/blob-region)]
    (.setColor batch shadow-color)
    (doseq [e standing]
      (let [[x y w h] (zsort/shadow-rect e tile-size height)]
        (.draw batch blob (float x) (float y) (float w) (float h))))
    (.setColor batch Color/WHITE)))
