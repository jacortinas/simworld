(ns sim.render.layers.daynight
  "The ambient day/night tint: ONE translucent quad over the whole viewport,
   colored by sim.render.daynight's curve at the world's current day-fraction.

   Position in the frame is a decision, not an accident. It draws inside the world
   batch AFTER the bodies and blueprints but BEFORE the selection box, the debug
   overlays and the build cursor, so night dims the WORLD while every player-facing
   affordance stays at full legibility. The UI draws later under its own camera,
   so it is untouched by construction.

   Geometry comes from sim.render.cull/visible-world-rect (unclamped world pixels),
   so the quad covers the screen at any pan or zoom without knowing the map size.
   Daytime is a single arithmetic check and zero draws."
  (:require
   [sim.render.daynight :as daynight])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw
  "Tint the viewport for `world`'s time of day. `view-rect` is [x y w h] in world
   pixels. No-op when the curve is fully clear (the whole working day)."
  [world ^SpriteBatch batch ^Texture pixel [x y w h]]
  (let [[r g b a] (daynight/world-tint world)]
    (when (pos? (double a))
      (.setColor batch (float r) (float g) (float b) (float a))
      (.draw batch pixel (float x) (float y) (float w) (float h))
      (.setColor batch Color/WHITE))))
