(ns sim.render.layers.glow
  "Additive light glows: one soft radial quad per emitter, drawn immediately AFTER
   the ambient tint.

   ORDER DECISION. The alternative was to punch holes in the tint by subtracting
   lit areas from its alpha, which needs either per-cell tint geometry (defeating
   the one-quad tint) or a stencil/shader. Adding light on top is one extra quad
   per light, composes correctly with any number of overlapping lights, and is the
   physically right operator: light ADDS, it does not un-darken. The cost is that
   several overlapping fires can wash toward white at the center, bounded by
   keeping :intensity under 1.0 and by the day/night fade.

   Because the tint alpha is what scales the glow (sim.render.daynight/glow-scale),
   lights vanish at noon and bloom at midnight with no branching here.

   BLEND SAFETY. This is the ONE pass that changes the batch's blend function.
   SpriteBatch flushes on a blend change, so the restore is correct and cheap, and
   it lives in a finally: leaving the batch additive would render every later
   layer AND the entire UI (which shares this batch) wrong."
  (:require
   [sim.render.daynight :as daynight]
   [sim.render.light    :as light]
   [sim.render.sprites  :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color GL20)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(defn draw
  "Blit an additive glow for every visible light. No-op in daylight, and before
   sprites/load! has generated the gradient."
  [world ^SpriteBatch batch tile-size bounds]
  (let [scale (daynight/world-glow-scale world)
        glow  (sprites/glow-region)]
    (when (and glow (pos? scale))
      (let [^TextureRegion glow glow
            ts (double tile-size)
            h  (double (:height (:grid world)))]
        (try
          (.setBlendFunction batch GL20/GL_SRC_ALPHA GL20/GL_ONE)
          (doseq [{:keys [pos radius color intensity]} (light/lights world bounds)]
            (let [[cx cy]   pos
                  [r g b]   color
                  side      (* 2.0 (double radius) ts)
                  ;; centered on the light's CELL center, with the world layers'
                  ;; (height-1-y) flip
                  px        (- (* (double cx) ts) (- (/ side 2.0) (/ ts 2.0)))
                  py        (- (* (- h (double cy) 1.0) ts) (- (/ side 2.0) (/ ts 2.0)))]
              (.setColor batch (float r) (float g) (float b)
                         (float (* (double intensity) scale)))
              (.draw batch glow (float px) (float py) (float side) (float side))))
          (finally
            (.setBlendFunction batch GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA)
            (.setColor batch Color/WHITE)))))))
