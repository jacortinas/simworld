(ns sim.render.layers.glow
  "Additive light glows: one soft radial gradient per emitter, drawn immediately AFTER
   the ambient tint, in a strip for every row of cells it falls on, since a wall stops it.

   ORDER DECISION. The alternative was to punch holes in the tint by subtracting
   lit areas from its alpha, which needs either per-cell tint geometry (defeating
   the one-quad tint) or a stencil/shader. Adding light on top is a few quads
   per light, composes correctly with any number of overlapping lights, and is the
   physically right operator: light ADDS, it does not un-darken. The cost is that
   several overlapping fires can wash toward white at the center, bounded by
   keeping :intensity under 1.0 and by the day/night fade.

   Because the tint alpha is what scales the glow (sim.render.daynight/world-glow-scale),
   lights in the open vanish at noon and bloom at midnight with no branching here. Under a
   roof it is never quite day, so there they always show.

   BLEND SAFETY. This is the ONE pass that changes the batch's blend function.
   SpriteBatch flushes on a blend change, so the restore is correct and cheap, and
   it lives in a finally: leaving the batch additive would render every later
   layer AND the entire UI (which shares this batch) wrong."
  (:require
   [sim.render.daynight :as daynight]
   [sim.render.light    :as light]
   [sim.render.roof-shade :as roof-shade]
   [sim.render.sprites  :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color GL20)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(defonce ^:private cache (atom nil))    ; {:made-from :runs {light-id [[x y n dim?] ...]}}

(defn- runs-of
  "light/runs, kept for as long as the map is the same: a light stays where it was built."
  [world {:keys [id] :as light}]
  (let [now (roof-shade/made-from world)]
    (when-not (roof-shade/same? (:made-from @cache) now)
      (reset! cache {:made-from now :runs {}}))
    (or (get-in @cache [:runs id])
        (let [runs (light/runs world light)]
          (swap! cache assoc-in [:runs id] runs)
          runs))))

(defn- draw-light
  "The gradient round the middle of the light's cell, cut to the stretches it falls on."
  [^SpriteBatch batch ^TextureRegion glow world ts height {:keys [pos radius color intensity] :as light}]
  (let [ts      (double ts)
        [cx cy] pos
        [r g b] color
        side    (* 2.0 (double radius))
        left    (- (+ (double cx) 0.5) (double radius))
        top     (- (+ (double cy) 0.5) (double radius))
        inside  (fn [v from] (min (+ (double from) side) (max (double from) (double v))))
        u       (fn [x] (+ (.getU glow) (* (- (.getU2 glow) (.getU glow)) (/ (- (double x) left) side))))
        v       (fn [y] (+ (.getV glow) (* (- (.getV2 glow) (.getV glow)) (/ (- (double y) top) side))))
        by-dim  {true (daynight/world-glow-scale world true) false (daynight/world-glow-scale world false)}]
    (doseq [[x y n dim?] (runs-of world light)
            :let  [scale (double (by-dim dim?))]
            :when (pos? scale)]
      (let [x0 (double (inside x left)) x1 (double (inside (+ (long x) (long n)) left))
            y0 (double (inside y top))  y1 (double (inside (inc (long y)) top))]
        (.setColor batch (float r) (float g) (float b) (float (* (double intensity) scale)))
        ;; the map counts y down, the screen up: the lower edge first
        (.draw batch (.getTexture glow)
               (float (* x0 ts)) (float (* (- (double height) y1) ts))
               (float (* (- x1 x0) ts)) (float (* (- y1 y0) ts))
               (float (u x0)) (float (v y1)) (float (u x1)) (float (v y0)))))))

(defn draw
  "Blit an additive glow for every visible light, but not through walls. No-op when there is
   none, and before sprites/load! has generated the gradient."
  [world ^SpriteBatch batch tile-size bounds]
  (let [glow   (sprites/glow-region)
        lights (when glow (light/lights world bounds))]
    (when (seq lights)
      (try
        (.setBlendFunction batch GL20/GL_SRC_ALPHA GL20/GL_ONE)
        (doseq [l lights]
          (draw-light batch glow world tile-size (:height (:grid world)) l))
        (finally
          (.setBlendFunction batch GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA)
          (.setColor batch Color/WHITE))))))
