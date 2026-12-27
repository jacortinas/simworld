(ns sim.render.layers.shadows
  "What seats things on the ground: a soft ellipse under every plant and fire, and a soft edge
   round where people, furniture and goods touch it (sim.render.contact). Walls have theirs from the light
   (sim.render.layers.lighting).

   Drawn as one sub-pass immediately BEFORE the bodies: a shadow drawn after them would land on
   top of one already blitted. It walks the SAME bodies the body pass walks (sim.render.bodies has
   them once for this frame), and all the math is pure and elsewhere, so this layer is a
   dumb blitter. The two pictures are two textures, hence one round for each.

   Degrades to a no-op before sprites/load! has run, like every other layer."
  (:require
   [sim.defs           :as defs]
   [sim.render.contact :as contact]
   [sim.render.crowd   :as crowd]
   [sim.render.layers.buildings :as buildings]
   [sim.render.sprites :as sprites]
   [sim.render.bodies])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (sim.render.bodies Body)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(def ^:private ^:const blob-strength
  "Black at low alpha. Biased LOW on purpose: shadows are meant to seat bodies on
   the ground, and a heavier value pools into a gray haze at far zoom and
   double-darkens cells that already carry a zone or designation tint."
  0.26)

(def box-color "Of the soft edge round what stands on the ground, at full strength."
  (Color. 0.03 0.02 0.07 (float contact/box-strength)))

(defn draw-boxes!
  "The soft edge round each of `boxes`, see sim.render.contact, as strong as `strength`."
  [^SpriteBatch batch boxes strength tile-size]
  (when-let [^Texture corner (sprites/corner)]
    (.setColor batch (.-r ^Color box-color) (.-g ^Color box-color) (.-b ^Color box-color)
               (float (* (double contact/box-strength) (double strength))))
    (let [p (double-array contact/patch-numbers)]
      (doseq [box boxes]
        (contact/put-patches! p box tile-size)
        (dotimes [i 9]
          (let [k (* 8 i)]
            (.draw batch corner (float (aget p k)) (float (aget p (+ k 1))) (float (aget p (+ k 2))) (float (aget p (+ k 3)))
                   (float (aget p (+ k 4))) (float (aget p (+ k 5))) (float (aget p (+ k 6))) (float (aget p (+ k 7))))))))
    (.setColor batch Color/WHITE)))

(defn- box-of
  "Where `b` touches the ground, if it is a person or furniture. Nobody does in a bed, or when
   carried."
  [world ^Body b tile-size height]
  (let [e (.-e b) ^Person p (.-person b)]
    (cond
      (.-box_QMARK_ b)
      (contact/furniture-box e (sprites/drawn (:graphic e) {:seed (buildings/variant e) :opened? (:opened? e)}) tile-size height)
      (and p (not= :tucked-in (.-pose p)) (not (:carried-by e)))
      (contact/person-box (crowd/body-rect world p tile-size height) (= :lying (.-pose p)) tile-size))))

(defn draw
  "The shadows of `standing`, the bodies of the frame (sim.render.bodies), as strong as `strength` (0 to 1). What
   lies on the ground has its own already (sim.render.layers.goods)."
  [world ^SpriteBatch batch ^objects standing strength tile-size]
  (when-let [^TextureRegion blob (when (pos? (double strength)) (sprites/blob-region))]
    (let [height (:height (:grid world)) ts (double tile-size)]
      (.setColor batch (float 0.0) (float 0.0) (float 0.0) (float (* (double blob-strength) (double strength))))
      (dotimes [i (alength standing)]
        (when-let [^doubles s (.-shadow ^Body (aget standing i))]
          (.draw batch blob (float (* ts (aget s 0))) (float (* ts (aget s 1))) (float (* ts (aget s 2))) (float (* ts (aget s 3))))))
      (draw-boxes! batch (keep #(box-of world % tile-size height) standing) strength tile-size))))
