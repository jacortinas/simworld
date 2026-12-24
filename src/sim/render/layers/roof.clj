(ns sim.render.layers.roof
  "Roof overlay (gated :debug-roof?, F4): tints every roofed cell so the
   indoor/outdoor map reads at a glance. :thick (overhead mountain) and :thin
   (constructed) get distinct hues. A pure VIEW of (:roof-grid world); like the
   other debug overlays its GL fill is not unit-tested (the roof model itself is
   covered by sim.roof-test). Mirrors layers/debug-rooms."
  (:require
   [sim.fog      :as fog]
   [sim.roof     :as roof]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

;; :thick reads as cool slate (stone overhead), :thin as warm tan (built planks).
(def ^:const ^:private thick-alpha 0.40)
(def ^:const ^:private thin-alpha  0.33)

(defn draw
  "When :debug-roof? is on, fill each roofed cell with a tint keyed by roof type.
   Resets the batch tint when done."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (when (ui/debug-roof?)
    (when-let [rg (:roof-grid world)]
      (let [width  (long (:width rg))
            height (long (:height rg))
            ts     (double ts)]
        (dotimes [x width]
          (dotimes [y height]
            (when-let [v (when-not (fog/fogged? (:grid world) x y) (roof/roof-at rg x y))]
              (let [px (* (double x) ts)
                    py (* (double (- height 1 y)) ts)]
                (if (= v :thick)
                  (.setColor batch (float 0.30) (float 0.34) (float 0.46) (float thick-alpha))
                  (.setColor batch (float 0.78) (float 0.64) (float 0.40) (float thin-alpha)))
                (.draw batch pixel (float px) (float py) (float ts) (float ts))))))
        (.setColor batch Color/WHITE)))))
