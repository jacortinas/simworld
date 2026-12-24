(ns sim.render.layers.roof
  "Roof overlay (F4, the Roof button, or a roof tool in hand): a green wash over every
   roofed cell, darker under an overhead mountain, as in RimWorld; and orange where the player
   wants it gone. RimWorld does not show it by itself with the tools. What nobody has seen is left out. A pure VIEW of (:roof-grid
   world); its GL fill is not unit-tested."
  (:require
   [sim.render.roof-shade :as roof-shade]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn shown?
  "Does the player want to see the roofs? Whoever paints where one goes, or comes off, does."
  []
  (boolean (or (ui/debug-roof?) (#{:roof-area :no-roof-area} (ui/mode)))))

(defn draw
  "Tint each roofed cell by the kind of its roof. Resets the batch tint when done."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (when (shown?)
    (when-let [rg (:roof-grid world)]
      (let [width  (long (:width rg))
            height (long (:height rg))
            ts     (double ts)]
        (dotimes [x width]
          (dotimes [y height]
            (when-let [v (roof-shade/overlay world x y)]
              (let [px (* (double x) ts)
                    py (* (double (- height 1 y)) ts)]
                (let [[r g b a] (roof-shade/overlay-colors v)]
                  (.setColor batch (float r) (float g) (float b) (float a)))
                (.draw batch pixel (float px) (float py) (float ts) (float ts))))))
        (.setColor batch Color/WHITE)))))
