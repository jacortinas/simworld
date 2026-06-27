(ns sim.render.layers.terrain
  "Terrain layer: per tile, a base color quad (the terrain's :color) then the
   detail sprite on top, resolved through the terrain def's :graphic. Transparent
   '(no bg)' sprites let the base show; opaque ones cover it. Pure function of
   (world, batch, tile-size, pixel, now-ms); now-ms lets an animated terrain
   graphic (water) pick its frame, a render lie on real-time."
  (:require
   [sim.tile :as tile]
   [sim.defs :as defs]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw
  "Draw the terrain over the visible tile rect `[x0 y0 x1 y1]` (viewport culling:
   only on-screen cells), in `block`-by-`block` cells. Each block is ONE base color
   quad (sampling its corner cell), so the quad count stays bounded when zoomed out
   (LOD). The detail sprite is drawn per cell ONLY when `detail?` (few cells on
   screen, i.e. zoomed in) AND block is 1, the textured draws are the expensive
   part, so they fire only when cheap. Both inputs come from sim.render.cull."
  [world ^SpriteBatch batch tile-size ^Texture pixel now-ms [x0 y0 x1 y1] detail? block]
  (let [grid   (:grid world)
        height (long (:height grid))
        ts     (long tile-size)
        b      (long block)
        cells? (and detail? (= b 1))
        x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
        ;; snap the block iteration to a GLOBAL block grid so a block's sampled
        ;; corner cell is stable as you pan (else the colors shimmer at far zoom).
        sx (- x0 (mod x0 b)) sy (- y0 (mod y0 b))]
    (loop [y sy]
      (when (<= y y1)
        (let [bh (min b (inc (- y1 y)))]              ; clamp block to the visible edge
          (loop [x sx]
            (when (<= x x1)
              (let [bw      (min b (inc (- x1 x)))
                    t       (tile/tile-at grid x y)    ; corner cell represents the block
                    px      (* x ts)
                    py      (* (- height y bh) ts)     ; Y-flip: block bottom row = y+bh-1
                    [r g b'] (tile/terrain-color t)]
                ;; 1. base color quad covering the whole block (1x1 when zoomed in)
                (.setColor batch (float r) (float g) (float b') (float 1.0))
                (.draw batch pixel (float px) (float py) (float (* bw ts)) (float (* bh ts)))
                ;; 2. detail sprite, per cell, only when zoomed in (cells? => b==1)
                (when cells?
                  (sprites/draw-graphic! batch (:graphic (defs/terrain t)) [px (* (- height y 1) ts)] ts now-ms)))
              (recur (+ x b))))
          (recur (+ y b)))))))
