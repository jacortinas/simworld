(ns sim.render.layers.selection
  "World-space selection marker: a box outline around each one that is chosen, of
   ANY selectable kind. Replaces the pawn-tint stopgap that lived in
   sim.render.layers.pawns.

   Same discipline as the debug layer: selection-box-rects is pure geometry
   (tested headless in sim.selection-layer-test); draw is the untested GL view.
   A person is framed by their drawn body (sim.render.body), the very shape a click has
   to hit; everything else by its cells. Reuses the shared 1px pixel texture
   for solid rects; resets the batch tint to white when done."
  (:require
   [sim.ui-state      :as ui]
   [sim.entity        :as entity]
   [sim.gloom         :as gloom]
   [sim.render.body   :as body]
   [sim.render.interp :as interp])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

;; Outline thickness in world px. Public so the geometry test derives expected
;; rects from it. ^:const flag (not a type hint) avoids the ^double-on-def trap.
(def ^:const box-thickness 2.0)

(def ^:const ^:private around-body
  "World px between a body and its box, so that the line does not run over an elbow."
  2.0)

(def ^:private box-color (Color. 1.0 0.85 0.2 0.95)) ; amber, like the debug goal

(defn selection-box-rects
  "Four thin edge rects [x y w h] (doubles, world px) framing a `bw` x `bh` box
   at bottom-left `[px py]`. The 2-arg form frames a single `tile-size` square
   (the common case); the 3-arg form takes explicit box dims to frame a
   multi-cell building's footprint. The Y-flip and any glide are applied upstream
   by sim.render.interp/draw-pos. Order: bottom, top, left, right."
  ([anchor tile-size] (selection-box-rects anchor tile-size tile-size))
  ([[px py] bw bh]
   (let [bw (double bw)
         bh (double bh)
         t  box-thickness
         px (double px)
         py (double py)]
     [[px              py              bw t]    ; bottom edge
      [px              (- (+ py bh) t) bw t]    ; top edge
      [px              py              t  bh]   ; left edge
      [(- (+ px bw) t) py              t  bh]]))) ; right edge

(defn frame
  "[x y w h] in world px of what the box goes around: a person's body, or the cells of
   anything else."
  [world ent tile-size]
  (let [height (:height (:grid world))
        ts     (double tile-size)]
    (if (= :pawn (:kind ent))
      (let [[x y w h] (body/rect world ent ts height)
            gap       (double around-body)]
        [(- (double x) gap) (- (double y) gap) (+ (double w) (* 2 gap)) (+ (double h) (* 2 gap))])
      (let [[px py] (interp/draw-pos ent tile-size height)
            ;; only buildings carry a footprint; everything else is a 1x1 tile.
            [w h]   (if (= :building (:kind ent)) (:size ent [1 1]) [1 1])]
        ;; grid +y is DOWN in world px (the height-1-y flip), so a footprint
        ;; taller than 1 drops its box bottom (h-1) tiles below the origin.
        [px (- (double py) (* (dec (long h)) ts)) (* (long w) ts) (* (long h) ts)]))))

(defn- draw-box
  "The box the player is drawing, its line as thick on the screen at any zoom."
  [^SpriteBatch batch tile-size height ^Texture pixel]
  (when-let [{[ax ay] :from [bx by] :to} (ui/box)]
    (let [ts   (double tile-size)
          at   (fn [x y] [(* (double x) ts) (* (- (double height) (double y)) ts)])
          [x0 y0] (at (min (double ax) (double bx)) (max (double ay) (double by)))
          [x1 y1] (at (max (double ax) (double bx)) (min (double ay) (double by)))
          w (- (double x1) (double x0)) h (- (double y1) (double y0))
          t (* 1.5 (double (:zoom (ui/camera))))
          rect! (fn [x y w h] (.draw batch pixel (float x) (float y) (float w) (float h)))]
      (.setColor batch (float 1) (float 1) (float 1) (float 0.10))
      (rect! x0 y0 w h)
      (.setColor batch (float 1) (float 1) (float 1) (float 0.85))
      (rect! x0 y0 w t) (rect! x0 (- (double y1) t) w t)
      (rect! x0 y0 t h) (rect! (- (double x1) t) y0 t h))))

(defn draw
  "Draw a box around each of the chosen, but for those who are gone or have no :pos (e.g. a
   carried item), and the one the player is drawing. It glides with a moving pawn."
  [world ^SpriteBatch batch tile-size ^Texture pixel]
  (doseq [id   (ui/chosen)
          :let [ent (entity/entity world id)]
          ;; a carried item has no :pos, somebody carried does; a stranger may have gone out of sight
          :when (and (:pos ent) (not (gloom/out-of-sight? world ent)))]
    (let [[fx fy fw fh] (frame world ent tile-size)]
      (.setColor batch box-color)
      (doseq [[x y rw rh] (selection-box-rects [fx fy] fw fh)]
        (.draw batch pixel (float x) (float y) (float rw) (float rh)))))
  (draw-box batch tile-size (:height (:grid world)) pixel)
  (.setColor batch Color/WHITE))
