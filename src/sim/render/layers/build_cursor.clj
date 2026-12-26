(ns sim.render.layers.build-cursor
  "Placement preview for the tools that place a building (:builds in sim.tools): a
   translucent quad per cell, green if placeable, red if not. Pure cell-rect is tested
   headless; the GL fill mirrors layers/zones.clj and is not unit-tested."
  (:require
   [sim.command  :as command]
   [sim.defs     :as defs]
   [sim.tools    :as tools]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const tile-size 32)

(def ^:private can-place-color  (Color. 0.2 0.9 0.2 0.40))  ; translucent green
(def ^:private no-place-color   (Color. 0.9 0.2 0.2 0.40))  ; translucent red

(defn cell-rect
  "Bottom-left [x y w h] pixel rect for tile (tx, ty) on an h-tall grid, with the
   (height-1-y) Y-flip the world layers use."
  [tx ty height tile-size]
  (let [ts (double tile-size)]
    [(* (double tx) ts)
     (* (double (- (long height) 1 (long ty))) ts)
     ts ts]))

(defn- footprint-cells
  "Cells of the [w h] rect anchored at origin [ox oy]."
  [[ox oy] [w h]]
  (for [dy (range h) dx (range w)] [(+ (long ox) (long dx)) (+ (long oy) (long dy))]))

(defn draw
  "Tinted placement preview, green when can-place?, red when not. During a wall DRAG
   each cell of the line answers for itself (it is its own building); during a door drag
   the whole span does (it is one). Just hovering shows the building's footprint. No-op
   when the active tool builds nothing. Resets the batch tint when done."
  [world ^SpriteBatch batch ts ^Texture pixel]
  (when-let [def-id (:builds (tools/tool (ui/mode)))]
    (let [height     (long (:height (:grid world)))
          draw-cells (fn [cells ok?]
                       (.setColor batch ^Color (if ok? can-place-color no-place-color))
                       (doseq [[cx cy] cells]
                         (let [[x y w h] (cell-rect cx cy height ts)]
                           (.draw batch pixel (float x) (float y) (float w) (float h))))
                       (.setColor batch Color/WHITE))]
      (if-let [{:keys [start current]} (ui/drag)]
        (let [[origin size] (command/door-span start current)
              cells         (footprint-cells origin size)]
          (if (= :build-door (ui/mode))
            (draw-cells cells (command/can-place? world def-id origin size))
            (doseq [cell cells]
              (draw-cells [cell] (command/can-place? world def-id cell)))))
        (when-let [origin (ui/hover)]
          (draw-cells (footprint-cells origin (:size (defs/thing def-id) [1 1]))
                      (command/can-place? world def-id origin)))))))
