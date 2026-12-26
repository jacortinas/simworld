(ns sim.render.layers.debug-hitboxes
  "What the mouse can hit (gated :debug-hitboxes?, F5): every shape on the map that answers
   to a click, outlined in the color of its kind. A person's shape is their drawn body
   (sim.render.body), washed as far out as a click still counts; everything else is taken by
   its cells. What the next click would take is filled in.

   A new kind of shape (an area that sets something off, say) is one more entry in `shapes`
   and a color. `shapes` is pure and tested; the drawing is not."
  (:require
   [sim.entity                  :as entity]
   [sim.inspect                 :as inspect]
   [sim.render.body             :as body]
   [sim.render.cull             :as cull]
   [sim.render.layers.selection :as selection]
   [sim.render.zsort            :as zsort]
   [sim.ui-state                :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private colors
  {:pawn     [0.20 0.95 1.00]
   :item     [1.00 0.90 0.25]
   :tree     [0.35 1.00 0.35]
   :building [1.00 0.50 0.20]})

(defn- cells-rect
  "[x y w h] of the cells `e` stands on."
  [e ts height]
  (let [[x y] (:pos e)
        [w h] (:size e [1 1])
        ts    (double ts)]
    [(* ts (double x)) (* ts (- (double height) (double y) (double h)))
     (* ts (double w)) (* ts (double h))]))

(defn shapes
  "[{:id :kind :rect [x y w h]} ...] in world pixels, of all that can be clicked on within
   the visible `bounds`; people last, so that they are drawn on top."
  [world bounds ts height]
  (let [near? #(and (:pos %) (cull/in-bounds? (zsort/expand-bounds bounds zsort/margin-cells) (:pos %)))
        shape (fn [rect] #(hash-map :id (:id %) :kind (:kind %) :rect (rect %)))]
    (concat (->> (concat (entity/buildings world) (entity/trees world) (entity/items world))
                 (filter near?)
                 (map (shape #(cells-rect % ts height))))
            (->> (entity/pawns world)
                 (filter near?)
                 (map (shape #(body/rect world % ts height)))))))

(defn draw
  "Outline every shape and fill the one under the mouse, when :debug-hitboxes? is on."
  [world ^SpriteBatch batch bounds ts ^Texture pixel]
  (when (ui/debug-hitboxes?)
    (let [height (:height (:grid world))
          near   (ui/click-slack ts)
          slack  (* (double ts) near)
          target (when-let [tile (ui/hover)]
                   (:id (first (inspect/selectable-at world tile (ui/hover-point) near))))
          fill!  (fn [[r g b] a [x y w h]]
                   (.setColor batch (float r) (float g) (float b) (float a))
                   (.draw batch pixel (float x) (float y) (float w) (float h)))]
      (doseq [{:keys [id kind rect]} (shapes world bounds ts height)]
        (let [color    (colors kind [1.0 1.0 1.0])
              [x y w h] rect
              ground   (if (= :pawn kind)
                         [(- (double x) slack) (- (double y) slack)
                          (+ (double w) (* 2 slack)) (+ (double h) (* 2 slack))]
                         rect)]
          (when (or (= :pawn kind) (= id target))
            (fill! color (if (= id target) 0.45 0.15) ground))
          (doseq [edge (selection/selection-box-rects [x y] w h)]
            (fill! color 0.9 edge))))
      (.setColor batch Color/WHITE))))
