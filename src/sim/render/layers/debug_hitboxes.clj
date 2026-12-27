(ns sim.render.layers.debug-hitboxes
  "What the mouse can hit, and what a colonist can walk into (gated :debug-hitboxes?, F5):
   every shape on the map that answers to a click, outlined in the color of its kind, and
   every area that sets something off (sim.trigger), with what that is. A person's shape is their drawn body
   (sim.render.body), washed as far out as a click still counts; everything else is taken by
   its cells. What the next click would take is filled in.

   A new kind of shape is one more entry in `shapes` and a color. `shapes` is pure and tested;
   the drawing is not."
  (:require
   [sim.defs                    :as defs]
   [sim.entity                  :as entity]
   [sim.inspect                 :as inspect]
   [sim.render.blocks           :as blocks]
   [sim.render.body             :as body]
   [sim.render.cull             :as cull]
   [sim.render.layers.selection :as selection]
   [sim.render.zsort            :as zsort]
   [sim.ui-state                :as ui]
   [sim.ui.size                 :as size]
   [sim.ui.panel                :as panel]
   [sim.ui.pawn-labels          :as pawn-labels])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private colors
  {:pawn     [0.20 0.95 1.00]
   :item     [1.00 0.90 0.25]
   :tree     [0.35 1.00 0.35]
   :building [1.00 0.50 0.20]
   :entered  [1.00 0.25 0.85]     ; an area that waits for somebody to walk in,
   :seen     [0.65 0.45 1.00]})   ; and one that waits to be seen

(defn- cells-rect
  "[x y w h] in pixels of the rectangle of cells [x y w h]."
  [[x y w h] ts height]
  (let [ts (double ts)]
    [(* ts (double x)) (* ts (- (double height) (double y) (double h)))
     (* ts (double w)) (* ts (double h))]))

(defn- areas
  "The shape of every area that sets something off, the widest first, so that none is
   hidden under another."
  [world ts height]
  (->> (:triggers world)
       (map (fn [{:keys [script area]}]
              {:kind  (:fires (defs/script script))
               :rect  (cells-rect area ts height)
               :label (name script)}))
       (sort-by (fn [{[_ _ w h] :rect}] (- (* (double w) (double h)))))))

(defn shapes
  "[{:id :kind :rect [x y w h]} ...] in world pixels: every area that sets something off, with
   the :label of what, and then all that can be clicked on within the visible `bounds`;
   people last, so that they are drawn on top."
  [world bounds ts height]
  (let [near? #(and (:pos %) (cull/in-bounds? (zsort/expand-bounds bounds blocks/reach) (:pos %)))
        shape (fn [rect] #(hash-map :id (:id %) :kind (:kind %) :rect (rect %)))]
    (concat (areas world ts height)
            (->> (concat (entity/buildings world) (entity/trees world) (entity/items world))
                 (filter near?)
                 (map (shape #(cells-rect (into (:pos %) (:size % [1 1])) ts height))))
            (->> (entity/pawns world)
                 (filter near?)
                 (map (shape #(body/rect world % ts height)))))))

(defn draw
  "Outline every shape and fill the one under the mouse, when :debug-hitboxes? is on. An area
   that sets something off is washed all over."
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
          (cond
            (and id (= id target)) (fill! color 0.45 ground)
            (= :pawn kind)         (fill! color 0.15 ground)
            (nil? id)              (fill! color 0.12 ground))
          (doseq [edge (selection/selection-box-rects [x y] w h)]
            (fill! color 0.9 edge))))
      (.setColor batch Color/WHITE))))

(defn draw-labels
  "The name of its script in the top left corner of every area that sets something off, when
   :debug-hitboxes? is on. In the UI pass, so that it can be read at any zoom."
  [^SpriteBatch batch world ts]
  (when (ui/debug-hitboxes?)
    (let [[vw vh] (size/window)]
      (doseq [{:keys [label] [x y _ h] :rect} (areas world ts (:height (:grid world)))
              :let [[sx sy] (size/over-map (pawn-labels/world->screen (ui/camera) vw vh x (+ (double y) (double h))))]]
        (panel/text-over-map! batch label (+ (double sx) 3.0) (- (double sy) 3.0) 14 false (panel/color :ink))))))
