(ns sim.render.layers.zones
  "Zone floor overlay: translucent fills on zoned cells, in the color of their kind (point
   :zone), plus the live drag-preview rectangle while placing. Drawn just above terrain so flora /
   items / pawns render on top.

   drag-preview-cells is pure (tested in sim.zones-layer-test); draw is the untested GL view."
  (:require
   [sim.plug               :as plug]
   [sim.render.layers.tint :as tint]
   [sim.ui-state           :as ui]
   [sim.zone               :as zone])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn- made [[r g b a]] (Color. (float r) (float g) (float b) (float a)))
(def ^:private colors "() -> {kind of zone, its color}." (plug/view :zone #(into {} (map (juxt :id (comp made :color))) %)))
(def ^:private plain  (made zone/plain-color))
(def ^:private selected-color      (Color. 1.0 1.0 1.0 0.18)) ; over the selected zone
(def ^:private preview-color       (Color. 0.4 0.9 0.5 0.45)) ; brighter add preview
(def ^:private erase-preview-color (Color. 0.95 0.35 0.3 0.45)) ; red erase preview

(defn drag-preview-cells
  "Cells the in-progress drag spans, or nil. Pure geometry (does NOT filter
   passability: that happens at commit, in sim.zone/paint)."
  [ui-drag]
  (when-let [{:keys [start current]} ui-drag]
    (zone/cells-in-rect start current)))

(defn draw
  "Fill the cells of every zone, the selected one twice, then the live drag preview on top."
  [world ^SpriteBatch batch tile-size bounds ^Texture pixel]
  (let [height (:height (:grid world))
        fill!  (fn [cells color] (tint/cells! batch pixel color cells bounds tile-size height))]
    (doseq [{:keys [id kind cells]} (zone/zones world)]
      (fill! cells (get (colors) kind plain))
      (when (= id (ui/selected-zone))
        (fill! cells selected-color)))
    (let [d (ui/drag)]
      (when-let [cells (drag-preview-cells d)]
        (fill! cells (if (:erase? d) erase-preview-color preview-color))))))
