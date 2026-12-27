(ns sim.render.layers.zones
  "Zone floor overlay: translucent fills on zoned cells, green for a stockpile and earthy for
   a field, plus the live drag-preview rectangle while placing. Drawn just above terrain so flora /
   items / pawns render on top.

   drag-preview-cells is pure (tested in sim.zones-layer-test); draw is the untested GL view."
  (:require
   [sim.render.layers.tint :as tint]
   [sim.ui-state           :as ui]
   [sim.zone               :as zone])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:private zone-colors
  {:stockpile (Color. 0.2 0.8 0.3 0.30)         ; translucent green
   :growing   (Color. 0.36 0.22 0.10 0.42)})    ; turned earth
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
      (fill! cells (zone-colors kind))
      (when (= id (ui/selected-zone))
        (fill! cells selected-color)))
    (let [d (ui/drag)]
      (when-let [cells (drag-preview-cells d)]
        (fill! cells (if (:erase? d) erase-preview-color preview-color))))))
