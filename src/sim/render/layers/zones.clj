(ns sim.render.layers.zones
  "Zone floor overlay: translucent fills on zoned cells, green for a stockpile and earthy for
   a field, plus the live drag-preview rectangle while placing. Drawn just above terrain so flora /
   items / pawns render on top.

   Same discipline as sim.render.layers.selection: cell-rect / cells->rects /
   drag-preview-cells are pure geometry (tested in sim.zones-layer-test); draw is
   the untested GL view. Reuses the shared 1px pixel texture for solid rects and
   the (grid-height-1-y) Y-flip so fills register with the sprites underneath."
  (:require
   [sim.ui-state :as ui]
   [sim.zone     :as zone])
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

(defn cell-rect
  "Fill rect [px py w h] (world px, doubles) for tile [x y], with the
   (grid-height-1-y) Y-flip used by every world layer."
  [[x y] tile-size grid-height]
  (let [ts (double tile-size)]
    [(* (double x) ts)
     (* (double (- (long grid-height) (long y) 1)) ts)
     ts ts]))

(defn cells->rects
  "Fill rects for a set/seq of cells."
  [cells tile-size grid-height]
  (mapv #(cell-rect % tile-size grid-height) cells))

(defn drag-preview-cells
  "Cells the in-progress drag spans, or nil. Pure geometry (does NOT filter
   passability: that happens at commit, in sim.zone/paint)."
  [ui-drag]
  (when-let [{:keys [start current]} ui-drag]
    (zone/cells-in-rect start current)))

(defn draw
  "Fill the cells of every zone, the selected one twice, then the live drag preview on top.
   Resets the batch tint to white when done."
  [world ^SpriteBatch batch tile-size ^Texture pixel]
  (let [height (long (:height (:grid world)))
        fill!  (fn [cells ^Color color]
                 (.setColor batch color)
                 (doseq [[x y w h] (cells->rects cells tile-size height)]
                   (.draw batch pixel (float x) (float y) (float w) (float h))))]
    (doseq [{:keys [id kind cells]} (zone/zones world)]
      (fill! cells (zone-colors kind))
      (when (= id (ui/selected-zone))
        (fill! cells selected-color)))
    (let [d (ui/drag)]
      (when-let [cells (drag-preview-cells d)]
        (fill! cells (if (:erase? d) erase-preview-color preview-color))))
    (.setColor batch Color/WHITE)))
