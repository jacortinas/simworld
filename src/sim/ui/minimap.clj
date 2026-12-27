(ns sim.ui.minimap
  "Top-right minimap: the whole map at a glance, with a viewport rectangle
   showing where the camera is and colored dots for the things that move.
   Wave 3 of the UI campaign, and the cheapest 'modern' feature on the board:
   the FBO terrain cache is ALREADY a mipmapped texture of the entire map
   (terrain-cache/snapshot), so the base image is one extra blit, not a second
   render path.

   It owns the :minimap slot of the top-right column, between the overlay
   toggles and the alert stack. Pure core: map-rect (aspect-fit the map into
   the panel), world->mini / mini->world (the coordinate bridge, both in
   world PIXELS so no tile math leaks in), tile-center-px (the render Y-flip
   for dot placement). GL edge: draw + click.

   DOTS are a provider registry, the alert-detector pattern: each entry is
   (world) -> [tile ...] plus a color/size, so threats, wildlife or blueprints
   later are one entry each, never an edit to draw. Click warps the camera to
   the clicked world point; drag-to-pan is deferred (touchDragged does not
   flow through on-ui-click, and the click warp covers the need)."
  (:require
   [sim.entity               :as entity]
   [sim.gloom                :as gloom]
   [sim.health               :as health]
   [sim.plug                 :as plug]
   [sim.render.layers.lighting :as lighting-layer]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.ui-state             :as ui]
   [sim.ui.size  :as size]
   [sim.ui.layout            :as layout]
   [sim.ui.old-panel             :as panel]
   [sim.world                :as world])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:const panel-w 160)
(def ^:const panel-h 160)

(defn panel-rect
  "Pure: the minimap panel's [x y w h] in its top-right column slot."
  [vw vh]
  (let [[x y] (layout/slot :top-right :minimap vw vh panel-w panel-h)]
    [x y panel-w panel-h]))

(defn map-rect
  "Pure: the [x y w h] the map texture occupies inside content rect `crect`,
   aspect-fit and centered (a square map in a square panel fills it; a wide
   map letterboxes)."
  [[cx cy cw ch] w-px h-px]
  (let [s  (min (/ (double cw) (double w-px)) (/ (double ch) (double h-px)))
        mw (* (double w-px) s)
        mh (* (double h-px) s)]
    [(+ (double cx) (/ (- (double cw) mw) 2.0))
     (+ (double cy) (/ (- (double ch) mh) 2.0))
     mw mh]))

(defn world->mini
  "Pure: world-pixel (wx,wy) -> panel coords inside `mrect` (the map-rect)."
  [[mx my mw mh] w-px h-px wx wy]
  [(+ (double mx) (* (/ (double wx) (double w-px)) (double mw)))
   (+ (double my) (* (/ (double wy) (double h-px)) (double mh)))])

(defn mini->world
  "Pure: Y-up panel point (ux,uy) -> world-pixel [wx wy], or nil when the
   point lies outside `mrect`. The click-to-warp bridge."
  [[mx my mw mh] w-px h-px ux uy]
  (let [fx (/ (- (double ux) (double mx)) (double mw))
        fy (/ (- (double uy) (double my)) (double mh))]
    (when (and (<= 0.0 fx 1.0) (<= 0.0 fy 1.0))
      [(* fx (double w-px)) (* fy (double h-px))])))

(defn tile-center-px
  "Pure: tile [tx ty] -> its center in world pixels, with the render Y-flip
   against `grid-height` (the same transform every world layer applies)."
  [[tx ty] tile-size grid-height]
  (let [ts (double tile-size)]
    [(+ (* (double tx) ts) (/ ts 2.0))
     (+ (* (- (double grid-height) (double ty) 1.0) ts) (/ ts 2.0))]))

(defn clamp-rect
  "Pure: rect `[x y w h]` intersected with bounds rect `[bx by bw bh]`, or nil
   when they do not overlap. Keeps the viewport rectangle inside the map image
   when the camera overhangs the map edge."
  [[x y w h] [bx by bw bh]]
  (let [x1 (max (double x) (double bx))
        y1 (max (double y) (double by))
        x2 (min (+ (double x) (double w)) (+ (double bx) (double bw)))
        y2 (min (+ (double y) (double h)) (+ (double by) (double bh)))]
    (when (and (< x1 x2) (< y1 y2))
      [x1 y1 (- x2 x1) (- y2 y1)])))

;; --- dots -------------------------------------------------------------------

(defn- in-sight [world things] (remove #(gloom/out-of-sight? world %) things))

;; Later ones are drawn on top.
(plug/add-all! :minimap
  [{:id :buildings :color panel/note :px 2
    :tiles (fn [world] (keep :pos (in-sight world (entity/buildings world))))}
   {:id :strangers :color panel/stranger :px 3
    :tiles (fn [world] (keep :pos (in-sight world (remove entity/ours? (entity/pawns world)))))}
   {:id :colonists :color panel/label :px 3
    :tiles (fn [world] (keep :pos (remove health/dead? (entity/colonists world))))}])

;; --- GL edge ---------------------------------------------------------------

(defn- draw-frame!
  "1px hairline rectangle (the viewport indicator) via four thin quads."
  [^SpriteBatch batch ^Texture pixel ^Color color [x y w h]]
  (.setColor batch color)
  (.draw batch pixel (float x) (float y) (float w) (float 1))
  (.draw batch pixel (float x) (float (+ (double y) (double h) -1.0)) (float w) (float 1))
  (.draw batch pixel (float x) (float y) (float 1) (float h))
  (.draw batch pixel (float (+ (double x) (double w) -1.0)) (float y) (float 1) (float h))
  (.setColor batch Color/WHITE))

(defn draw
  "Draw the minimap for `world`. No-op until the terrain cache has baked
   (terrain-cache/snapshot -> nil only before the first :play frame)."
  [^SpriteBatch batch ^Texture pixel world tile-size]
  (when-let [{:keys [^TextureRegion region w-px h-px]} (terrain-cache/snapshot)]
    (let [vw    (size/width)
          vh    (size/height)
          prect (panel-rect vw vh)
          crect (panel/content-rect prect false)
          mrect (map-rect crect w-px h-px)
          [mx my mw mh] mrect
          gh    (:height (:grid world))]
      (panel/draw! batch pixel prect)
      (.draw batch region (float mx) (float my) (float mw) (float mh))
      (lighting-layer/draw-veil batch mrect)
      ;; dots: each provider's tiles, through the same world->mini bridge
      (doseq [{:keys [color px tiles]} (plug/entries :minimap)]
        (.setColor batch ^Color color)
        (doseq [tile (tiles world)]
          (let [[wx wy] (tile-center-px tile tile-size gh)
                [dx dy] (world->mini mrect w-px h-px wx wy)
                half    (/ (double px) 2.0)]
            (.draw batch pixel (float (- dx half)) (float (- dy half))
                   (float px) (float px)))))
      (.setColor batch Color/WHITE)
      ;; the camera's visible world rect, mapped into the panel and clamped
      (let [{:keys [x y zoom]} (ui/camera)
            z  (double zoom)
            [ww wh] (size/window)              ; the map is shown in window pixels
            vwx (* (double ww) z)
            vwy (* (double wh) z)
            [rx ry]  (world->mini mrect w-px h-px (- (double x) (/ vwx 2.0)) (- (double y) (/ vwy 2.0)))
            rw (* (/ vwx (double w-px)) (double mw))
            rh (* (/ vwy (double h-px)) (double mh))]
        (when-let [r (clamp-rect [rx ry rw rh] mrect)]
          (draw-frame! batch pixel panel/label r))))))

(defn click!
  "Offer screen click (sx,sy) to the minimap. A hit inside the map image warps
   the camera there; any hit on the panel consumes the click. Returns true if
   consumed."
  [sx sy]
  (when-let [{:keys [w-px h-px]} (terrain-cache/snapshot)]
    (let [vw    (size/width)
          vh    (size/height)
          prect (panel-rect vw vh)
          [px py pw ph] prect
          ux    (double sx)
          uy    (- (double vh) (double sy))]      ; touch is Y-down; flip once
      (when (and (<= (double px) ux (+ (double px) (double pw)))
                 (<= (double py) uy (+ (double py) (double ph))))
        (let [crect (panel/content-rect prect false)
              mrect (map-rect crect w-px h-px)]
          (when-let [[wx wy] (mini->world mrect w-px h-px ux uy)]
            (ui/center-camera! wx wy))
          true)))))
