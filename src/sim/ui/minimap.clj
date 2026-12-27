(ns sim.ui.minimap
  "The little map at the top right: all of the land, everybody on it, and a frame round what the
   camera shows. A click takes the camera there.

   The land is the picture of it that is kept anyway (terrain-cache/snapshot), drawn small. What
   moves is plugged in at the point :minimap, as dots. The sums are pure, in world pixels and y
   UP like the camera."
  (:require
   [sim.entity                 :as entity]
   [sim.gloom                  :as gloom]
   [sim.health                 :as health]
   [sim.plug                   :as plug]
   [sim.render.layers.lighting :as lighting-layer]
   [sim.render.terrain-cache   :as terrain-cache]
   [sim.ui-state               :as ui]
   [sim.ui.kit                 :as kit]
   [sim.ui.layout              :as layout]
   [sim.ui.size                :as size])
  (:import
   (com.badlogic.gdx.graphics Color)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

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
  [{:id :buildings :color :dim :px 2
    :tiles (fn [world] (keep :pos (in-sight world (entity/buildings world))))}
   {:id :strangers :color :stranger :px 3
    :tiles (fn [world] (keep :pos (in-sight world (remove entity/ours? (entity/pawns world)))))}
   {:id :colonists :color :ink :px 3
    :tiles (fn [world] (keep :pos (remove health/dead? (entity/colonists world))))}])

;; --- GL edge ----------------------------------------------------------------

(defn- view
  "What the camera shows, inside of `mrect`."
  [mrect w-px h-px]
  (let [{:keys [x y zoom]} (ui/camera)
        [ww wh] (size/window)                  ; the map is shown in pixels of the window
        w (* (double ww) (double zoom)) h (* (double wh) (double zoom))
        [rx ry] (world->mini mrect w-px h-px (- (double x) (/ w 2.0)) (- (double y) (/ h 2.0)))
        [_ _ mw mh] mrect]
    (clamp-rect [rx ry (* (/ w (double w-px)) (double mw)) (* (/ h (double h-px)) (double mh))] mrect)))

(defn- draw
  "The map in `rect`, y up. Nothing until the land has been drawn for the first time."
  [^SpriteBatch batch rect {:keys [world tile-size color fill!]}]
  (when-let [{:keys [^TextureRegion region w-px h-px]} (terrain-cache/snapshot)]
    (let [[mx my mw mh :as mrect] (map-rect rect w-px h-px)
          gh (:height (:grid world))]
      (.setColor batch Color/WHITE)
      (.draw batch region (float mx) (float my) (float mw) (float mh))
      (lighting-layer/draw-veil batch mrect)
      (doseq [{:keys [px tiles] c :color} (plug/entries :minimap)]
        (.setColor batch ^Color (color c))
        (doseq [tile (tiles world)]
          (let [[wx wy] (tile-center-px tile tile-size gh)
                [dx dy] (world->mini mrect w-px h-px wx wy)
                half    (/ (double px) 2.0)]
            (fill! (- (double dx) half) (- (double dy) half) px px))))
      (when-let [[x y w h] (view mrect w-px h-px)]
        (let [x (double x) y (double y) w (double w) h (double h) t (double (:hairline @size/now))]
          (.setColor batch ^Color (color :pick))
          (fill! x y w t) (fill! x (- (+ y h) t) w t)
          (fill! x y t h) (fill! (- (+ x w) t) y t h))))))

(defn- go! [[x y w h]]
  (when-let [{:keys [w-px h-px]} (terrain-cache/snapshot)]
    (let [[mx my] (size/mouse)
          top     (size/height)
          mrect   (map-rect [x (- top (+ (double y) (double h))) w h] w-px h-px)]
      (when-let [[wx wy] (mini->world mrect w-px h-px mx (- top (double my)))]
        (ui/center-camera! wx wy)))))

(defn- pane [{:keys [room]}]
  (let [[x y w h :as rect] (layout/little-map room)
        inner [(+ (long x) 4) (+ (long y) 4) (- (long w) 8) (- (long h) 8)]]
    (kit/pane :minimap rect {:frame {:fill :sunk}}
              [{:part :paint :rect inner :draw draw}
               (kit/press inner #(go! inner))])))

(plug/add! :pane {:id :minimap :order 40 :pane pane})
