(ns sim.ui.overlay-toggles
  "Top-right overlay-toggle cluster (RimWorld's view/play-settings buttons): a row
   of buttons that flip the dev/gameplay overlays the keyboard also toggles
   (backtick, F1..F4). Surfacing them as BUTTONS makes them discoverable, the keys
   stay as shortcuts. Anchored at :top-right per sim.ui.layout (global +
   interactive), one row BELOW the time-control cluster so the always-on controls
   group together on the right edge.

   Same pure-core / untested-draw split as sim.ui.time-controls:
     button-rects / hit-id   PURE geometry + hit-test (headless-tested)
     draw / click!           read live Gdx dims + ui-state, then toggle

   Each toggle is DATA: an id/label plus the ui-state predicate (is it on?) and
   mutator (flip it). Adding an overlay button is one entry in `specs`."
  (:require
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private bw 58)            ; button width
(def ^:const ^:private bh 22)            ; button height
(def ^:const ^:private gap 4)            ; space between buttons
;; Height of the time-control row this cluster tucks under (mirrors
;; sim.ui.time-controls bh); kept local so we do not couple to its internals.
(def ^:const ^:private time-row-h 22)

;; Buttons left -> right. Each carries the ui-state predicate (on?) and toggle.
;; The cluster width is DERIVED, so adding an overlay is one entry here.
(def ^:private specs
  [{:id :paths    :label "Paths"   :on? ui/debug?           :toggle ui/toggle-debug!}
   {:id :regions  :label "Regions" :on? ui/debug-regions?   :toggle ui/toggle-debug-regions?}
   {:id :pathgrid :label "Grid"    :on? ui/debug-pathgrid?  :toggle ui/toggle-debug-pathgrid?}
   {:id :rooms    :label "Rooms"   :on? ui/debug-rooms?     :toggle ui/toggle-debug-rooms?}
   {:id :roof     :label "Roof"    :on? ui/debug-roof?      :toggle ui/toggle-debug-roof?}])

(def ^:private cluster-w
  (+ (* bw (count specs)) (* gap (dec (count specs)))))

(defn button-rects
  "Pure: ordered [{:id :label :rect [x y w h]} ...] for the cluster anchored
   top-right of a `vw` x `vh` viewport, sitting ONE ROW below the time cluster.
   UI-cam coords (Y-up)."
  [vw vh]
  (let [[x0 y0] (layout/anchor :top-right vw vh cluster-w bh)
        y       (- (double y0) time-row-h gap)]   ; drop below the time-control row
    (first
     (reduce (fn [[acc x] {:keys [id label]}]
               [(conj acc {:id id :label label :rect [x y bw bh]})
                (+ (double x) bw gap)])
             [[] (double x0)]
             specs))))

(defn hit-id
  "Pure hit-test: the id of the button under screen click (sx,sy), or nil. Screen
   coords are libGDX touch coords (Y-DOWN), so each Y-up rect is flipped against
   `vh` before testing."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [id rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                id)))
          rects)))

(def ^:private border      (Color. 0.45 0.75 0.95 1.0))
(def ^:private fill        (Color. 0.16 0.16 0.20 1.0))
(def ^:private fill-active (Color. 0.20 0.42 0.30 1.0))   ; greenish "this overlay is on"
(def ^:private label-color (Color. 0.95 0.97 1.0  1.0))

(defn- spec-by-id [id] (first (filter #(= id (:id %)) specs)))

(defn draw
  "Draw the top-right overlay-toggle row. A button whose overlay is currently on
   gets the highlighted fill."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel]
  (let [vw    (.getWidth Gdx/graphics)
        vh    (.getHeight Gdx/graphics)
        rects (button-rects vw vh)]
    (doseq [{:keys [id label rect]} rects]
      (let [on? ((:on? (spec-by-id id)))
            fc  (if on? fill-active fill)]
        (screens/draw-button! batch font pixel border fc label-color rect label)))
    (screens/hover-cursor! (mapv :rect rects))))

(defn click!
  "Offer screen click (sx,sy) to the cluster. Returns true if it landed on a
   button (consuming it), flipping that overlay."
  [sx sy]
  (let [vw    (.getWidth Gdx/graphics)
        vh    (.getHeight Gdx/graphics)
        rects (button-rects vw vh)]
    (if-let [id (hit-id rects vh sx sy)]
      (do ((:toggle (spec-by-id id))) true)
      false)))
