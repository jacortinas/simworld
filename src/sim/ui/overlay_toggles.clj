(ns sim.ui.overlay-toggles
  "Top-right overlay-toggle cluster (RimWorld's view/play-settings buttons): a row
   of buttons that flip the dev/gameplay overlays the keyboard also toggles
   (backtick, F1..F6). Surfacing them as BUTTONS makes them discoverable, the keys
   stay as shortcuts. It holds the OUTERMOST slot of the :top-right column
   (sim.ui.layout), with the alert stack below it; the time controls that used to
   sit above it moved into the bottom-right environment cluster in Phase C.

   Same pure-core / untested-draw split as sim.ui.time-controls:
     button-rects / hit-id   PURE geometry + hit-test (headless-tested)
     draw / click!           read live Gdx dims + ui-state, then toggle

   Each toggle is DATA: an id/label plus the ui-state predicate (is it on?) and
   mutator (flip it). Adding an overlay button is one entry in `specs`. One that has more to
   show than on and off says with :shows what it shows now, which is then its label, and with
   :tooltip what the player is to make of it."
  (:require
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private bh 22)            ; button height
(def ^:const ^:private gap layout/gap)   ; space between buttons

;; Buttons left -> right. Each carries its width (its word and little more: the colonist
;; bar needs the rest, see layout/reserved-top), the ui-state predicate (on?) and toggle.
(def ^:private specs
  [{:id :paths    :label "Paths"   :w 48 :on? ui/debug?           :toggle ui/toggle-debug!}
   {:id :regions  :label "Regions" :w 58 :on? ui/debug-regions?   :toggle ui/toggle-debug-regions?}
   {:id :pathgrid :label "Grid"    :w 38 :on? ui/debug-pathgrid?  :toggle ui/toggle-debug-pathgrid?}
   {:id :rooms    :label "Rooms"   :w 54 :on? ui/debug-rooms?     :toggle ui/toggle-debug-rooms?}
   {:id :roof     :label "Roof"    :w 38 :on? ui/debug-roof?      :toggle ui/toggle-debug-roof?}
   {:id :hitboxes :label "Hitbox"  :w 52 :on? ui/debug-hitboxes?  :toggle ui/toggle-debug-hitboxes?}
   {:id :traffic  :label "Traffic" :w 54 :on? ui/traffic-view     :toggle ui/next-traffic-view!
    :shows   #({:people "People" :ways "Ways"} (ui/traffic-view))
    :tooltip #(case (ui/traffic-view)
                :people "All steps, strolls too: where people are. Click for ways"
                :ways   "Steps that lead somewhere: how they get there. Click to hide"
                "Where your people walk, the brighter the busier")}])

(def ^:private cluster-w
  (+ (long (reduce + (map :w specs))) (* gap (dec (count specs)))))

(defn button-rects
  "Pure: ordered [{:id :label :rect [x y w h]} ...] for the cluster in the
   :overlays slot of the top-right column of a `vw` x `vh` viewport. UI-cam
   coords (Y-up)."
  [vw vh]
  (let [[x0 y] (layout/slot :top-right :overlays vw vh cluster-w bh)]
    (first
     (reduce (fn [[acc x] {:keys [id label w]}]
               [(conj acc {:id id :label label :rect [x y w bh]})
                (+ (double x) (double w) gap)])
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

(defn- spec-by-id [id] (first (filter #(= id (:id %)) specs)))

(defn draw
  "Draw the top-right overlay-toggle row. A button whose overlay is currently on
   gets the highlighted fill."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel]
  (let [vw    (.getWidth Gdx/graphics)
        vh    (.getHeight Gdx/graphics)
        rects (button-rects vw vh)]
    (doseq [{:keys [id label rect]} rects]
      (let [{:keys [on? shows]} (spec-by-id id)]
        (panel/button! batch font pixel rect (or (when shows (shows)) label) (if (on?) :active :idle))))
    (screens/hover-cursor! (mapv :rect rects))))

(defn draw-tooltip
  "What the button under the mouse is for, if it has more to say than its label. It hangs below
   the row, so that the row can still be read, and is drawn after what else is up there."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel]
  (let [vw (.getWidth Gdx/graphics)
        vh (.getHeight Gdx/graphics)
        mx (.getX Gdx/input)
        rects (button-rects vw vh)]
    (when-let [tooltip (some-> (hit-id rects vh mx (.getY Gdx/input)) spec-by-id :tooltip)]
      (let [[_ row _ _] (:rect (first rects))]
        ;; tooltip! puts it a little above the point it is given
        (panel/tooltip! batch font pixel (tooltip) mx (- (double row) 38.0) vw vh)))))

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
