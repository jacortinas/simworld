(ns sim.ui.alert-stack
  "Top-right alert stack: one pill per firing alert, stacking downward, colored
   by severity. The dumb GL interpreter over sim.alerts (which is where all the
   thinking lives), the same split as sim.inspect / sim.ui.inspect-panel.

   It owns the :alerts slot of the top-right column (sim.ui.layout), directly
   under the overlay toggles. That corner is RimWorld's alert corner, and Phase C
   freed it by moving the time controls into the bottom-right environment
   cluster.

   Why one pill per alert instead of one panel with rows: the alert list changes
   every few seconds, and a panel whose height jumps around is harder to read
   than pills that appear and disappear in place.

   Clicking an alert selects the colonist it is about and opens the details tab
   that explains it (:health for a wound, :needs for mood/food), which is the
   whole click-to-jump affordance minus camera centering (deferred with the
   colonist bar's double-click)."
  (:require
   [sim.alerts    :as alerts]
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel]
   [sim.world     :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private entry-w 190)   ; pill width
(def ^:const ^:private entry-h 22)    ; pill height
(def ^:const ^:private accent-w 3)    ; severity bar along the left edge

(defn stack-rects
  "Pure: [{:index i :rect [x y w h]} ...] for `n` alerts, stacking DOWNWARD from
   the :alerts slot of the top-right column of a `vw` x `vh` viewport. UI-cam
   coords (Y-up); index 0 is the topmost (highest severity)."
  [vw vh n]
  (let [[x y0] (layout/slot :top-right :alerts vw vh entry-w entry-h)
        step   (+ (long entry-h) (long layout/gap))]
    (mapv (fn [i] {:index i
                   :rect  [x (- (double y0) (* (long i) step)) entry-w entry-h]})
          (range n))))

(defn hit-index
  "Pure hit-test: the index of the pill under screen click (sx,sy), or nil.
   Screen coords are libGDX touch coords (Y-DOWN), so each Y-up rect is flipped
   against `vh` first."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [index rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                index)))
          rects)))

(defn- draw-entry!
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel {:keys [severity label count]} [x y w h]]
  (panel/draw! batch pixel [x y w h] {:fill (panel/severity-wash severity)})
  ;; full-alpha severity bar down the left edge: the categorical read, legible
  ;; even at a glance across a stack of pills
  (.setColor batch (panel/severity-color severity))
  (.draw batch pixel (float x) (float y) (float accent-w) (float h))
  (.setColor batch Color/WHITE)
  (.setColor font panel/label)
  (let [cap (.getCapHeight font)
        txt (str label (when (> (long (or count 1)) 1) (str "  (" count ")")))]
    (.draw font batch ^String txt
           (float (+ (double x) accent-w 5.0))
           (float (+ (double y) (/ (+ (double h) cap) 2.0))))))

(defn draw
  "Draw the alert stack for `world`. No-op for a quiet colony (the common case:
   sim.alerts returns [] and nothing is drawn at all)."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (let [as (alerts/alerts world)]
    (when (seq as)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (stack-rects vw vh (count as))]
        (doseq [{:keys [index rect]} rects]
          (draw-entry! batch font pixel (nth as index) rect))
        (screens/hover-cursor! (mapv :rect rects))))))

(defn click!
  "Offer screen click (sx,sy) to the stack. A hit selects the alert's colonist
   (when it names one) and opens the tab that explains it, then consumes the
   click so it cannot become a world command. Returns true if consumed."
  [sx sy]
  (let [as (alerts/alerts @world/world)]
    (when (seq as)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (stack-rects vw vh (count as))]
        (when-let [i (hit-index rects vh sx sy)]
          (let [{:keys [pawn-id tab]} (nth as i)]
            (when pawn-id (ui/select! pawn-id))
            (when tab (ui/set-detail-tab! tab))
            true))))))
