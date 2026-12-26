(ns sim.ui.time-controls
  "Time-control cluster: pause/play plus the 1x/5x/15x speed buttons (RimWorld's
   speed widget). It holds the :time slot of the BOTTOM-RIGHT column (sim.ui
   .layout), sitting on top of the HUD bar with the environment cluster directly
   above it, so date, conditions and speed read as one group. (It used to live
   top-right; Phase C moved it and gave that corner to the alert stack, which is
   what RimWorld does with both.) Exactly one button is 'active' at a time: the
   pause button while the sim is paused, otherwise the button for the current
   speed.

   Same pure-core / untested-draw split the render layers use:
     button-rects / hit-id   PURE geometry + hit-test (headless-tested)
     draw / click!           read live Gdx dims, then dispatch to sim.clock

   click! talks to sim.clock DIRECTLY: the HUD layer is allowed to depend on the
   clock (sim.ui.hud already does). Only the sim.input PROXY must stay clock-
   free, which is why the 1/2/3 KEYS route through an injected callback instead."
  (:require
   [sim.clock     :as clock]
   [sim.screens   :as screens]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const bh 22)                      ; button height (the environment cluster stacks on it)
(def ^:const ^:private pw 30)            ; pause button width
(def ^:const ^:private sw 26)            ; speed button width
(def ^:const ^:private gap layout/gap)   ; space between buttons

;; Buttons left -> right: pause, then the three speeds. Each carries the speed
;; multiplier it selects (nil for pause). The cluster width is DERIVED from
;; this, so adding a 4th speed is one entry here and nothing else.
(def ^:private specs
  [{:id :pause   :label "||" :speed nil  :w pw}
   {:id :speed-1 :label "1"  :speed 1.0  :w sw}
   {:id :speed-2 :label "5"  :speed 5.0  :w sw}
   {:id :speed-3 :label "15" :speed 15.0 :w sw}])

(def ^:private cluster-w
  (+ (reduce + (map :w specs)) (* gap (dec (count specs)))))

(defn button-rects
  "Pure: ordered [{:id :label :speed :rect [x y w h]} ...] for the cluster in the
   :time slot of the bottom-right column of a `vw` x `vh` viewport. UI-cam coords
   (Y-up). :speed is the multiplier the button selects (nil for pause)."
  [vw vh]
  (let [[x0 y] (layout/slot :bottom-right :time vw vh cluster-w bh)]
    (first
     (reduce (fn [[acc x] {:keys [id label speed w]}]
               [(conj acc {:id id :label label :speed speed :rect [x y w bh]})
                (+ (double x) (double w) gap)])
             [[] (double x0)]
             specs))))

(defn hit-id
  "Pure hit-test: the id of the button under screen click (sx,sy), or nil.
   Screen coords are libGDX touch coords (Y-DOWN from the top), so each Y-up
   rect is flipped against `vh` before testing."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [id rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                id)))
          rects)))

(defn- active-id
  "Which button is highlighted right now: none when the clock has
   crashed, :pause when paused, else the speed button whose :speed matches the live multiplier. Derived from `specs` (not a
   hardcoded 1/2/3 case), so changing the speed values needs no edit here. Reads
   sim.clock (a draw-side helper, not pure geometry)."
  []
  (cond
    (clock/crash)    nil
    (clock/paused?*) :pause
    :else
    (let [s (double (clock/speed*))]
      (some (fn [{:keys [id speed]}] (when (and speed (= s (double speed))) id)) specs))))

(defn draw
  "Draw the top-right time cluster. The active button gets the highlighted fill;
   the pause button shows > (play) while paused, || (pause) while running."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel]
  (let [vw     (.getWidth Gdx/graphics)
        vh     (.getHeight Gdx/graphics)
        rects  (button-rects vw vh)
        active (active-id)]
    (doseq [{:keys [id label rect]} rects]
      (let [lbl (if (= id :pause) (if (or (clock/crash) (clock/paused?*)) ">" "||") label)]
        (panel/button! batch font pixel rect lbl (cond (clock/crash)  :disabled
                                                      (= id active)  :active
                                                      :else          :idle))))
    ;; Hand cursor over the cluster. Several play-screen widgets call this each
    ;; frame and the LAST one drawn wins, so the cursor is decided by draw order;
    ;; harmless while the widgets do not overlap (they occupy different corners).
    (screens/hover-cursor! (mapv :rect rects))))

(defn click!
  "Offer screen click (sx,sy) to the cluster. Returns true if it landed on a
   button (consuming it). Pause toggles; a speed button sets that speed AND
   resumes -- selecting a speed un-pauses, RimWorld-style."
  [sx sy]
  (let [vw    (.getWidth Gdx/graphics)
        vh    (.getHeight Gdx/graphics)
        rects (button-rects vw vh)]
    (if-let [id (hit-id rects vh sx sy)]
      (do (if (= id :pause)
            (clock/toggle-pause!)
            (let [speed (:speed (first (filter #(= id (:id %)) rects)))]
              (clock/set-speed! speed)
              (clock/resume!)))
          true)
      false)))
