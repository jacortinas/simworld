(ns sim.ui.environment
  "Bottom-right environment cluster: the date/time title, the world conditions
   (lingering incidents), and the frame/tick rates. One panel for 'what is going
   on in the world right now', sitting directly above the time controls so speed
   and date read as a single cluster (RimWorld's arrangement, and the reason the
   time controls left the top-right corner: alerts belong there).

   Content is PURE (`panel-rows` over sim.detail's row vocabulary), so the GL
   side stays the same dumb interpreter the detail pane and hover panel use, and
   the whole readout is headless-tested. Nothing here is stored in the world.

   Two details worth keeping:

   - The active-incident list is pruned by the storyteller only every 600 ticks,
     so a reader MUST filter on (< clock :until) itself or a cold snap lingers on
     screen for up to twenty seconds after it ended.
   - TPS is measured RENDER-side (a wall-clock delta against (:clock world))
     rather than reported by sim.clock. It costs the sim nothing, cannot perturb
     the fixed-timestep loop, and is honest: it measures ticks actually applied.
     The sampler is a pure fn plus one atom swap."
  (:require
   [clojure.string :as str]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.ui.layout  :as layout]
   [sim.ui.old-panel   :as panel]
   [sim.ui.size  :as size])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private panel-w 190)
(def ^:const ^:private row-h 18)
(def ^:const ^:private rows-n 2)      ; conditions + rates; fixed, so the panel
                                      ; never changes height under the hover panel

(def ^:const tps-window-ms
  "Sampling window for the tick-rate readout. A full second, so the number is
   readable instead of flickering."
  1000)

;; --- pure content ----------------------------------------------------------

(defn active-incidents
  "Lingering incidents that are STILL running at the world's current tick. The
   stored list is only pruned every 600 ticks, so this filter is what keeps a
   finished cold snap from being reported."
  [world]
  (let [clock (long (:clock world 0))]
    (filterv (fn [{:keys [until]}] (< clock (long (or until 0))))
             (:active-incidents world))))

(defn conditions-label
  "Comma-joined labels of the running incidents, or nil when the world is calm.
   An unknown incident def contributes nothing rather than throwing, so a
   dangling reference degrades like every other def lookup."
  [world]
  (let [labels (keep (fn [{:keys [def]}] (:label (defs/incident def)))
                     (active-incidents world))]
    (when (seq labels) (str/join ", " labels))))

(defn panel-rows
  "Pure content rows for the cluster: the world conditions, then the measured
   rates. `fps` and `tps` are passed in (both are measurements, not state), so
   this fn stays a pure function of its arguments and is testable headlessly.
   Always `rows-n` rows, which is what keeps the panel a fixed height."
  [world fps tps]
  [(if-let [c (conditions-label world)]
     {:type :text :s c}
     {:type :note :s "Clear"})
   {:type :note :s (format "%d fps  %d tps" (long fps) (long tps))}])

(defn sample-tps
  "Pure: fold a new observation into the tick-rate sampler state
   {:last-ms :last-tick :tps}. Returns the state unchanged inside the sampling
   window, and a freshly computed rate once it elapses. A first call (no
   :last-ms) just primes the baseline, and so does a clock that went back: that is
   another world."
  [{:keys [last-ms last-tick] :as state} now-ms clock]
  (let [now-ms (long now-ms) clock (long clock)]
    (cond
      (or (nil? last-ms) (< clock (long last-tick))) {:last-ms now-ms :last-tick clock :tps 0.0}
      (< (- now-ms (long last-ms)) (long tps-window-ms)) state
      :else (let [secs (/ (double (- now-ms (long last-ms))) 1000.0)]
              {:last-ms   now-ms
               :last-tick clock
               :tps       (if (pos? secs)
                            (/ (double (- clock (long last-tick))) secs)
                            0.0)}))))

(defn panel-rect
  "Pure: the cluster's [x y w h] in the :environment slot of the bottom-right
   column of a `vw` x `vh` viewport. Height is fixed (title strip + `rows-n`
   rows), which is what lets sim.ui.layout declare it as a static column entry."
  [vw vh]
  (let [[_ ph]  (panel/outer-rect [panel-w (* row-h rows-n)] true)
        [x y]   (layout/slot :bottom-right :environment vw vh panel-w ph)]
    [x y panel-w ph]))

;; --- GL edge ---------------------------------------------------------------

(defonce ^:private tps-state
  (atom {:last-ms nil :last-tick 0 :tps 0.0}))

(defn draw
  "Draw the environment cluster. `font` is the body font; `title-font` (may be
   nil, in which case the body font is used) renders the date strip."
  [^SpriteBatch batch ^BitmapFont font ^BitmapFont title-font ^Texture pixel world]
  (let [vw    (size/width)
        vh    (size/height)
        fps   (.getFramesPerSecond Gdx/graphics)
        tps   (:tps (swap! tps-state sample-tps (System/currentTimeMillis) (:clock world 0)))
        rect  (panel-rect vw vh)
        rows  (panel-rows world fps tps)]
    (panel/draw! batch pixel rect {:title (calendar/label world)
                                   :font  (or title-font font)})
    (panel/draw-rows! batch font pixel rows
                      (panel/row-rects (panel/content-rect rect true) row-h rows-n))))
