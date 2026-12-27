(ns sim.ui.size
  "How large the interface is drawn, and how much room there is for it. The ONE place that
   knows the window: no widget asks libGDX for it.

   All measures of the interface are in UNITS. At 100% a unit is a pixel of the window, at 150%
   it is one and a half, and the camera of the interface does the rest: it is as many units wide
   as the window holds. The map and its camera know nothing of this.

   Everything lies on a grid of 4 units, as 4 units are a whole number of pixels at every size
   there is (3 at 75%, 8 at 200%). A line that is to be as thin as can be is `hairline` wide.

   At least 960 x 600 units must fit into the window, so the larger sizes are not offered in a
   small one. A new size is on TRIAL first: whoever cannot reach the button to keep it, because
   that is now outside of the window, gets the old size back by waiting.

   Coordinates: libGDX gives the mouse in window pixels, y down from the top. `mouse` and
   `at-px` give units, y down from the top of the ROOM, which is the window less what is left
   over at its right and its top when it is no multiple of 4 units."
  (:require
   [sim.settings :as settings])
  (:import
   (com.badlogic.gdx Gdx)))

(set! *warn-on-reflection* true)

(def sizes "All sizes there are, in percent." [75 100 125 150 175 200])

(def least-room "What must fit into the window, in units: [width height]." [960 600])

(def ^:private roomy
  "Auto takes the largest size that leaves this much."
  [1600 900])

(defn- leaves?
  "Does a window of w x h pixels hold [uw uh] units at `percent`?"
  [w h percent [uw uh]]
  (and (<= (* (long uw) (long percent)) (* 100 (long w)))
       (<= (* (long uh) (long percent)) (* 100 (long h)))))

(defn offered
  "The sizes the player may choose in a window of w x h pixels. The smallest always."
  [w h]
  (filterv #(or (= % (first sizes)) (leaves? w h % least-room)) sizes))

(defn automatic
  "The size Auto takes in a window of w x h pixels: 100% where that fits, and larger only when
   there is plenty of room."
  [w h]
  (let [fit (offered w h)]
    (or (last (filter #(and (< 100 (long %)) (leaves? w h % roomy)) fit))
        (last (filter #(<= (long %) 100) fit)))))

(defn in-force
  "The size in percent that `wanted`, one of the sizes or :auto, comes to in such a window: no
   more than what fits."
  [wanted w h]
  (let [fit (offered w h)]
    (if (= :auto wanted)
      (automatic w h)
      (or (last (filter #(<= (long %) (long wanted)) fit)) (first fit)))))

(defn measure
  "All there is to know about a window of w x h pixels, each of them `density` pixels of the
   screen, with the size that is `wanted`."
  [w h density wanted]
  (let [percent (long (in-force wanted w h))
        scale   (/ percent 100.0)
        fine    (* scale (double density))                      ; screen pixels to a unit
        grid    (fn [px] (* 4 (quot (long (Math/floor (+ 1e-9 (/ (double px) scale)))) 4)))]
    {:window   [w h]
     :density  (double density)
     :wanted   wanted
     :percent  percent
     :scale    scale
     :fine     fine
     :full     [(/ (double w) scale) (/ (double h) scale)]      ; what the camera shows
     :room     [(grid w) (grid h)]                              ; what may be used
     :hairline (/ (max 1.0 (Math/floor (+ 1e-9 fine))) fine)}))

;; --- the window there is ---------------------------------------------------

(defonce ^{:doc "What `measure` said last."} now (atom (measure 800 600 1.0 :auto)))

(defonce ^{:doc "The size on trial, {:back what-was-wanted :until ms}, or nil."} trial (atom nil))

(defn window!
  "The window is w x h pixels large now, with `density` screen pixels to each."
  [w h density]
  (when (and (pos? (long w)) (pos? (long h)))            ; a window put away has no size
    (swap! now #(measure w h density (:wanted %)))))

(defn- want! [wanted]
  (swap! now (fn [{[w h] :window :keys [density]}] (measure w h density wanted))))

(defn start!
  "Take the size of the last run."
  []
  (want! (settings/chosen-of :size)))

(def ^:const trial-ms "How long a new size is on trial." 12000)

(defn keep! "The size on trial is fine." []
  (when @trial
    (reset! trial nil)
    (settings/choose! :size (:wanted @now))))

(defn back! "The size on trial is not." []
  (when-let [{:keys [back]} @trial]
    (reset! trial nil)
    (want! back)))

(defn try!
  "Draw everything at size `wanted`, and go back at `now-ms` + `trial-ms` if nobody says `keep!`.
   What comes to the same size as the one that was kept needs no trial."
  [wanted now-ms]
  (let [{[w h] :window was :wanted} @now
        back (:back @trial was)]
    (want! wanted)
    (if (= (in-force wanted w h) (in-force back w h))
      (do (reset! trial nil)
          (settings/choose! :size wanted))
      (reset! trial {:back back :until (+ (long now-ms) (long trial-ms))}))))

(defn seconds-left "Whole seconds until the size on trial goes, or nil." [now-ms]
  (when-let [{:keys [until]} @trial]
    (max 0 (long (Math/ceil (/ (- (long until) (long now-ms)) 1000.0))))))

(defn tick!
  "Called every frame: a trial that nobody ended ends by itself."
  [now-ms]
  (when (some-> @trial :until long (<= (long now-ms)))
    (back!)))

(defn reset-size!
  "Back to Auto, at once and for good: the way out for whoever cannot read the screen."
  []
  (reset! trial nil)
  (want! :auto)
  (settings/choose! :size :auto))

;; --- what widgets ask ------------------------------------------------------

(defn room "[width height] there is, in units." [] (:room @now))
(defn width  ^long [] (long (first (room))))
(defn height ^long [] (long (second (room))))

(defn window "[width height] of the window itself, in its pixels: for what looks at the map." []
  (:window @now))

(defn over-map
  "Where a spot of the window [px py], y UP from its bottom, lies in units."
  [[px py]]
  (let [scale (double (:scale @now))]
    [(/ (double px) scale) (/ (double py) scale)]))

(defn at-px
  "The point of the room, in units with y down, that window pixel [px py] shows."
  [px py]
  (let [{:keys [scale room] [_ h] :window} @now
        scale (double scale)]
    [(/ (double px) scale)
     (- (double (second room)) (/ (- (double h) (double py)) scale))]))

(defn mouse "Where the mouse is in the room, in units, y down." []
  (if-let [input Gdx/input]
    (at-px (.getX input) (.getY input))
    [-1.0 -1.0]))

(defn mouse-x ^double [] (double (first (mouse))))
(defn mouse-y ^double [] (double (second (mouse))))
