(ns sim.render.sky
  "What the weather looks like (sim.weather), PURE: the light it leaves, what comes down and which
   way, how thick the air is, and lightning. sim.render.layers.sky draws it.

   It is all made of numbers in weather.edn, so a new kind of weather, or something new that falls,
   is seen without a word here. Everything moves by the world's own time, and what is drawn never
   depends on how one got there: a drop is where the clock says."
  (:require
   [sim.calendar        :as calendar]
   [sim.defs            :as defs]
   [sim.render.daynight :as daynight]
   [sim.rng             :as rng]
   [sim.weather         :as weather]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Lightning
;; ---------------------------------------------------------------------------

(def ^:private flickers
  "How bright a strike is, tick by tick: it flares up twice, and is gone in under a second."
  [1.0 0.9 0.35 0.15 0.75 0.85 0.6 0.5 0.4 0.32 0.26 0.2 0.16 0.12 0.09 0.06 0.04 0.02])

(defn strikes
  "The strikes of lightning to be seen now, [{:at cell :tick tick :bright 0..1} ...]."
  [world]
  (for [{:keys [tick] :as strike} (:lightning world)
        :let  [bright (nth flickers (- (long (:clock world 0)) (long tick)) nil)]
        :when bright]
    (assoc strike :bright bright)))

(def ^:const ^:private bolt-height "Cells from the ground to where a bolt comes out of the sky." 18.0)

(def ^:const most-lines "A bolt has no more lines than this." 24)

(defn bolt
  "The lines of the bolt that comes down in the middle of `cell`, [[x0 y0 x1 y1] ...] in cells, y down: 12 from
   the sky to the ground, and then its branches. Another bolt for every `tick`."
  [[x y] tick]
  (let [n      12
        from   (rng/derive-seed 0xB017 (long x) (long y) (long tick))
        aside  (fn ^double [i] (- (* 2.0 (double (first (rng/next-double (rng/derive-seed from i))))) 1.0))
        slant  (* 4.0 (double (aside 99)))
        points (vec (for [i (range (inc n))
                          :let [up (- 1.0 (/ (double i) n))]]
                      [(+ 0.5 (double x) (* up slant) (if (< 0 (long i) n) (* 0.75 (double (aside i))) 0.0))
                       (- (+ 0.5 (double y)) (* up (double bolt-height)))]))
        lines  (fn [points] (map (fn [[a b]] (into a b)) (partition 2 1 points)))
        branch (fn [i]
                 (let [side (if (pos? (double (aside (+ 20 (long i))))) 1.0 -1.0)]
                   (reductions (fn [[x y] k]
                                 [(+ (double x) (* side (+ 0.6 (Math/abs (double (aside (+ (* 40 (long i)) (long k))))))))
                                  (+ (double y) 0.9 (* 0.5 (double (aside (+ 7 (* 40 (long i)) (long k))))))])
                               (nth points i) (range 3))))]
    (into (vec (lines points)) (mapcat (comp lines branch)) [3 5 8])))

;; ---------------------------------------------------------------------------
;; Light
;; ---------------------------------------------------------------------------

(def ^:private overcast "The color under clouds." [0.20 0.25 0.33])

(defn- over
  "The tint of `a` with that of `b` on top, as one, [r g b alpha] each."
  [[ar ag ab aa] [br bg bb ba]]
  (let [ba (double ba) aa (* (double aa) (- 1.0 ba)) sum (+ aa ba)
        mix (fn [a b] (if (pos? sum) (/ (+ (* (double a) aa) (* (double b) ba)) sum) (double a)))]
    [(mix ar br) (mix ag bg) (mix ab bb) sum]))

(defn tint
  "What lies over the world under the open sky, [r g b alpha]: the hour (sim.render.daynight), what the
   weather takes, and for the blink of a strike hardly any of it."
  [world]
  (let [flash (reduce max 0.0 (map :bright (strikes world)))]
    (-> (daynight/tint-at (calendar/day-fraction world))
        (over (conj overcast (weather/blend world #(:dims % 0.0))))
        (update 3 #(* (double %) (- 1.0 (* 0.75 (double flash))))))))

;; ---------------------------------------------------------------------------
;; What comes down, and what hangs in the air
;; ---------------------------------------------------------------------------

(def ^:private any-look
  "What something that falls looks like, where its def does not say."
  {:rgb [0.62 0.60 0.58] :strength 0.6 :size [0.03 0.03] :apart [0.4 0.6] :speed 1.2 :lean 0.6 :sway 0.1 :splash 0.0})

(def ^:const period "Everything that moves for ever begins anew after so many of its own steps." 256)

(defn- wrapped
  "`x` within the period, worked out in double precision, or a long game would jerk."
  ^double [x]
  (mod (double x) (double period)))

(defn coming-down
  "What is to be drawn of each thing that comes down at `now-ms`: its :look (weather.edn) with
     :amount  how much of it, 0 to 1
     :along   the way it goes, [x y] of length 1, y down
     :gone    how often it has gone by its :apart since the world began, wrapped"
  [world now-ms]
  (let [seconds (/ (double now-ms) 1000.0)
        [wx wy] (weather/wind world)]
    (vec (for [[what hard] (weather/coming-down world)
               :let [{:keys [speed lean] [_ apart] :apart :as look} (merge any-look (:look (defs/entry :falling what)))
                     dx  (* (double lean) (double wx))
                     ;; it always comes down, however hard the wind blows
                     dy  (max (* 0.4 (double speed)) (+ (double speed) (* 0.5 (double lean) (double wy))))
                     far (Math/hypot dx dy)]]
           (assoc look
                  :amount (min 1.0 (* 0.8 (double hard)))
                  :along  [(/ dx far) (/ dy far)]
                  :gone   (wrapped (/ (* seconds (double speed)) (double apart))))))))

(defn haze
  "How thick the air is, 0 to 1, and how far its two layers have drifted: [thick [x y x y]]."
  [world now-ms]
  (let [seconds (/ (double now-ms) 1000.0)]
    [(weather/blend world #(:haze % 0.0))
     (mapv #(wrapped (* seconds (double %))) [0.060 0.012 -0.045 0.030])]))
