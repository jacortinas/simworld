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

(defn lit-up
  "The box of cells [x0 y0 x1 y1] outside of which nothing is seen of a bolt with those `lines`."
  [lines]
  (let [far 4.6                         ; cells that its glow reaches
        xs  (mapcat (fn [[a _ b _]] [a b]) lines)
        ys  (mapcat (fn [[_ a _ b]] [a b]) lines)]
    [(- (double (reduce min xs)) far) (- (double (reduce min ys)) far)
     (+ (double (reduce max xs)) far) (+ (double (reduce max ys)) far)]))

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
  {:rgb [0.62 0.60 0.58] :strength 0.6 :size [0.03 0.03] :many 5.0 :speed 1.2 :lean 0.6 :sway 0.0 :splash 0.0})

(def layers
  "What falls does so in three layers, one above the other. The nearer it is to the eye, the larger and the
   faster it is: by so much."
  [1.0 1.5 2.0])

(defn- by-steps
  "The next number not below `n` of 1, 1.4, 2, 2.8, 4 and so on. What depends on how close the camera is goes by
   these, so that no drop is moved by coming a little closer."
  ^double [n]
  (Math/pow 2.0 (/ (Math/ceil (* 2.0 (/ (Math/log (double n)) (Math/log 2.0)))) 2.0)))

(defn unit
  "How many cells what is one cell large is drawn as, where a cell has `pixels` on the screen. From afar it is
   larger than it is, or there would be nothing but a flicker."
  ^double [^double pixels]
  (max 1.0 (by-steps (* 0.8 (Math/pow (/ 64.0 pixels) 0.75)))))

(defn box
  "[w h] of the part of the air, in cells, that is filled with drops to cover a view of `size` with `margin`
   round it: the same one over and over, all over the map."
  [size margin]
  (mapv #(by-steps (+ (double %) (* 2.0 (double margin)))) size))

(defn coming-down
  "What is to be drawn of each thing that comes down at `now-ms`, seen in a `view` {:pixels :size}: its :look
   (weather.edn) with
     :unit   as above
     :box    as above
     :drops  how many there are in that
     :slope  how far it goes to the right for each cell that it comes down
     :gone   how far each of the `layers` has come down since the world began, less all whole boxes"
  [world {:keys [pixels size]} now-ms]
  (let [seconds (/ (double now-ms) 1000.0)
        [wx wy] (weather/wind world)
        unit    (unit pixels)
        [bw bh :as box] (box size (* 2.0 unit))]
    (vec (for [[what hard] (weather/coming-down world)
               :let [{:keys [speed lean many] :as look} (merge any-look (:look (defs/entry :falling what)))
                     speed (double speed) lean (double lean)
                     ;; it always comes down, however hard the wind blows
                     down  (max (* 0.4 speed) (+ speed (* 0.5 lean (double wy))))]]
           (assoc look
                  :unit  unit
                  :box   box
                  :drops (long (* (double many) (double hard) (/ (* (double bw) (double bh)) (* unit unit))))
                  :slope (/ (* lean (double wx)) down)
                  ;; not `down`: the wind changes, and all that has fallen since the beginning would with it
                  :gone  (mapv #(mod (* seconds speed (Math/sqrt unit) (double %)) (double bh)) layers))))))

(def ^:const period "The banks of fog begin anew after so many cells of their pattern." 64)

(defn haze
  "How thick the air is, 0 to 1, and how far its two layers have drifted: [thick [x y x y]]."
  [world now-ms]
  (let [seconds (/ (double now-ms) 1000.0)]
    [(weather/blend world #(:haze % 0.0))
     (mapv #(mod (* seconds (double %)) (double period)) [0.060 0.012 -0.045 0.030])]))
