(ns sim.weather
  "How warm it is outside, in degrees Celsius: 14 in the middle of an ordinary day, and 7 more
   or less by the hour, as in RimWorld. A cold snap (sim.storyteller) takes up to 26 off that,
   and its nights kill crops. How warm it is anywhere else is worked out from this cell by cell
   (sim.heat). Pure."
  (:require
   [sim.calendar :as calendar]))

(set! *warn-on-reflection* true)

(def ^:const ^:private mild
  "Degrees outside in the middle of an ordinary day's range."
  14.0)

(def ^:const ^:private snap-drop
  "By how many degrees it is colder at the worst of a cold snap: -5 in the afternoon and -19
   before dawn. RimWorld's takes 20 off, from a season that is colder to begin with."
  26.4)

(def ^:const ^:private swing
  "By how many degrees the coldest hour, a little after 4, is below the middle of the day's
   range, and the warmest, twelve hours later, above it."
  7.0)

(def ^:const ^:private sets-in
  "Ticks a cold snap takes to reach its worst, and to ease off again at its end."
  6000)

(defn cold-snap
  "The cold snap going on, an entry of :active-incidents, or nil."
  [world]
  (let [clock (long (:clock world 0))]
    (some (fn [{:keys [def until] :as active}]
            (when (and (= :cold-snap def) (< clock (long until))) active))
          (:active-incidents world))))

(defn- snap-depth
  "How far a cold snap has set in, 0 to 1."
  ^double [world]
  (if-let [{:keys [since until]} (cold-snap world)]
    (let [clock (long (:clock world 0))
          in    (min (- clock (long (or since 0))) (- (long until) clock))]
      (min 1.0 (/ (double in) (double sets-in))))
    0.0))

(defn degrees
  "The temperature under the open sky, in degrees Celsius."
  ^double [world]
  (- (+ (double mild)
        (* (double swing) (Math/cos (* 2.0 Math/PI (+ 0.32 (calendar/day-fraction world))))))
     (* (double snap-drop) (snap-depth world))))

(def ^:const ^:private warm-enough
  "From this many degrees on, plants grow as fast as they can; from 0 down, not at all."
  6.0)

(defn growth-factor
  "What the cold leaves of the speed at which plants grow, 0..1."
  ^double [world]
  (-> (/ (degrees world) (double warm-enough)) (max 0.0) (min 1.0)))

;; ---------------------------------------------------------------------------
;; What does not come yet
;; ---------------------------------------------------------------------------

(defn falling
  "How much comes down, rain or snow: 0.0 to about 1.2."
  ^double [_world]
  0.0)

(defn snowing
  "How much of it is snow."
  ^double [_world]
  0.0)

(defn wind
  "[dx dy], in cells a second; y as on the map."
  [_world]
  [0.0 0.0])
