(ns sim.weather
  "How cold it is outside. There are no temperatures yet, only the cold snap (sim.storyteller),
   but RimWorld's rules for people and plants go by degrees. So this puts the snap in degrees:
   it takes up to 20 off the middle of the season it can come in, and lets the nights be
   colder than the days, which is what kills crops. Pure."
  (:require
   [sim.calendar :as calendar]))

(set! *warn-on-reflection* true)

(def ^:const ^:private mild
  "Degrees Celsius outside while nothing is the matter."
  7.6)

(def ^:const ^:private snap-drop
  "By how many degrees it is colder at the worst of a cold snap."
  20.0)

(def ^:const ^:private swing
  "By how many degrees the coldest hour, a little after 4, is below the middle of the day's
   range, and the warmest, twelve hours later, above it. Only a cold snap has it, for as long
   as nothing else hangs on the temperature."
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

(defn degrees
  "The temperature under the open sky, in degrees Celsius."
  ^double [world]
  (if-let [{:keys [since until]} (cold-snap world)]
    (let [clock  (long (:clock world 0))
          set-in (min (- clock (long (or since 0))) (- (long until) clock))
          hour   (Math/cos (* 2.0 Math/PI (+ 0.32 (calendar/day-fraction world))))]
      (+ (double mild)
         (* (min 1.0 (/ (double set-in) (double sets-in)))
            (- (* (double swing) hour) (double snap-drop)))))
    mild))

(def ^:const ^:private warm-enough
  "From this many degrees on, plants grow as fast as they can; from 0 down, not at all."
  6.0)

(defn growth-factor
  "What the cold leaves of the speed at which plants grow, 0..1."
  ^double [world]
  (-> (/ (degrees world) (double warm-enough)) (max 0.0) (min 1.0)))
