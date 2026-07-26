(ns sim.calendar
  "Time of day, as a PURE read of the world's tick counter.

   Until now `(:clock world)` was a bare tick count with no calendar meaning at
   all. This ns gives it one: a day is a fixed number of ticks, so any consumer
   can ask what fraction of the day has elapsed. It stores NOTHING (the same
   discipline as sim.stats and sim.mood: derived numbers are recomputed on read,
   never persisted, so they cannot go stale and cost nothing to save).

   It lives at the SIM level rather than under sim.render even though its only
   consumer today is a render layer, because time-of-day is a sim concept with
   obvious consumers coming: the rest need, work schedules, night raids, and the
   date/time readout in the environment panel. The API is oriented around
   `day-fraction` so every consumer shares one normalized 0..1 phase rather than
   each deriving its own from the raw tick count.

   Because the clock only advances when the sim does, time of day FREEZES while
   the game is paused. That is the deliberate sim-time / real-time split: sprite
   animation rides the wall clock and keeps moving, the sky does not.")

(set! *warn-on-reflection* true)

(def ^:const ticks-per-day
  "Ticks in one in-game day. At the sim's 30 Hz that is 1000 seconds, about 16.7
   real minutes, matching RimWorld's day length; one in-game hour is 1250 ticks.
   A code constant on purpose: there is exactly one value and no designer knob
   yet. The def-migration seam is a one-line move to a calendar.edn if a scenario
   ever needs to tune it."
  30000)

(def ^:const ticks-per-hour (long (/ ticks-per-day 24)))

(defn tick-fraction
  "Fraction 0.0..1.0 through the day for raw tick count `clock`, 0.0 = midnight.
   The tick-level entry point; `day-fraction` is the world-level one."
  ^double [clock]
  (/ (double (mod (long clock) ticks-per-day)) (double ticks-per-day)))

(defn day-fraction
  "Fraction 0.0..1.0 through the current day, 0.0 = midnight, 0.5 = midday.
   The one phase value every consumer shares (the tint curve, and later the rest
   need and work schedules)."
  ^double [world]
  (tick-fraction (:clock world 0)))

(defn hour
  "Hour of the day, 0..23, for the environment readout."
  ^long [world]
  (long (quot (mod (long (:clock world 0)) ticks-per-day) ticks-per-hour)))

(defn day
  "Day number since world start, 0-based."
  ^long [world]
  (quot (long (:clock world 0)) ticks-per-day))

(defn minute
  "Minute within the hour, 0..59, for the environment readout. Derived from the
   tick remainder rather than stored: one in-game minute is under 21 ticks, so
   the display ticks over roughly twice a second at 1x."
  ^long [world]
  (let [in-hour (mod (long (:clock world 0)) ticks-per-hour)]
    (quot (* 60 in-hour) ticks-per-hour)))

(defn label
  "The player-facing date/time string, 'Day 3  14:20'. The day is shown 1-BASED
   (the `day` fn is 0-based, because everything that does arithmetic on it wants
   0-based; only the display adds the 1), and the clock is zero-padded so the
   readout does not jitter in width as the hour rolls over."
  ^String [world]
  (format "Day %d  %02d:%02d" (inc (day world)) (hour world) (minute world)))

(defn night?
  "Is it dark out? The band the sim side cares about (a future rest need or night
   raid), kept here rather than derived from the render tint so gameplay never
   depends on a color curve. Deliberately wider than 'pitch black': 20:00-06:00."
  [world]
  (let [h (hour world)]
    (or (>= h 20) (< h 6))))
