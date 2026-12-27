(ns sim.calendar
  "Time of day, as a PURE read of the world's tick counter.

   `(:clock world)` is a bare tick count. This ns gives it a meaning: the colony is
   founded at 06:00 of its first day, and a day is a fixed number of ticks, so any
   consumer can ask what fraction of the day has elapsed. It stores NOTHING (the same
   discipline as sim.stats and sim.mood: derived numbers are recomputed on read,
   never persisted, so they cannot go stale and cost nothing to save).

   It lives at the SIM level rather than under sim.render because time of day is a
   sim concept: bedtime reads it as well as the sky. The API is oriented around
   `day-fraction` so every consumer shares one normalized 0..1 phase rather than
   each deriving its own from the raw tick count.

   Because the clock only advances when the sim does, time of day FREEZES while
   the game is paused, together with everything else in the world (clock/world-ms).")

(set! *warn-on-reflection* true)

(def ^:const ticks-per-day
  "Ticks in one in-game day. At the sim's 30 Hz that is 1000 seconds, about 16.7
   real minutes, matching RimWorld's day length; one in-game hour is 1250 ticks.
   A code constant on purpose: there is exactly one value and no designer knob
   yet. The def-migration seam is a one-line move to a calendar.edn if a scenario
   ever needs to tune it."
  30000)

(def ^:const ticks-per-hour (long (/ ticks-per-day 24)))

(def ^:const ^:private founded-at
  "Ticks from midnight to tick 0: a colony starts at 06:00, with a whole day before its
   first night. Added on reading, so that everything paced from the start of the game
   (the storyteller's grace period) still counts from tick 0."
  (* 6 ticks-per-hour))

(defn- since-midnight
  "Ticks from midnight of the first day to raw tick count `clock`."
  ^long [clock]
  (+ (long clock) (long founded-at)))

(defn tick-of
  "The tick count at which it is `hour` o'clock (a fraction will do) on day `day`, 0-based:
   what to set the clock to. Before 06:00 on the first day it is negative."
  ^long [day hour]
  (- (+ (* (long day) (long ticks-per-day))
        (long (* (double hour) (long ticks-per-hour))))
     (long founded-at)))

(defn tick-fraction
  "Fraction 0.0..1.0 through the day for raw tick count `clock`, 0.0 = midnight.
   The tick-level entry point; `day-fraction` is the world-level one."
  ^double [clock]
  (/ (double (mod (since-midnight clock) ticks-per-day)) (double ticks-per-day)))

(defn day-fraction
  "Fraction 0.0..1.0 through the current day, 0.0 = midnight, 0.5 = midday.
   The one phase value every consumer shares."
  ^double [world]
  (tick-fraction (:clock world 0)))

(defn hour
  "Hour of the day, 0..23, for the clock on the bottom bar."
  ^long [world]
  (long (quot (mod (since-midnight (:clock world 0)) ticks-per-day) ticks-per-hour)))

(defn day
  "Day number since world start, 0-based. It changes at midnight, so the first day is
   six hours short."
  ^long [world]
  (quot (since-midnight (:clock world 0)) (long ticks-per-day)))

(defn minute
  "Minute within the hour, 0..59, for the clock on the bottom bar. Derived from the
   tick remainder rather than stored: one in-game minute is under 21 ticks, so
   the display ticks over roughly twice a second at 1x."
  ^long [world]
  (let [in-hour (mod (since-midnight (:clock world 0)) ticks-per-hour)]
    (quot (* 60 in-hour) ticks-per-hour)))

(defn night?
  "Is it time to sleep? RimWorld's default timetable: 22:00 to 06:00. Kept here rather
   than derived from the render tint, so gameplay never depends on a color curve."
  [world]
  (let [h (hour world)]
    (or (>= h 22) (< h 6))))

(defn clock-label
  "\"8:05\", the time of day in `world`."
  ^String [world]
  (format "%d:%02d" (hour world) (minute world)))

(defn day-label
  "\"Day 3\". The day as the player counts it, from 1."
  ^String [world]
  (str "Day " (inc (day world))))

(defn span
  "So many ticks in words: \"9 hours\", \"2 days\"."
  ^String [ticks]
  (let [ticks (long ticks) day (long ticks-per-day)
        [n unit] (if (< ticks day)
                   [(max 1 (quot ticks (long ticks-per-hour))) "hour"]
                   [(Math/round (/ (double ticks) day)) "day"])]
    (str n " " unit (when (< 1 (long n)) "s"))))
