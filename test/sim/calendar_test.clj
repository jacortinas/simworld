(ns sim.calendar-test
  "Time of day as a pure read of the tick counter: the phase every consumer
   (today the ambient tint; later rest, schedules, night raids) shares."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.calendar :as calendar]))

(defn- at [ticks] {:clock ticks})

(deftest day-fraction-runs-0-to-1-and-wraps
  (is (= 0.0 (calendar/day-fraction (at 0))) "tick 0 is midnight")
  (is (= 0.5 (calendar/day-fraction (at (/ calendar/ticks-per-day 2)))))
  (is (= 0.0 (calendar/day-fraction (at calendar/ticks-per-day)))
      "exactly one day later is midnight again")
  (is (= 0.25 (calendar/day-fraction (at (+ calendar/ticks-per-day
                                            (/ calendar/ticks-per-day 4)))))
      "the fraction is within the CURRENT day, not since world start")
  (testing "monotonic within a day"
    (let [fs (map #(calendar/day-fraction (at %)) (range 0 calendar/ticks-per-day 997))]
      (is (= (seq fs) (sort fs)))))
  (testing "always in [0,1)"
    (doseq [t (range 0 (* 3 calendar/ticks-per-day) 613)]
      (is (<= 0.0 (calendar/day-fraction (at t)) 0.999999)))))

(deftest hour-and-day
  (is (= 0 (calendar/hour (at 0))))
  (is (= 12 (calendar/hour (at (/ calendar/ticks-per-day 2)))) "midday is hour 12")
  (is (= 23 (calendar/hour (at (dec calendar/ticks-per-day)))))
  (testing "hour is always 0..23"
    (doseq [t (range 0 (* 2 calendar/ticks-per-day) 401)]
      (is (<= 0 (calendar/hour (at t)) 23))))
  (is (= 0 (calendar/day (at 0))))
  (is (= 1 (calendar/day (at calendar/ticks-per-day))))
  (is (= 3 (calendar/day (at (+ (* 3 calendar/ticks-per-day) 17))))))

(deftest night-band
  (is (calendar/night? (at 0)) "midnight")
  (is (not (calendar/night? (at (/ calendar/ticks-per-day 2)))) "midday")
  (is (calendar/night? (at (* calendar/ticks-per-hour 21))))
  (is (not (calendar/night? (at (* calendar/ticks-per-hour 7))))))

(deftest minute-runs-0-to-59-within-the-hour
  (is (= 0 (calendar/minute (at 0))))
  (is (= 30 (calendar/minute (at (/ calendar/ticks-per-hour 2)))) "half an hour in")
  (is (= 0 (calendar/minute (at calendar/ticks-per-hour))) "the hour rolls, the minute resets")
  (testing "always 0..59"
    (doseq [t (range 0 (* 2 calendar/ticks-per-hour) 37)]
      (is (<= 0 (calendar/minute (at t)) 59)))))

(deftest label-is-1-based-and-zero-padded
  (is (= "Day 1  00:00" (calendar/label (at 0)))
      "tick 0 reads Day 1 (display is 1-based; `day` itself stays 0-based)")
  (is (= "Day 2  00:00" (calendar/label (at calendar/ticks-per-day))))
  (testing "single-digit hours and minutes keep their leading zero, so the
            readout does not change width as time passes"
    ;; minute 6 lands on an exact tick boundary (1250/60 is not an integer, so
    ;; minute 5 would floor to 4); the point under test is the formatting.
    (let [s (calendar/label (at (+ (* 4 calendar/ticks-per-hour)
                                   (quot (* 6 calendar/ticks-per-hour) 60))))]
      (is (= "Day 1  04:06" s)))))

(deftest a-day-is-1000-seconds-of-sim-time
  (testing "30 Hz x 1000 s, RimWorld's day length; 1250 ticks per in-game hour"
    (is (= 30000 calendar/ticks-per-day))
    (is (= 1250 calendar/ticks-per-hour))))
