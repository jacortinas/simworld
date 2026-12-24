(ns sim.calendar-test
  "Time of day as a pure read of the tick counter: the phase every consumer (bedtime, the
   ambient tint) shares."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.calendar :as calendar]))

(defn- at [ticks] {:clock ticks})
(defn- at-hour [day hour] (at (calendar/tick-of day hour)))

(deftest day-fraction-runs-0-to-1-and-wraps
  (is (= 0.25 (calendar/day-fraction (at 0))) "a colony starts at 06:00")
  (is (= 0.5 (calendar/day-fraction (at-hour 0 12))))
  (is (= 0.0 (calendar/day-fraction (at-hour 1 0))) "midnight")
  (is (= 0.25 (calendar/day-fraction (at calendar/ticks-per-day)))
      "the fraction is within the CURRENT day, not since world start")
  (testing "monotonic within a day"
    (let [start (calendar/tick-of 1 0)
          fs    (map #(calendar/day-fraction (at (+ start (long %)))) (range 0 calendar/ticks-per-day 997))]
      (is (= (seq fs) (sort fs)))))
  (testing "always in [0,1)"
    (doseq [t (range 0 (* 3 calendar/ticks-per-day) 613)]
      (is (<= 0.0 (calendar/day-fraction (at t)) 0.999999)))))

(deftest hour-and-day
  (is (= 6 (calendar/hour (at 0))))
  (is (= 12 (calendar/hour (at-hour 0 12))))
  (is (= 23 (calendar/hour (at (dec (calendar/tick-of 1 0))))))
  (testing "hour is always 0..23"
    (doseq [t (range 0 (* 2 calendar/ticks-per-day) 401)]
      (is (<= 0 (calendar/hour (at t)) 23))))
  (is (= 0 (calendar/day (at 0))))
  (testing "the day changes at midnight, not a whole day after the start"
    (is (= 0 (calendar/day (at-hour 0 23.9))))
    (is (= 1 (calendar/day (at-hour 1 0)))))
  (is (= 3 (calendar/day (at (+ (* 3 calendar/ticks-per-day) 17))))))

(deftest night-band
  (is (calendar/night? (at-hour 1 0)) "midnight")
  (is (not (calendar/night? (at-hour 0 12))) "midday")
  (is (not (calendar/night? (at-hour 0 21.9))))
  (is (calendar/night? (at-hour 0 22)))
  (is (calendar/night? (at-hour 1 5.9)))
  (is (not (calendar/night? (at-hour 1 6)))))

(deftest minute-runs-0-to-59-within-the-hour
  (is (= 0 (calendar/minute (at 0))))
  (is (= 30 (calendar/minute (at (/ calendar/ticks-per-hour 2)))) "half an hour in")
  (is (= 0 (calendar/minute (at calendar/ticks-per-hour))) "the hour rolls, the minute resets")
  (testing "always 0..59"
    (doseq [t (range 0 (* 2 calendar/ticks-per-hour) 37)]
      (is (<= 0 (calendar/minute (at t)) 59)))))

(deftest label-is-1-based-and-zero-padded
  (is (= "Day 1  06:00" (calendar/label (at 0)))
      "tick 0 reads Day 1 (display is 1-based; `day` itself stays 0-based)")
  (is (= "Day 2  00:00" (calendar/label (at-hour 1 0))))
  (testing "single-digit hours and minutes keep their leading zero, so the
            readout does not change width as time passes"
    ;; minute 6 lands on an exact tick boundary (1250/60 is not an integer, so
    ;; minute 5 would floor to 4); the point under test is the formatting.
    (is (= "Day 2  04:06" (calendar/label (at-hour 1 4.1))))))

(deftest a-day-is-1000-seconds-of-sim-time
  (testing "30 Hz x 1000 s, RimWorld's day length; 1250 ticks per in-game hour"
    (is (= 30000 calendar/ticks-per-day))
    (is (= 1250 calendar/ticks-per-hour))))
