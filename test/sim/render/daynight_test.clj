(ns sim.render.daynight-test
  "The ambient tint curve: a pure day-fraction -> overlay color, plus the darkness
   scalar the glow pass fades lights by. The wrap at midnight is the one place a
   keyframe table usually breaks, so it gets its own test."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.calendar :as calendar]
   [sim.render.daynight :as daynight]))

(defn- alpha ^double [f] (double (nth (daynight/tint-at f) 3)))

(deftest daytime-is-fully-clear
  (testing "the whole working day costs zero draws (alpha 0)"
    (doseq [f [0.30 0.40 0.50 0.60 0.72]]
      (is (zero? (alpha f)) (str "clear at " f)))))

(deftest night-is-the-darkest-point
  (is (= daynight/night-alpha (alpha 0.0)))
  (testing "midnight is at least as dark as any other sample"
    (doseq [f (map #(/ (double %) 200.0) (range 200))]
      (is (<= (alpha f) (+ (alpha 0.0) 1.0e-9))))))

(deftest dawn-and-dusk-are-warm-not-just-dim
  (testing "the transitions lean red, so they read as light temperature rather
            than the screen simply getting dimmer"
    (doseq [f [0.22 0.80]]
      (let [[r _ b _] (daynight/tint-at f)]
        (is (> (double r) (double b)))))))

(deftest tint-is-continuous-across-the-midnight-wrap
  (let [a (daynight/tint-at 0.999)
        b (daynight/tint-at 0.001)]
    (doseq [[x y] (map vector a b)]
      (is (< (Math/abs (- (double x) (double y))) 0.02)
          "the wrap segment must lerp into the first keyframe, not jump"))))

(deftest tint-channels-stay-in-range
  (doseq [i (range 200)]
    (let [f (/ (double i) 200.0)]
      (doseq [c (daynight/tint-at f)]
        (is (<= 0.0 (double c) 1.0) (str "channel out of range at " f))))))

(deftest glow-scale-tracks-darkness
  (is (zero? (daynight/glow-scale 0.5)) "no glow at midday")
  (is (= 1.0 (daynight/glow-scale 0.0)) "full glow at midnight")
  (testing "monotonic through dusk into night"
    (let [samples (map daynight/glow-scale [0.72 0.76 0.80 0.85 0.90])]
      (is (= (seq samples) (sort samples)))))
  (testing "always a 0..1 scalar"
    (doseq [i (range 100)]
      (is (<= 0.0 (daynight/glow-scale (/ (double i) 100.0)) 1.0)))))

(deftest world-helpers-read-sim-time
  (testing "keyed to the sim clock, which is why the sky freezes while paused"
    (is (= (daynight/tint-at 0.0) (daynight/world-tint {:clock (calendar/tick-of 1 0)})))
    (is (= (daynight/tint-at 0.5)
           (daynight/world-tint {:clock (calendar/tick-of 0 12)})))
    (is (= 1.0 (daynight/world-glow-scale {:clock (calendar/tick-of 1 0)} false))))
  (testing "a light in the open does not show at noon, one under a roof does, and never more than at night"
    (let [noon {:clock (calendar/tick-of 0 12)}]
      (is (zero? (daynight/world-glow-scale noon false)))
      (is (< 0.0 (daynight/world-glow-scale noon true) 1.0)))
    (is (= 1.0 (daynight/world-glow-scale {:clock (calendar/tick-of 1 0)} true)))))
