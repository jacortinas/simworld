(ns sim.render.water-test
  "Which cells have waves, and that the movement never jumps."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.water :as water]
   [sim.simulation]
   [sim.tile         :as tile]
   [sim.world        :as world]))

(defn- lay [grid cells] (reduce (fn [g [x y t]] (tile/set-tile g x y t)) grid cells))

(def ^:private field (:grid (world/initial-world {:width 12 :height 10})))

(defn- at [grid x y] (bit-and 255 (aget (water/waves grid) (+ (long x) (* 12 (long y))))))

(deftest only-water-has-waves
  (let [g (lay field [[3 3 :water] [4 3 :deep-water]])]
    (is (= 255 (at g 3 3)))
    (is (< 0 (at g 4 3) 255) "the deep is calmer")
    (is (zero? (at g 5 3))))
  (is (nil? (water/waves field)) "with no water there is nothing to draw"))

(deftest water-shut-up-in-the-rock-does-not-show
  (let [rock (for [x (range 7 12) y (range 0 6)] [x y :stone])
        g    (lay field (concat rock [[10 2 :water] [2 2 :water]]))]
    (is (= [0 255] [(at g 10 2) (at g 2 2)]))))

(deftest the-movement-goes-round-without-a-jump
  (let [flat  (fn [ms] (let [{:keys [laps gusts swell]} (water/movement ms)] (cons laps (concat gusts swell))))
        apart (fn [a b] (let [d (abs (- (double a) (double b)))] (min d (- water/period d))))
        tick  (/ 1000.0 30.0)]
    (testing "a tick is a small step for everything, also where a count starts over"
      (doseq [ms (concat [0 1e6 4e8] (for [per-second [(/ 1 4.5) 0.23 0.05 0.11 0.16 0.22 0.13]] (* 1000.0 (/ water/period (double per-second)))))]
        (is (every? #(< (double %) 0.02) (map apart (flat ms) (flat (+ (double ms) tick)))) (str ms " ms"))))
    (is (every? #(and (<= 0.0 (double %)) (< (double %) water/period)) (mapcat flat (range 0 4e8 1.7e7))))
    (is (= (water/movement 5000) (water/movement 5000)) "a paused world stands still")))
