(ns sim.render.flames-test
  "What is drawn of a fire: flames, sparks, black ground, hot air, and the light of all fires."
  (:require [clojure.test :refer [deftest is testing]]
            [sim.heat :as heat]
            [sim.light :as light]
            [sim.plug :as plug]
            [sim.render.flames :as flames]
            [sim.render.layers.fire :as layer]
            [sim.world :as world]))

(defn- meadow [n] (world/initial-world {:width n :height n}))
(defn- lights [w] ((:lights (plug/entry :light :fires)) w))

(deftest a-larger-fire-has-larger-flames
  (let [rows (fn [size] (map #(quot (long (:index %)) 6) (flames/on-cell [5 5] size 0)))]
    (is (= [0] (rows 0.2)))
    (is (= [1] (rows 0.8)))
    (is (= 2 (count (rows 1.6))) "a second one behind it")
    (is (= 2 (last (rows 1.6))) "the large one stands in front")))

(deftest flames-move-with-the-time-of-the-world-and-with-nothing-else
  (is (= (flames/on-cell [5 5] 1.0 1234) (flames/on-cell [5 5] 1.0 1234)))
  (is (< 3 (count (set (map #(:index (first (flames/on-cell [5 5] 1.0 (* 95 (long %))))) (range 6))))))
  (is (< 3 (count (set (map #(:index (first (flames/on-cell [% 5] 1.0 0))) (range 12))))) "neighbours do not flicker as one")
  (is (every? #(<= 0 (long (:index %)) 17) (for [x (range 20), t (range 0 3000 77), f (flames/on-cell [x 3] 1.75 t)] f))))

(deftest sparks-rise-and-fade
  (let [all (for [x (range 30), t (range 0 9000 130), s (flames/sparks [x 40] 1.5 t)] s)]
    (is (seq all))
    (is (every? (fn [[_ y a]] (and (<= 0.0 (double a) 1.0) (< 37.0 (double y) 40.6))) all))
    (is (< (count (for [x (range 30), t (range 0 9000 130), s (flames/sparks [x 40] 0.3 t)] s)) (count all)))))

(deftest hundreds-of-fires-are-a-handful-of-lights
  (let [w  (assoc (meadow 60) :fires (into {} (for [x (range 20), y (range 20)] [[x y] 1.0])))
        ls (lights w)]
    (is (= 25 (count ls)))
    (is (= 25 (count (set (map :id ls)))))
    (is (every? neg? (map :id ls)) "no entity has such an id")
    (is (every? (:fires w) (map :pos ls)) "each stands on a cell that burns")
    (is (= ls (lights (update w :fires update-vals #(+ 0.001 (double %))))) "a fire that hardly grew is the same light")
    (is (< (long (:radius (first (lights (assoc w :fires {[1 1] 0.2}))))) (long (:radius (first ls))))))
  (is (empty? (lights (meadow 10)))))

(deftest nothing-is-laid-over-a-world-without-fire
  (let [w (meadow 20)]
    (is (nil? (layer/black w)))
    (is (nil? (layer/glow w)))
    (is (nil? (layer/glow (assoc w :heat (heat/step w)))) "nor over one that is merely warm")))
