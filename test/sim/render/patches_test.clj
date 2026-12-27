(ns sim.render.patches-test
  "Where a layer has anything to draw."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.patches :as patches]))

(defn- cells [width height & there]
  (let [a (byte-array (* width height))]
    (doseq [[x y] there] (aset a (+ x (* width y)) (byte -1)))
    a))

(deftest only-where-there-is-something
  (is (= [] (patches/covering (cells 30 20) 30)))
  (is (= [[8 0 15 7]] (patches/covering (cells 30 20 [11 4]) 30)))
  (testing "neighbors in a row are one, and nothing goes over the edge"
    (is (= [[0 16 29 19]] (patches/covering (cells 30 20 [3 19] [11 19] [18 19] [29 19]) 30)))))

(deftest all-that-is-near-is-in-it-and-nothing-twice
  (let [r     (java.util.Random. 5)
        there (repeatedly 25 (fn [] [(.nextInt r 50) (.nextInt r 37)]))
        in    (frequencies (for [[x0 y0 x1 y1] (patches/covering (apply cells 50 37 there) 50)
                                 y (range y0 (inc y1)) x (range x0 (inc x1))]
                             [x y]))]
    (is (every? #{1} (vals in)))
    (is (every? in (for [[x y] there, dx (range -2 3), dy (range -2 3)
                         :let [x (+ x dx) y (+ y dy)] :when (and (< -1 x 50) (< -1 y 37))]
                     [x y])))))
