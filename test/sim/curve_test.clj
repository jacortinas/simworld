(ns sim.curve-test
  (:require [clojure.test :refer [deftest is testing]]
            [sim.curve :as curve]))

(deftest at-follows-the-line
  (let [points [[0 0] [10 10] [20 16]]]
    (testing "on a point and between two"
      (is (= 10.0 (curve/at points 10)))
      (is (= 5.0 (curve/at points 5)))
      (is (= 13.0 (curve/at points 15))))
    (testing "flat beyond both ends"
      (is (= 0.0 (curve/at points -3)))
      (is (= 16.0 (curve/at points 99))))))
