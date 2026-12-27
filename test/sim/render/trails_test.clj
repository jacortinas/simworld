(ns sim.render.trails-test
  "The picture of the map that the shader of the trails reads."
  (:require
   [clojure.test             :refer [deftest is]]
   [sim.render.layers.trails :as layer]
   [sim.trails]
   [sim.world                :as world]))

(defn- meadow [trails] (assoc (world/initial-world {:width 20 :height 10}) :clock 1000 :trails trails))

(deftest one-byte-a-cell-in-tile-order
  (let [wear (layer/wear (meadow {[7 3] [30.0 1000], [8 3] [15.0 1000], [9 3] [1.0 1000]}))
        at   (fn [x y] (bit-and 255 (aget wear (+ x (* 20 y)))))]
    (is (= 200 (alength wear)))
    (is (= 255 (at 7 3)))
    (is (< 0 (at 8 3) 255))
    (is (= 0 (at 9 3) (at 3 7)))))

(deftest with-nothing-worn-there-is-nothing-to-draw
  (is (nil? (layer/wear (meadow {}))))
  (is (nil? (layer/wear (meadow {[9 3] [1.0 1000]})))))
