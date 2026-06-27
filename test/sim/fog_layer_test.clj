(ns sim.fog-layer-test
  "The fog layer's pure core: fogged-cells must surface exactly the buried-rock cells
   WITHIN the given cull bounds (the GL draw is untested, like every layer's draw)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.tile  :as tile]
   [sim.world :as world]
   [sim.render.layers.fog :as fog-layer]))

(defn- world-with-block
  "A default world whose grid has a 5x5 stone block at [10..14]x[10..14]."
  []
  (let [grid (reduce (fn [g [x y]] (tile/set-tile g x y :stone))
                     (:grid (world/initial-world {}))
                     (for [y (range 10 15) x (range 10 15)] [x y]))]
    (assoc (world/initial-world {}) :grid grid)))

(deftest fogged-cells-are-the-buried-interior-within-bounds
  (let [w (world-with-block)]
    (testing "bounds over the mountain yield only the inner 3x3 buried core"
      (is (= #{[11 11] [12 11] [13 11]
               [11 12] [12 12] [13 12]
               [11 13] [12 13] [13 13]}
             (set (fog-layer/fogged-cells w [10 10 14 14])))))
    (testing "culling: bounds away from the rock yield nothing (no off-screen work)"
      (is (empty? (fog-layer/fogged-cells w [0 0 5 5]))))
    (testing "a tight bound clips to just the cells it covers"
      (is (= #{[12 12]} (set (fog-layer/fogged-cells w [12 12 12 12])))))))
