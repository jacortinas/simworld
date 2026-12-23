(ns sim.render.walls-test
  (:require
   [clojure.test     :refer [deftest is testing]]
   [sim.entity       :as entity]
   [sim.render.walls :as walls]
   [sim.tile         :as tile]
   [sim.world        :as world]))

(defn- world-with [& builds]
  (reduce (fn [w e] (entity/add-entity w e)) (world/initial-world {:width 9 :height 9 :seed 1})
          (map (fn [[d pos]] (entity/make-built d pos)) builds)))

(deftest walls-join-what-stands-beside-them
  (let [w (world-with [:wall [4 4]] [:wood-wall [4 3]] [:door [5 4]] [:campfire [3 4]])]
    (is (= (+ 1 4) (walls/links w 4 4)) "north wall and east door, not the campfire")
    (is (= 2 (walls/links w 4 3)))
    (testing "building another updates it"
      (is (= (+ 1 2 4) (walls/links (entity/add-entity w (entity/make-built :wall [4 5])) 4 4))))
    (testing "a blueprint is not a wall yet"
      (is (= (+ 1 4) (walls/links (entity/add-entity w (entity/make-blueprint :wall [4 5])) 4 4))))
    (testing "a wall runs into the mountain"
      (is (= (+ 1 2 4) (walls/links (update w :grid tile/set-tile 4 5 :stone) 4 4))))))

(deftest rock-joins-rock-and-the-edge-of-the-map
  (let [g (-> (tile/make-grid 3 3) (tile/set-tile 1 1 :stone) (tile/set-tile 1 0 :stone))]
    (is (= 1 (walls/ground-links g 1 1)))
    (is (= (+ 1 2) (walls/ground-links g 1 0)))))
