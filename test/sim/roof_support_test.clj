(ns sim.roof-support-test
  "Roof support: a roof stands only within 6.9 cells of a wall, a door or rock, and only
   joined to one through other roof. Headless."
  (:require
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.tile         :as tile]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- bare [grid]
  {:grid grid :entities {} :kinds (entity/empty-kinds)
   :roof-grid (roof/make-roof-grid (:width grid) (:height grid))})

(defn- roofed [world cells]
  (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) world cells))

(defn- all-cells [w h] (for [y (range h) x (range w)] [x y]))

(deftest a-holder-carries-a-circle-of-roof
  (doseq [[what w] {"a wall" (entity/add-entity (bare (tile/make-grid 21 21)) (entity/make-building [10 10]))
                    "a door" (entity/add-entity (bare (tile/make-grid 21 21)) (entity/make-door [10 10]))
                    "rock"   (bare (tile/set-tile (tile/make-grid 21 21) 10 10 :stone))
                    "fallen rock" (bare (tile/set-tile (tile/make-grid 21 21) 10 10 :collapsed-rocks))}
          :let [falls (roof-support/unsupported-roof-cells (roofed w (all-cells 21 21)))]]
    (testing what
      (is (= (set (for [[x y] (all-cells 21 21)
                        :when (< (* 6.9 6.9) (+ (* (- x 10) (- x 10)) (* (- y 10) (- y 10))))]
                    [x y]))
             falls))
      (is (not-any? falls [[10 10] [16 10] [15 14]]))
      (is (every? falls [[17 10] [15 15]])))))

(deftest what-is-merely-in-the-way-holds-nothing
  (doseq [w [(entity/add-entity (bare (tile/make-grid 9 9)) (entity/make-built :campfire [4 4]))
             (entity/add-entity (bare (tile/make-grid 9 9)) (entity/make-blueprint :wall [4 4]))
             (bare (tile/set-tile (tile/make-grid 9 9) 4 4 :deep-water))
             (bare (tile/make-grid 9 9))]]
    (is (not (roof-support/supported? w 4 5)))
    (is (= #{[4 5]} (roof-support/unsupported-roof-cells (roofed w [[4 5]]))))))

(deftest a-roof-has-to-be-joined-on
  (let [w (entity/add-entity (bare (tile/make-grid 12 3)) (entity/make-building [0 1]))]
    (is (roof-support/supported? w 1 1))
    (is (not (roof-support/supported? w 1 0)) "not by a corner")
    (is (not (roof-support/supported? w 3 1)) "not across a gap")
    (is (roof-support/supported? (roofed w [[1 1] [2 1]]) 3 1))
    (is (= #{[4 1] [5 1]} (roof-support/unsupported-roof-cells (roofed w [[1 1] [2 1] [4 1] [5 1]])))
        "a loose patch falls, near a wall or not")
    (is (= #{[1 1]} (roof-support/unsupported-roof-cells
                     (entity/remove-entity (roofed w [[1 1]]) (first (keys (:entities w))))))
        "and all of it when the wall goes")))
