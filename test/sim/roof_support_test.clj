(ns sim.roof-support-test
  "Roof support: a roof tile stands only if a holder (wall or rock = a PathGrid
   blocker) lies within support-distance (Chebyshev). Pure spatial query, memoized
   on PathGrid identity. Headless."
  (:require
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.pathgrid     :as pathgrid]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.tile         :as tile]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'pathgrid/cache nil)
    (reset! @#'roof-support/cache nil)
    (t)))

(defn- bare [grid]
  {:grid grid :entities {} :kinds (entity/empty-kinds)
   :roof-grid (roof/make-roof-grid (:width grid) (:height grid))})

(deftest a-wall-supports-roof-within-range
  (testing "Chebyshev distance from a wall: supported through 6, stranded at 7"
    (let [w (entity/add-entity (bare (tile/make-grid 20 1)) (entity/make-building [0 0]))]
      (is (roof-support/supported? w 0 0) "the wall cell itself is a holder")
      (is (roof-support/supported? w 6 0) "6 cells away: still supported")
      (is (not (roof-support/supported? w 7 0)) "7 cells away: out of range"))))

(deftest natural-rock-is-a-holder-too
  (testing "an impassable :stone cell supports roof just like a wall does"
    (let [w (bare (tile/set-tile (tile/make-grid 20 1) 10 0 :stone))]
      (is (roof-support/supported? w 10 0) "the rock cell itself")
      (is (roof-support/supported? w 4 0)  "6 from the rock: supported")
      (is (not (roof-support/supported? w 3 0)) "7 from the rock: stranded"))))

(deftest open-ground-has-no-support
  (testing "with no holder anywhere, nothing is supported"
    (let [w (bare (tile/make-grid 10 10))]
      (is (not (roof-support/supported? w 5 5)))
      (is (not (roof-support/supported? w 0 0))))))

(deftest unsupported-roof-cells-finds-stranded-roof
  (testing "only roof tiles with no holder in range are returned"
    (let [w (-> (assoc (bare (tile/make-grid 20 1))
                       :roof-grid (-> (roof/make-roof-grid 20 1)
                                      (roof/set-roof 3 0 :thin)      ; near the wall
                                      (roof/set-roof 15 0 :thin)))   ; far from any holder
                (entity/add-entity (entity/make-building [0 0])))]
      (is (= #{[15 0]} (roof-support/unsupported-roof-cells w))
          "the near tile stands; only the far one is stranded"))))
