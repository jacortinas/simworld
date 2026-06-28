(ns sim.roof-plan-test
  "Auto-roof planning: which cells WANT a roof. An enclosed room's cells are
   pending until roofed; the manual :roof-cells area adds to the set; already-
   roofed cells drop out. Pure, like sim.rooms / sim.roof. Mirrors rooms-test's
   boxed-world (a 5x5 wall box inside a 7x7 grid -> a 3x3 enclosed interior)."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs      :as defs]
   [sim.entity    :as entity]
   [sim.regions   :as regions]
   [sim.roof      :as roof]
   [sim.roof-plan :as roof-plan]
   [sim.rooms     :as rooms]
   [sim.tile      :as tile]))

;; enclosed?/from-grid read terrain defs; reload + clear the identity memos each
;; test so a sibling ns can't leave a stale cache or partial registry.
(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'regions/cache nil)
    (reset! @#'rooms/cache nil)
    (reset! @#'roof-plan/enclosed-cache nil)
    (t)))

(def ^:private box-ring
  (vec (for [x (range 1 6) y (range 1 6)
             :when (or (= x 1) (= x 5) (= y 1) (= y 5))]
         [x y])))

(def ^:private interior
  (set (for [x (range 2 5) y (range 2 5)] [x y])))   ; (2,2)..(4,4), 9 cells

(defn- walled-world
  "7x7 grass world with the full 5x5 wall box (no gap) and an all-open roof grid:
   the 3x3 interior is an enclosed room."
  []
  (let [base (-> {:grid (tile/make-grid 7 7) :entities {} :kinds (entity/empty-kinds)}
                 (assoc :roof-grid (roof/make-roof-grid 7 7)))]
    (reduce (fn [w p] (entity/add-entity w (entity/make-building p))) base box-ring)))

(deftest enclosed-cells-are-the-sealed-interior
  (testing "enclosed-cells is exactly the 9 interior cells (not the walls or outside)"
    (is (= interior (roof-plan/enclosed-cells (walled-world))))))

(deftest pending-is-the-unroofed-enclosed-set
  (testing "with an open roof grid, every enclosed cell is pending"
    (is (= interior (roof-plan/pending-cells (walled-world)))))
  (testing "roofing one interior cell drops it from the pending set"
    (let [w  (walled-world)
          w' (roof/set-roof-in w 3 3 :thin)]
      (is (= (disj interior [3 3]) (roof-plan/pending-cells w')))
      (is (roof/indoors? w' 3 3) "the roofed cell now reads indoors"))))

(deftest fully-roofed-room-has-nothing-pending
  (testing "once all 9 interior cells are roofed, pending is empty (auto-roof done)"
    (let [w (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) (walled-world) interior)]
      (is (empty? (roof-plan/pending-cells w)))
      (is (every? (fn [[x y]] (roof/indoors? w x y)) interior)))))

(deftest open-map-wants-no-roof
  (testing "an outdoor map (no enclosed room) has nothing pending"
    (let [w (assoc {:grid (tile/make-grid 7 7) :entities {} :kinds (entity/empty-kinds)}
                   :roof-grid (roof/make-roof-grid 7 7))]
      (is (empty? (roof-plan/enclosed-cells w)))
      (is (empty? (roof-plan/pending-cells w))))))

(deftest manual-roof-cells-extend-the-pending-set
  (testing "a manual :roof-cells entry on open ground is pending too (forced roof)"
    (let [w (-> (walled-world) (assoc :roof-cells #{[6 6]}))]   ; a corner, outside the box
      (is (contains? (roof-plan/pending-cells w) [6 6]))
      (is (= (conj interior [6 6]) (roof-plan/pending-cells w))))))

(deftest no-roof-area-suppresses-pending
  (testing "a :no-roof-cells entry removes that enclosed cell from the pending set"
    (let [w (-> (walled-world) (assoc :no-roof-cells #{[3 3]}))]
      (is (not (contains? (roof-plan/pending-cells w) [3 3])))
      (is (= (disj interior [3 3]) (roof-plan/pending-cells w))))))

(deftest removal-cells-are-thin-roofs-in-the-no-roof-area
  (testing "only a THIN-roofed cell inside the no-roof area is up for teardown"
    (let [w (-> (walled-world)
                (roof/set-roof-in 3 3 :thin)        ; a built thin roof
                (roof/set-roof-in 4 4 :thick)        ; pretend overhead mountain
                (assoc :no-roof-cells #{[3 3] [4 4] [2 2]}))]   ; [2 2] is unroofed
      (is (= #{[3 3]} (roof-plan/removal-cells w))
          "thick is never torn down here, and an unroofed cell has nothing to remove"))))
