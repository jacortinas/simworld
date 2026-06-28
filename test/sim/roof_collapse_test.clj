(ns sim.roof-collapse-test
  "Roof collapse: when a holder is removed, stranded roof caves in (clears the roof,
   drops rubble, rattles pawns under it). The cave-in. Headless, like sim.mental-test."
  (:require
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.log           :as log]
   [sim.pathgrid      :as pathgrid]
   [sim.roof          :as roof]
   [sim.roof-collapse :as roof-collapse]
   [sim.roof-support  :as roof-support]
   [sim.schedule      :as schedule]
   [sim.tile          :as tile]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'pathgrid/cache nil)
    (reset! @#'roof-support/cache nil)
    (t)))

(defn- world [grid]
  {:clock 0 :grid grid :entities {} :kinds (entity/empty-kinds)
   :schedule (schedule/empty-index) :log log/empty-log :rng-seed 1 :next-entity-id 1
   :roof-grid (roof/from-grid grid)})

(deftest collapse-cell-clears-roof-drops-rubble-and-rattles-pawn
  (testing "a single collapse: roof gone, a stone-chunk rubble dropped, pawn thought"
    (let [w0  (-> (assoc (world (tile/make-grid 5 5))
                         :roof-grid (-> (roof/make-roof-grid 5 5) (roof/set-roof 2 2 :thin)))
                  (entity/add-entity (entity/make-pawn "P" [2 2])))
          pid (dec (long (:next-entity-id w0)))
          w1  (roof-collapse/collapse-cell w0 [2 2])]
      (is (nil? (roof/roof-at (:roof-grid w1) 2 2)) "roof cleared")
      (is (roof/outdoors? w1 2 2))
      (is (some #(and (= :item (:kind %)) (= [2 2] (:pos %))) (vals (:entities w1)))
          "rubble item dropped on the cell")
      (is (= :roof-collapse (:def (first (:thoughts (entity/entity w1 pid)))))
          "the pawn under it gains the scare thought")
      (let [entry (first (log/of-type w1 :roof/collapse))]
        (is (= [2 2] (:cell entry)))
        (is (= [pid] (:crushed entry)) "the crushed pawn is logged for the future health hook")))))

(deftest system-throttles-to-the-30-tick-cadence
  (testing "an unsupported roof caves in only on a div-30 tick (cheap otherwise)"
    (let [w (-> (assoc (world (tile/make-grid 20 1))
                       :roof-grid (-> (roof/make-roof-grid 20 1) (roof/set-roof 15 0 :thin)))
                (entity/add-entity (entity/make-building [0 0])))]
      (is (= :thin (roof/roof-at (:roof-grid (roof-collapse/roof-collapse-system (assoc w :clock 31) nil)) 15 0))
          "off cadence: untouched")
      (is (nil? (roof/roof-at (:roof-grid (roof-collapse/roof-collapse-system (assoc w :clock 30) nil)) 15 0))
          "on a div-30 tick: caves in"))))

(deftest mining-out-support-caves-in-thick-roof
  (testing "mine a wide gap in a roofed rock row -> the stranded middle thick roof falls"
    (let [rock (reduce (fn [g x] (tile/set-tile g x 0 :stone)) (tile/make-grid 20 1) (range 20))
          w0   (world rock)                                   ; every cell rock + thick roof
          ;; mine [3..16] to gravel: rock holders survive only at 0-2 and 17-19
          mined (reduce (fn [g x] (tile/set-tile g x 0 :gravel)) rock (range 3 17))
          w1    (assoc w0 :grid mined :clock 30)
          w2    (roof-collapse/roof-collapse-system w1 nil)]
      (is (nil? (roof/roof-at (:roof-grid w2) 10 0)) "the deep-middle thick roof caved in")
      (is (= :thick (roof/roof-at (:roof-grid w2) 3 0)) "roof beside surviving rock still stands")
      (is (seq (log/of-type w2 :roof/collapse))))))

(deftest a-supported-roof-never-collapses
  (testing "the collapse system is a no-op when every roof tile is supported"
    (let [w (-> (assoc (world (tile/make-grid 5 5))
                       :roof-grid (-> (roof/make-roof-grid 5 5) (roof/set-roof 1 1 :thin)))
                (entity/add-entity (entity/make-building [0 0])))   ; wall adjacent to [1 1]
          w' (roof-collapse/roof-collapse-system (assoc w :clock 30) nil)]
      (is (= :thin (roof/roof-at (:roof-grid w') 1 1)) "supported roof stays put")
      (is (empty? (log/of-type w' :roof/collapse))))))
