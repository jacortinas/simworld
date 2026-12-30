(ns larder.larder-test
  "Food in the cold."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.entity     :as entity]
   [sim.field      :as field]
   [sim.inspect    :as inspect]
   [larder.larder     :as larder]
   [sim.plug       :as plug]
   [sim.simulation :as simulation]
   [sim.weather    :as weather]
   [sim.world      :as world]))

(defn- larder-at [degrees]
  (-> (world/initial-world {:width 6 :height 6})
      (assoc :clock 7500 :storyteller {:def :nobody}
             :heat (field/field 6 6 (int-array 36 (int (* 1000 degrees)))))
      (entity/add-entity (entity/make-item :berries [2 2] 20))
      (entity/add-entity (entity/make-item :food [3 3] 5))))

(defn- berries [w] (first (filter #(= :berries (:def %)) (entity/items w))))
(defn- left [w] (- (long (:spoils-at (berries w))) (long (:clock w))))

(deftest food-keeps-longer-in-the-cold
  (is (= [1.0 1.0 0.5 0.0 0.0] (map larder/pace [30 10 5 0 -20])))
  (let [aged (fn [degrees]
               (with-redefs [weather/degrees (fn ^double [_] (double degrees))]
                 (let [w (larder-at degrees)]
                   (- (long (left w)) (long (left (nth (iterate simulation/tick w) 10000)))))))]
    (is (= 10000 (aged 14)))
    (is (<= 4000 (aged 5) 6000))
    (is (<= 0 (aged -5) 1000)))
  (testing "it is put off before anything is thrown out"
    (is (< (:order (plug/entry :tick/long :larder)) (:order (plug/entry :tick/long :spoil) 1000)))))

(deftest one-can-see-it
  (let [notes (fn [degrees cell] (set (inspect/describe-tile (larder-at degrees) cell)))]
    (is (contains? (notes -3 [2 2]) "  Too cold to spoil"))
    (is (contains? (notes 5 [2 2]) "  Cool: food keeps longer"))
    (is (not-any? #{"  Too cold to spoil"} (notes -3 [3 3])) "a packaged meal keeps for ever as it is")
    (is (not-any? #{"  Cool: food keeps longer"} (notes 14 [2 2])))))
