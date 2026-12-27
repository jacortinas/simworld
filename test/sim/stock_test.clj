(ns sim.stock-test
  "What the colony has, and how that changed in a day."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity     :as entity]
   [sim.simulation :as simulation]
   [sim.stock      :as stock]
   [sim.world      :as world]
   [sim.zone       :as zone]))

(defn- with-items [& items]
  (reduce (fn [w [def-id pos n]] (entity/add-entity w (assoc (entity/make-item def-id (or pos [0 0]) n) :pos pos)))
          (world/initial-world {:width 10 :height 10}) items))

(defn- row [w id] (first (filter #(= id (:id %)) (stock/rows w))))

(deftest food-is-one-line-in-meals
  (let [w (with-items [:food [1 1] 3] [:berries [2 1] 36] [:wood [3 1] 40])]
    (is (= [:food :wood] (map :id (stock/rows w))))
    (is (= 5 (:count (row w :food))) "three packed ones, and 36 berries are two")
    (is (= 40 (:count (row w :wood))))))

(deftest a-line-says-where-it-all-is
  (let [w (zone/add-stockpile (with-items [:wood [1 1] 40] [:wood [5 5] 7] [:wood nil 3]) [1 1] [2 2])]
    (is (= ["40 in stockpiles, 7 lying about and 3 being carried."] (:lines (row w :wood))))
    (is (= 50 (:count (row w :wood))) "what somebody carries is ours too")))

(deftest a-change-is-told-once-a-day-is-known
  (let [w    (with-items [:wood [1 1] 40])
        run  (fn [w ticks] (nth (iterate simulation/tick w) ticks))
        w1   (run w stock/every)
        gone (assoc w1 :clock (+ stock/every 30000))]
    (is (nil? (:change (row w1 :wood))))
    (is (= 0 (:change (row gone :wood))))
    (is (= 10 (:change (row (entity/add-entity gone (entity/make-item :wood [2 2] 10)) :wood))))
    (testing "what is used up is still there, as nothing"
      (let [none (reduce #(entity/remove-entity %1 (:id %2)) gone (entity/items gone))]
        (is (= [0 -40 ["None left."]] ((juxt :count :change :lines) (row none :wood))))))))

(deftest no-more-than-a-day-is-kept
  (let [w (assoc (with-items [:wood [1 1] 40]) :clock (dec (* 40 stock/every))
                 :stock (vec (for [i (range 27 40)] {:at (* i stock/every) :held {}})))
        w (nth (iterate simulation/tick w) 2)]
    (is (= 13 (count (:stock w))))
    (is (= {:at (* 40 stock/every) :held {:wood 40}} (peek (:stock w))))))
