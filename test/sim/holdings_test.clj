(ns sim.holdings-test
  "The counts that are brought up to the next world are those one gets by counting."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity   :as entity]
   [sim.holdings :as holdings]
   [sim.world    :as world]
   [sim.zone     :as zone]))

(defn- by-hand [world]
  (let [stored? (zone/stockpile-cells world)]
    (update-vals (group-by :def (entity/items world))
                 (fn [stacks]
                   (reduce (fn [m {:keys [pos count]}]
                             (-> m (update :stacks inc)
                                 (update (cond (nil? pos) :carried (stored? pos) :stored :else :about) + (or count 1))))
                           {:stacks 0 :stored 0 :about 0 :carried 0} stacks)))))

(deftest what-is-mended-is-what-is-counted
  (let [r     (java.util.Random. 11)
        n     (fn [k] (.nextInt r (int k)))
        cell  (fn [] [(n 20) (n 20)])
        kinds [:wood :stone :food :berries]
        some-item (fn [w] (let [all (vec (entity/items w))] (when (seq all) (:id (nth all (n (count all)))))))
        change (fn [w]
                 (case (n 7)
                   (0 1) (entity/add-entity w (entity/make-item (nth kinds (n 4)) (cell) (inc (n 40))))
                   2     (if-let [id (some-item w)] (entity/remove-entity w id) w)
                   3     (if-let [id (some-item w)] (assoc-in w [:entities id :pos] nil) w)
                   4     (if-let [id (some-item w)] (assoc-in w [:entities id :pos] (cell)) w)
                   5     (if-let [id (some-item w)] (assoc-in w [:entities id :count] (inc (n 40))) w)
                   6     (entity/add-entity w (entity/make-tree (cell)))))]
    (loop [i 0, w (world/initial-world {:width 20 :height 20}), was nil]
      (when (< i 400)
        (let [w   (nth (iterate change w) (n 4))
              w   (if (zero? (n 40)) (zone/add-stockpile w (cell) (cell)) w)
              now (holdings/brought-up was w)]
          (is (= (by-hand w) (:held now)) (str "after change " i))
          (recur (inc i) w now))))))

(deftest nothing-new-is-the-same-object
  (let [w   (entity/add-entity (world/initial-world {:width 5 :height 5}) (entity/make-item :wood [1 1] 4))
        was (holdings/brought-up nil w)]
    (is (identical? was (holdings/brought-up was (assoc w :clock 99))))
    (testing "and another world altogether is counted"
      (is (= {} (holdings/held (world/initial-world {:width 5 :height 5})))))))
