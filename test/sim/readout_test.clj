(ns sim.readout-test
  "sim.readout is pure (world) -> tallies, so it is asserted over hand-built
   worlds through the add-entity chokepoint (the alerts-test discipline). The
   row model (flatten + collapse) is pure data too, tested without any world."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.readout :as readout]
   [sim.world   :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- with-items
  [items]
  (reduce entity/add-entity (world/initial-world {:width 10 :height 10}) items))

(defn- group [groups category]
  (first (filter #(= category (:category %)) groups)))

;; --- counts ----------------------------------------------------------------

(deftest empty-colony-tallies-nothing
  (testing "quiet by default: no items, no rows"
    (is (= [] (readout/counts (world/initial-world {:width 5 :height 5}))))))

(deftest stacks-of-one-def-tally-together
  (let [w (with-items [(entity/make-item :wood [1 1] 5)
                       (entity/make-item :wood [2 2] 3)
                       (entity/make-item :food [3 3] 4)])
        groups (readout/counts w)
        res    (group groups :resources)
        food   (group groups :food)]
    (is (= 8 (:total res)) "two wood stacks sum into one tally")
    (is (= [{:def :wood :count 8}]
           (map #(select-keys % [:def :count]) (:rows res))))
    (is (= 4 (:total food)))))

(deftest carried-items-still-count
  (testing "a stack in a pawn's arms is still colony property"
    (let [w (with-items [(assoc (entity/make-item :wood [1 1] 5)
                                :pos nil :carried-by 99)])]
      (is (= 5 (:total (group (readout/counts w) :resources)))))))

(deftest categories-order-and-rows-sort
  (let [w (with-items [(entity/make-item :stone [1 1] 2)
                       (entity/make-item :wood  [2 2] 1)
                       (entity/make-item :food  [3 3] 1)])
        groups (readout/counts w)]
    (is (= [:food :resources] (map :category groups))
        "category-order wins over insertion or alphabetical order")
    (is (= [:stone :wood] (map :def (:rows (group groups :resources))))
        "rows within a category ascend by :def")))

(deftest def-less-item-is-skipped
  (testing "a hand-built item with no :def back-ref cannot be tallied"
    (let [w (with-items [{:kind :item :material :wood :count 3 :pos [1 1]}])]
      (is (= [] (readout/counts w))))))

(deftest graphic-and-label-come-from-the-def
  (let [w    (with-items [(entity/make-item :food [1 1] 2)])
        row  (first (:rows (group (readout/counts w) :food)))]
    (is (= "Packaged meal" (:label row)))
    (is (= :apple (:graphic row)) "graphic resolves through the thing def")))

;; --- rows-model ------------------------------------------------------------

(def ^:private groups
  [{:category :food :label "Food" :total 4
    :rows [{:def :food :graphic :apple :label "Food" :count 4 :category :food}]}
   {:category :resources :label "Resources" :total 8
    :rows [{:def :wood :graphic :wood :label "Wood" :count 8 :category :resources}]}])

(deftest open-categories-flatten-header-then-items
  (let [rows (readout/rows-model groups #{})]
    (is (= [:category :item :category :item] (map :type rows)))
    (is (= "- Food" (:label (first rows))))))

(deftest collapsed-category-folds-its-rows
  (let [rows (readout/rows-model groups #{:food})]
    (is (= [:category :category :item] (map :type rows))
        "the collapsed category's item rows vanish")
    (is (= "+ Food  4" (:label (first rows)))
        "a collapsed header carries the total so no information is lost")))

(deftest nil-collapsed-set-is-open
  (is (= [:category :item :category :item]
         (map :type (readout/rows-model groups nil)))
      "an absent view-state key (fresh session) reads as everything open"))
