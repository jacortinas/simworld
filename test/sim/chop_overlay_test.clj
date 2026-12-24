(ns sim.chop-overlay-test
  "The chop-overlay's pure core: marked-cells must surface exactly the designated
   (:chop?) trees, the headless half of the designation tint (the GL draw is not
   unit-tested, like every other layer's draw)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity :as entity]
   [sim.world  :as world]
   [sim.render.layers.chop-overlay :as overlay]))

(deftest marked-cells-are-only-designated-trees
  (testing "marked-cells returns exactly the :chop? trees' cells, skipping unmarked"
    (let [w0     (world/initial-world {:width 10 :height 10})
          [w1 _] (entity/spawn w0 (assoc (entity/make-tree [2 2]) :chop? true))
          [w2 _] (entity/spawn w1 (entity/make-tree [3 3]))                ; unmarked
          [w  _] (entity/spawn w2 (assoc (entity/make-tree [4 4]) :chop? true))]
      (is (= #{[2 2] [4 4]} (set (overlay/marked-cells w))))
      (is (= 2 (count (overlay/marked-cells w))) "no unmarked tree leaks in"))))

(deftest condemned-cells-cover-the-whole-building
  (let [w (reduce entity/add-entity (world/initial-world {:width 10 :height 10})
                  [(entity/make-building [1 1])
                   (assoc (entity/make-building [4 4]) :size [2 1] :deconstruct? true)])]
    (is (= [[4 4] [5 4]] (overlay/condemned-cells w)))))
