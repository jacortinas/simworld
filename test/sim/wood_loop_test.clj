(ns sim.wood-loop-test
  "End-to-end: the renewable wood loop closes through the REAL systems (flora,
   the think-tree, reservations, the delta reconcile, the scheduler). A designated
   tree is felled by an idle pawn deciding for itself, its wood is delivered to a
   wood-wall blueprint, and the wall is built. The capstone that proves the
   increments COMPOSE, not just pass in isolation."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.entity     :as entity]
   [sim.log        :as log]
   [sim.simulation :as sim]
   [sim.tile       :as tile]
   [sim.world      :as world]
   [sim.zone       :as zone]))

(defn- tick-until
  "Tick `w` until (pred w) or `cap` ticks elapse; returns the final world."
  [w pred cap]
  (loop [w w n 0]
    (if (or (pred w) (>= n cap)) w (recur (sim/tick w) (inc n)))))

(defn- built-wood-wall [w]
  (first (filter #(and (entity/built? %) (= :wood-wall (:def %))) (entity/buildings w))))

(deftest chop-to-wall-loop-closes
  ;; A fed pawn, a chop-designated mature tree (yields 46 wood >= the wall's bill of
  ;; 5), and a wood-wall blueprint. With default work priorities the pawn chops
  ;; (Build has no ready/deliverable work yet), then delivers the wood, then builds.
  (let [w0     (world/initial-world {:width 14 :height 14 :seed 7})
        [w1 _] (entity/spawn w0 (assoc (entity/make-pawn "Jack" [5 5]) :needs {:food 1.0}))
        [w2 _] (entity/spawn w1 (assoc (entity/make-tree [5 6]) :chop? true))
        [w3 _] (entity/spawn w2 (entity/make-blueprint :wood-wall [5 3]))
        wf     (tick-until w3 built-wood-wall 8000)]
    (is (some? (built-wood-wall wf))      "the wood wall got built from chopped wood")
    (is (nil? (first (entity/trees wf)))  "the tree was felled (consumed by the loop)")
    (is (zero? (count (entity/blueprints wf))) "no blueprint remains (it was promoted)")
    (is (true? (:blocks-path? (built-wood-wall wf))) "the finished wood wall blocks paths")))

(deftest a-painted-bush-feeds-the-hungry
  ;; Nothing to eat but what is on four bushes: picked, carried to the stockpile, and eaten
  ;; as soon as somebody is hungry enough.
  (let [w0    (-> (world/initial-world {:width 14 :height 14 :seed 7})
                  (assoc :storyteller {:def :nobody})
                  (zone/add-stockpile [2 2] [3 3])
                  (entity/add-entity (assoc (entity/make-pawn "Ann" [5 5]) :needs {:food 0.2 :rest 1.0})))
        w0    (reduce entity/add-entity w0
                      (for [x [8 9 10 11]] (assoc (entity/make-flora :berry-bush [x 9]) :chop? true)))
        food  #(get-in (first (entity/pawns %)) [:needs :food])
        lying (fn [w] (reduce + (map :count (entity/items w))))
        wf    (tick-until w0 #(< 0.8 (food %)) 12000)
        eaten (reduce + (map :count (log/of-type wf :job/eat)))]
    (is (< 0.8 (food wf)))
    (is (<= 16 eaten 20) "as many as fill one up, in one sitting")
    (is (= 40 (+ (lying wf) eaten)) "none is lost or made")
    (is (every? #(zone/cell-zoned? wf (:pos %)) (entity/items wf)))
    (is (= 4 (count (filter #(= :berry-bush (:def %)) (entity/trees wf)))) "and the bushes are still there")))

(deftest designated-rock-gets-mined-autonomously
  ;; A fed pawn next to a designated rock cell, no other work: it decides to mine,
  ;; walks to an adjacent stand cell and digs the rock to floor.
  (let [w0     (-> (world/initial-world {:width 14 :height 14 :seed 7})
                   (update :grid tile/set-tile 5 5 :stone)
                   (update :mine-cells conj [5 5]))
        [w1 _] (entity/spawn w0 (assoc (entity/make-pawn "Digger" [5 7]) :needs {:food 1.0}))
        wf     (tick-until w1 #(not (contains? (:mine-cells %) [5 5])) 4000)]
    (is (= :rough-stone (tile/tile-at (:grid wf) 5 5)) "the rock was mined to floor")
    (is (not (contains? (:mine-cells wf) [5 5]))    "the designation cleared")))
