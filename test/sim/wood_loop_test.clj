(ns sim.wood-loop-test
  "End-to-end: the renewable wood loop closes through the REAL systems (flora,
   the think-tree, reservations, the delta reconcile, the scheduler). A designated
   tree is felled by an idle pawn deciding for itself, its wood is delivered to a
   wood-wall blueprint, and the wall is built. The capstone that proves the
   increments COMPOSE, not just pass in isolation."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.entity     :as entity]
   [sim.simulation :as sim]
   [sim.tile       :as tile]
   [sim.world      :as world]))

(defn- tick-until
  "Tick `w` until (pred w) or `cap` ticks elapse; returns the final world."
  [w pred cap]
  (loop [w w n 0]
    (if (or (pred w) (>= n cap)) w (recur (sim/tick w) (inc n)))))

(defn- built-wood-wall [w]
  (first (filter #(and (entity/built? %) (= :wood-wall (:def %))) (entity/buildings w))))

(deftest chop-to-wall-loop-closes
  ;; A fed pawn, a chop-designated mature tree (yields 6 wood >= the wall's bill of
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

(deftest designated-rock-gets-mined-autonomously
  ;; A fed pawn next to a designated rock cell, no other work: it decides to mine,
  ;; walks to an adjacent stand cell, digs the rock to floor, and drops stone.
  (let [w0     (-> (world/initial-world {:width 14 :height 14 :seed 7})
                   (update :grid tile/set-tile 5 5 :stone)
                   (update :mine-cells conj [5 5]))
        [w1 _] (entity/spawn w0 (assoc (entity/make-pawn "Digger" [5 7]) :needs {:food 1.0}))
        wf     (tick-until w1 #(not (contains? (:mine-cells %) [5 5])) 4000)]
    (is (= :gravel (tile/tile-at (:grid wf) 5 5))   "the rock was mined to floor")
    (is (not (contains? (:mine-cells wf) [5 5]))    "the designation cleared")
    (is (some #(= :stone (:material %)) (entity/items wf)) "stone was produced from the dig")))
