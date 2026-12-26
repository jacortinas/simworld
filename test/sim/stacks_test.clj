(ns sim.stacks-test
  "Material is never lost or made: a colony that clears its sites, hauls, merges and
   builds is run for some minutes, and every unit is counted after every tick."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.simulation :as simulation]
   [sim.world      :as world]
   [sim.zone       :as zone]))

(defn- units
  "Material -> units in the world: lying about, in somebody's hands, brought to a site, or
   built into something."
  [w]
  (apply merge-with +
         (concat (map (fn [i] {(:material i) (:count i 1)}) (entity/items w))
                 (map #(if (entity/built? %) (:cost (defs/thing (:def %))) (:delivered %))
                      (entity/buildings w)))))

(defn- crowded
  "Cells with more than one stack, or with more in it than fits."
  [w]
  (let [grounded (filter :pos (entity/items w))]
    (concat (keep (fn [[cell n]] (when (> (long n) 1) cell)) (frequencies (map :pos grounded)))
            (keep #(when (> (long (:count % 1)) (entity/stack-limit %)) (:pos %)) grounded))))

(defn- in-limbo
  "Items that are neither on the ground nor in the hands of whoever is said to have them."
  [w]
  (remove #(or (:pos %) (= (:id %) (:carrying (entity/entity w (:carried-by %))))) (entity/items w)))

(defn- run
  "World `w` after `n` ticks, `(interfere w)` before each, or as soon as something is wrong:
   then ::wrong says what."
  [w n interfere]
  (let [before (units w)]
    (reduce (fn [w _]
              (let [w' (simulation/tick (interfere w))]
                (cond
                  (not= before (units w')) (reduced (assoc w' ::wrong [:units (units w')]))
                  (seq (crowded w'))       (reduced (assoc w' ::wrong [:crowded (crowded w')]))
                  (seq (in-limbo w'))      (reduced (assoc w' ::wrong [:limbo (in-limbo w')]))
                  :else                    w')))
            w (range n))))

(defn- scene []
  (reduce entity/add-entity
          (-> (world/initial-world {:width 16 :height 16 :seed 11})
              (zone/add-stockpile [1 1] [3 2]))
          (concat (for [i (range 5)] (entity/make-pawn (str i) [(+ 5 i) 8]))
                  [(entity/make-item :wood [6 3] 46) (entity/make-item :wood [9 4] 46)
                   (entity/make-item :wood [12 9] 7) (entity/make-item :wood [3 12] 60)
                   (entity/make-item :stone [8 12] 33) (entity/make-item :stone [14 2] 70)]
                  (for [x (range 7 12)] (entity/make-blueprint :wood-wall [x 6]))
                  (for [x (range 7 10)] (entity/make-blueprint :wall [x 14]))
                  ;; an item and a sapling (which gives nothing) are in the way of the bed
                  [(entity/make-blueprint :bed [13 12]) (entity/make-item :wood [13 13] 60)
                   (entity/make-tree [13 12] 0.1)])))

(deftest no-unit-is-lost-or-made
  (let [wf (run (scene) 7000 identity)]
    (is (nil? (::wrong wf)))
    (is (empty? (entity/blueprints wf)) "and everything is built")
    (testing "the rest is in the stockpile, in as few stacks as it takes"
      (is (every? #(zone/cell-zoned? wf (:pos %)) (entity/items wf)))
      (is (= {:wood 2 :stone 2} (frequencies (map :material (entity/items wf))))))))

(deftest orders-in-the-middle-of-the-work-lose-nothing
  (let [order (fn [w]
                (if-let [p (when (zero? (mod (:clock w) 40))
                             (first (filter #(and (:carrying %) (not= :forced (:priority (:job %))))
                                            (entity/pawns w))))]
                  (-> (job/assign w (:id p) (job/go-to [15 15]) job/forced-by-player)
                      (update ::orders (fnil inc 0)))
                  w))
        w     (run (scene) 3000 order)]
    (is (nil? (::wrong w)))
    (is (< 10 (::orders w)))))
