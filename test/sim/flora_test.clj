(ns sim.flora-test
  "Trees must GROW deterministically (same seed -> same forest), MATURE toward
   1.0 on the rare band, and SELF-SEED saplings only onto empty grass within
   reach, the renewable supply that makes the wood loop sustainable."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity   :as entity]
   [sim.flora    :as flora]
   [sim.rng      :as rng]
   [sim.tile     :as tile]
   [sim.world    :as world]
   [sim.simulation :as sim]))

(defn- grass-world
  "A fresh all-grass world with the given seed (for deterministic flora tests)."
  [seed]
  (world/initial-world {:width 12 :height 12 :seed seed}))

(defn- with-tree
  "Add a tree at `pos` with `growth` to `w`; returns [w' tree]."
  [w pos growth]
  (entity/spawn w (entity/make-tree pos growth)))

;; ---------------------------------------------------------------------------
;; Pure units
;; ---------------------------------------------------------------------------

(deftest mature-predicate
  (is (flora/mature? (entity/make-tree [0 0])))            ; default 1.0
  (is (flora/mature? (entity/make-tree [0 0] 1.0)))
  (is (not (flora/mature? (entity/make-tree [0 0] 0.5))))
  (is (not (flora/mature? (entity/make-tree [0 0] 0.0)))))

(deftest grown-growth-climbs-and-caps
  (testing "an immature tree gains its def's :growth-rate (0.02), capped at 1.0"
    (is (= 0.52 (flora/grown-growth (entity/make-tree [0 0] 0.5))))
    (is (= 1.0  (flora/grown-growth (entity/make-tree [0 0] 0.99))))
    (is (= 1.0  (flora/grown-growth (entity/make-tree [0 0] 1.0))))))

(deftest grass-cells-near-filters
  (testing "candidates are in-bounds grass within radius, excluding pos + occupied"
    (let [w     (grass-world 1)
          cells (flora/grass-cells-near w #{[6 5]} [5 5] 1)]
      (is (not (some #{[5 5]} cells)) "excludes the tree's own cell")
      (is (not (some #{[6 5]} cells)) "excludes an occupied cell")
      (is (every? (fn [[x y]] (and (<= 4 x 6) (<= 4 y 6))) cells) "stays within radius")
      (is (= 7 (count cells)) "8 neighbors minus the one occupied")))
  (testing "a non-grass cell is never a candidate (green space only)"
    (let [w (-> (grass-world 1)
                (update :grid tile/set-tile 6 5 :stone))]
      (is (not (some #{[6 5]} (flora/grass-cells-near w #{} [5 5] 1)))))))

;; ---------------------------------------------------------------------------
;; The rare-band system
;; ---------------------------------------------------------------------------

(deftest immature-tree-matures-without-sprouting
  (testing "one rare tick climbs an immature tree's growth and adds no sapling"
    (let [[w t]  (with-tree (grass-world 7) [5 5] 0.5)
          w'     (flora/grow-trees-system w [t])]
      (is (= 0.52 (:growth (entity/entity w' (:id t)))) "growth advanced one step")
      (is (= 1 (count (entity/trees w'))) "an immature tree does not self-seed"))))

(defn- sprout-clock
  "The first clock at which tree `tid` (under `seed`) rolls below `chance` and so
   sprouts. Lets the propagation test be deterministic without depending on which
   tick happens to fire (chance is content, 0.04)."
  [seed tid chance]
  (first (filter (fn [c] (< (first (rng/next-double (rng/derive-seed seed c tid))) chance))
                 (range 1000000))))

(deftest mature-tree-self-seeds-on-grass
  (testing "on a passing roll a mature tree adds ONE sapling on a nearby grass
            cell, at the def's :sprout-growth, deterministically"
    (let [seed   424242
          [w0 t] (with-tree (grass-world seed) [5 5] 1.0)
          tid    (:id t)
          clk    (sprout-clock seed tid 0.006)
          w      (assoc w0 :clock clk)
          w'     (flora/grow-trees-system w [(entity/entity w tid)])
          trees  (entity/trees w')
          sap    (first (filter #(not= tid (:id %)) trees))]
      (is (= 2 (count trees)) "exactly one sapling sprouted")
      (is (= 0.05 (:growth sap)) "the sapling starts at :sprout-growth")
      (is (= :grass (tile/tile-at (:grid w') (first (:pos sap)) (second (:pos sap)))))
      (let [[sx sy] (:pos sap)]
        (is (<= (max (Math/abs (- (long sx) 5)) (Math/abs (- (long sy) 5))) 4)
            "within :reproduce-radius 4 (Chebyshev)"))
      (testing "rerunning the same world reproduces the same sapling cell"
        (let [w'' (flora/grow-trees-system w [(entity/entity w tid)])]
          (is (= (map :pos (entity/trees w')) (map :pos (entity/trees w'')))))))))

(deftest no-sprout-on-failing-roll
  (testing "when the roll does NOT pass, the forest is unchanged"
    (let [seed   55
          [w0 t] (with-tree (grass-world seed) [5 5] 1.0)
          tid    (:id t)
          ;; a clock whose roll is >= chance (the common case)
          clk    (first (filter (fn [c] (>= (first (rng/next-double (rng/derive-seed seed c tid))) 0.006))
                                 (range 1000000)))
          w'     (flora/grow-trees-system (assoc w0 :clock clk) [(entity/entity w0 tid)])]
      (is (= 1 (count (entity/trees w')))))))

(deftest mature-tree-respects-crowd-limit
  (testing "a tree whose neighborhood already holds :crowd-limit (4) trees does NOT
            sprout, even on a passing roll, so a forest fills to a cap not a pack"
    (let [seed   424242
          ;; the center tree plus 4 neighbors within radius 4 = crowd at the limit
          w0     (reduce (fn [w pos] (first (with-tree w pos 1.0)))
                         (grass-world seed)
                         [[5 5] [4 5] [6 5] [5 4] [5 6]])
          center (first (filter #(= [5 5] (:pos %)) (entity/trees w0)))
          tid    (:id center)
          clk    (sprout-clock seed tid 0.006)        ; a roll that WOULD sprout
          before (count (entity/trees w0))
          w'     (flora/grow-trees-system (assoc w0 :clock clk) [(entity/entity w0 tid)])]
      (is (= before (count (entity/trees w'))) "the crowded tree did not self-seed"))))

(deftest forest-evolution-is-deterministic
  (testing "two worlds from the same seed tick to identical forests, and over enough
            time the forest self-seeds (grows); a different seed grows a different one.
            (Fully seeded, so deterministic: a passing run always passes.)"
    (let [build (fn [seed]
                  (let [w (reduce (fn [w pos] (first (with-tree w pos 1.0)))
                                  (grass-world seed)
                                  [[3 3] [8 8] [5 5] [10 10] [3 10] [10 3]])]
                    (nth (iterate sim/tick w) 30000)))
          a (build 99) b (build 99) c (build 12345)]
      (is (= (:entities a) (:entities b)) "same seed -> bit-identical forest")
      (is (> (count (entity/trees a)) 6) "the forest self-seeded past its 6 starters")
      (is (not= (map :pos (entity/trees a)) (map :pos (entity/trees c)))
          "a different seed grows a different forest"))))
