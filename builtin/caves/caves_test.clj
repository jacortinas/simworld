(ns caves.caves-test
  "Caves: that they can be walked into, are dark, hold what they should and stay up."
  (:require
   [clojure.test     :refer [deftest is testing]]
   [sim.entity       :as entity]
   [sim.flora        :as flora]
   [sim.fog          :as fog]
   [sim.gloom        :as gloom]
   [sim.light        :as light]
   [sim.pathfinding  :as pathfinding]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.simulation   :as simulation]
   [sim.systems]
   [sim.tile         :as tile]
   [sim.world        :as world]
   [sim.worldgen     :as wg]))

(defn- a-map [seed] (wg/generate (world/initial-world {}) {:seed seed}))

(deftest every-map-has-a-cave-with-something-at-its-end
  (doseq [{:keys [seed w]} (pmap (fn [seed] {:seed seed :w (a-map seed)}) [1 7 12345 5])]
    (testing (str "seed " seed)
      (let [trigger (fn [script] (first (filter #(= script (:script %)) (:triggers w))))
            [x y]   (:place (trigger :cave-end))
            crate   (first (filter #(= [x y] (:pos %)) (entity/buildings w)))]
        (is (seq (:goods (:holds crate))))
        (is (= gloom/deepest (gloom/level w x y)) "far from any daylight")
        (is (gloom/hidden? w [x y]) "and nobody knows of it")
        (is (some #(pathfinding/find-path w [80 80] %) (tile/neighbors-4 (:grid w) x y)) "one can walk there")
        (is (empty? (roof-support/unsupported-roof-cells w)) "the roof holds")
        (let [mouth (vec (take 2 (:place (trigger :cave-found))))
              way   (some #(pathfinding/find-path w mouth %) (tile/neighbors-4 (:grid w) x y))]
          (is (seq way))
          (is (>= 3 (count (remove (fn [[cx cy]] (roof/roofed? w cx cy)) way)))
              "and no daylight falls in between the mouth and the end"))
        (is (every? #(pos? (gloom/level w (first %) (second %)))
                    (map :pos (filter #(#{:glowcap :dusk-bell} (:def %)) (entity/trees w)))))
        (is (= (count (entity/trees w)) (count (distinct (map :pos (entity/trees w))))))
        (is (not-any? (fn [{[lx ly] :pos}] (fog/fogged? (:grid w) lx ly)) (light/lights w))
            "what is shut up in the rock does not shine through it")))))

(deftest the-same-seed-digs-the-same-caves
  (is (= (:tiles (:grid (a-map 7))) (:tiles (:grid (a-map 7))))))

(deftest a-mushroom-shines-until-it-is-picked
  (let [w     (a-map 7)
        ripe  (first (filter #(and (= :glowcap (:def %)) (flora/ripe? %)
                                   (not (fog/fogged? (:grid w) (first (:pos %)) (second (:pos %)))))
                             (entity/trees w)))
        lit?  (fn [w] (some #(= (:id ripe) (:id %)) (light/lights w)))
        after (entity/update-entity w (:id ripe) assoc :growth 0.3)]
    (is (= :harvest (flora/order ripe)))
    (is (lit? w))
    (is (not (lit? after)))
    (testing "and it grows again, at midnight, in the dark"
      (let [night (nth (iterate simulation/tick (assoc after :clock 22500)) 130)]
        (is (< 0.3 (:growth (entity/entity night (:id ripe)))))))))
