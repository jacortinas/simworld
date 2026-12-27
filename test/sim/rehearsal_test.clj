(ns sim.rehearsal-test
  "What is drawn behind the loading screen leaves no trace."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs              :as defs]
   [sim.entity            :as entity]
   [sim.screens.rehearsal :as rehearsal]
   [sim.ui-state          :as ui]
   [sim.ui.systems]
   [sim.world             :as world]
   [sim.worldgen          :as worldgen]))

(deftest every-zoom-by-day-and-night-and-with-a-hole
  (let [w      (-> (worldgen/generate (world/initial-world {}) {:width 60 :height 40 :seed 5})
                   (world/seed-colony 5 [[29 20] [30 20] [31 20]]))
        scenes (rehearsal/scenes w 960 640)
        kinds  (group-by :zoom scenes)]
    (is (= 8 (count kinds)))
    (is (every? #(< 1 (count (distinct (map (comp :grid :world) %)))) (vals kinds)) "some of them dug")
    (is (every? #(< 1 (count (filter (comp :lit? :torch) (mapcat (comp entity/pawns :world) %)))) (vals kinds)))
    (is (every? #(some (comp seq :fires :world) %) (vals kinds)) "a fire at every zoom")
    (is (= (set (keys (defs/all :weather))) (set (keep (comp :kind :weather :world) (filter (comp seq :lightning :world) scenes)))))
    (is (some (comp :snow :world) scenes) "and what the layers ask for")
    (testing "the last one has the ground as it is, by identity, so nothing is painted again"
      (is (identical? (:grid w) (:grid (:world (peek scenes))))))
    (is (= #{(set (keys (:entities w)))} (set (map (comp set keys :entities :world) scenes))) "nobody new")))

(deftest the-camera-goes-back
  (let [before @ui/ui-state]
    (try
      (ui/center-camera! 10 20 0.8)
      (is (= [{:x 5.0 :y 6.0 :zoom 2.0} :w]
             (let [seen (atom nil)]
               (rehearsal/draw! {:world :w :x 5 :y 6 :zoom 2} #(reset! seen [(ui/camera) %]))
               @seen)))
      (is (= {:x 10.0 :y 20.0 :zoom 0.8} (ui/camera)))
      (finally (reset! ui/ui-state before)))))
