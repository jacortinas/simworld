(ns sim.new-game-test
  "What a new game starts with, whatever the last one left behind."
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [sim.app      :as app]
   [sim.clock    :as clock]
   [sim.entity   :as entity]
   [sim.ui-state :as ui]
   [sim.world    :as world]
   [sim.worldgen :as worldgen]))

(use-fixtures :each
  (fn [run]
    (let [before (mapv deref [world/world ui/ui-state app/app])]
      (try (run)
           (finally (clock/stop!)
                    (clock/set-speed! 1.0)
                    (mapv reset! [world/world ui/ui-state app/app] before))))))

(deftest a-new-game-looks-at-its-people-and-forgets-the-last-one
  (ui/select! 7)
  (ui/set-mode! :zone-stockpile)
  (ui/toggle-architect!)
  (ui/toggle-research-tab!)
  (ui/set-open-letter! 3)
  (ui/center-camera! 4734 455 3.0)
  (clock/set-speed! 15.0)
  (app/enter-play! (worldgen/generate (world/initial-world {}) {:width 60 :height 40 :seed 5}) 32)
  (let [{:keys [x y zoom]} (ui/camera)
        people (map :pos (entity/colonists @world/world))]
    (is (= 3 (count people)))
    (is (every? (fn [[px py]] (and (< (abs (- (* 32 (+ px 0.5)) x)) 160)
                                   (< (abs (- (* 32 (- 39.5 py)) y)) 160)))
                people)
        "everybody within five cells of the middle of the picture")
    (is (= ui/standard-zoom zoom)))
  (is (= [nil :select nil] [(ui/selected) (ui/mode) (ui/open-letter)]))
  (is (not-any? true? [(ui/architect-open?) (ui/research-tab-open?) (ui/work-tab-open?)]))
  (is (= 1.0 (clock/speed*)))
  (is (= :play (app/current-screen))))
