(ns sim.colony-plate-test
  "The plate's geometry (sim.ui.colony-plate/plate-rect) and its data source
   (worldgen's name-pass) are both pure, so both assert headlessly. The GL draw
   stays untested like every widget edge."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs            :as defs]
   [sim.ui.colonist-bar :as colonist-bar]
   [sim.ui.colony-plate :as plate]
   [sim.ui.layout       :as layout]
   [sim.world           :as world]
   [sim.worldgen        :as worldgen]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- plate-rect ------------------------------------------------------------

(deftest empty-colony-centers-in-the-top-band
  (let [[x y w h] (plate/plate-rect 800 600 60 0)]
    (is (= plate/plate-h h))
    (is (= (layout/center-x 800 w) x)
        "no chips to lean on: the plate takes the bar's centered spot")
    (is (= (- 600 layout/pad plate/plate-h) y) "flush with the top edge band")))

(deftest plate-sits-left-of-the-first-chip
  (let [n         3
        [cx _ _ _] (:rect (first (colonist-bar/chip-rects 800 600 (range n))))
        [x _ w _] (plate/plate-rect 800 600 60 n)]
    (is (= (- cx layout/gap w) (+ x 0))
        "plate right edge + gap = first chip's left edge")))

(deftest no-room-yields-nil
  (testing "a narrow viewport with a full bar: the plate skips itself rather
            than overlapping the Work button's reserved corner"
    (is (nil? (plate/plate-rect 420 600 200 5)))))

;; --- worldgen name-pass ----------------------------------------------------

(deftest name-pass-is-seeded-and-deterministic
  (let [w1 (:world (worldgen/name-pass {:world {} :seed 42}))
        w2 (:world (worldgen/name-pass {:world {} :seed 42}))
        w3 (:world (worldgen/name-pass {:world {} :seed 43}))]
    (is (string? (:colony-name w1)))
    (is (= (:colony-name w1) (:colony-name w2)) "same seed, same settlement")
    (is (contains? (set (:names (defs/name-pool :colony))) (:colony-name w1))
        "the name comes from the content pool")
    (is (string? (:colony-name w3)))))

(deftest initial-world-has-a-default-name
  (is (= "Colony" (:colony-name (world/initial-world {:width 5 :height 5})))
      "a REPL world that never ran worldgen still names itself"))

(deftest generated-world-is-christened
  (let [w (worldgen/generate (world/initial-world {:width 24 :height 24})
                             {:width 24 :height 24 :seed 7
                              :tree-count 4 :wood-count 2 :food-count 2
                              :stone-count 2 :sunflower-count 0})]
    (is (contains? (set (:names (defs/name-pool :colony))) (:colony-name w))
        "the full pipeline overrides the default via name-pass")))
