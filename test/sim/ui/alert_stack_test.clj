(ns sim.ui.alert-stack-test
  "Pure geometry for the top-right alert stack: the downward stack and the
   Y-flipped hit-test. The draw + selection sides read live Gdx / mutate
   ui-state, so they are exercised in-app (the time-controls split)."
  (:require
   [clojure.test        :refer [deftest is testing]]
   [sim.ui.alert-stack  :as stack]))

;; 800x600 viewport. Pills are 190x22 in the :alerts slot of the top-right
;; column, below the overlay toggles (22 + gap) AND the minimap (164 + gap):
;;   x = 800-8-190 = 602; y0 = 600-8-22-194 = 376; each next pill is 26 lower.

(deftest stack-rects-stack-downward-from-the-slot
  (let [rects (stack/stack-rects 800 600 3)]
    (is (= [0 1 2] (mapv :index rects)) "index 0 is the topmost (highest severity)")
    (testing "right-pinned at the standard pad, one column"
      (is (every? #(= 602.0 (double (first (:rect %)))) rects))
      (is (every? #(= 792.0 (+ (double (first (:rect %))) (double (nth (:rect %) 2)))) rects)))
    (testing "each pill sits below the last, gap included, never overlapping"
      (let [ys (mapv #(double (second (:rect %))) rects)]
        (is (= 376.0 (first ys)) "the top pill is in the :alerts slot")
        (is (apply > ys) "y decreases as the stack grows downward")
        (is (= [26.0 26.0] (mapv - (butlast ys) (rest ys))) "22 high + 4 gap")))))

(deftest stack-rects-degenerate-counts
  (is (= [] (stack/stack-rects 800 600 0)) "a quiet colony draws nothing")
  (is (= 1 (count (stack/stack-rects 800 600 1)))))

(deftest hit-index-flips-y-and-finds-the-pill
  (let [rects (stack/stack-rects 800 600 3)]
    (testing "a click inside a pill (Y-DOWN screen coords) returns its index"
      ;; pill 0 Y-up 376..398 flips to screen sy 202..224
      (is (= 0 (stack/hit-index rects 600 700 213)))
      ;; pill 1 Y-up 350..372 flips to sy 228..250
      (is (= 1 (stack/hit-index rects 600 700 238)))
      (is (= 2 (stack/hit-index rects 600 700 264))))
    (testing "a click off the stack returns nil"
      (is (nil? (stack/hit-index rects 600 400 300)) "middle of the screen")
      (is (nil? (stack/hit-index rects 600 700 226)) "in the gap between pills")
      (is (nil? (stack/hit-index rects 600 700 500)) "right column, well below"))))
