(ns sim.ui.overlay-toggles-test
  "Pure-core tests for the top-right overlay-toggle row: button layout and the
   Y-flipped hit-test. The draw + ui-state toggle sides read live Gdx / mutate the
   ui-state atom, so they are exercised in-app, not here (like time-controls-test)."
  (:require
   [clojure.test           :refer [deftest is testing]]
   [sim.ui.overlay-toggles :as ot]))

;; 800x600 viewport. cluster-w = 5*58 + 4*4 = 306, in the OUTERMOST slot of the
;; top-right column (Phase C moved the time controls to the bottom right, so
;; this row is now flush with the corner):
;;   x0 = 800-8-306 = 486; y = 600-8-22 = 570. Buttons left->right, w=58, gap=4:
;;     paths    [486 570 58 22] right 544
;;     regions  [548 570 58 22] right 606
;;     pathgrid [610 570 58 22] right 668
;;     rooms    [672 570 58 22] right 730
;;     roof     [734 570 58 22] right 792 (= 800 - pad)
(deftest button-rects-order-and-fit
  (let [rects (ot/button-rects 800 600)]
    (testing "five overlay buttons in order"
      (is (= [:paths :regions :pathgrid :rooms :roof] (mapv :id rects)))
      (is (= ["Paths" "Regions" "Grid" "Rooms" "Roof"] (mapv :label rects))))
    (testing "anchored top-right: last button's right edge sits pad from the edge"
      (let [[x _ w _] (:rect (last rects))]
        (is (= 792.0 (+ (double x) (double w))))))
    (testing "all buttons share the top-anchored baseline"
      (is (every? #(= 570.0 (double (second (:rect %)))) rects)))))

(deftest hit-id-flips-y-and-finds-the-button
  (let [rects (ot/button-rects 800 600)]
    (testing "a click inside a button (Y-DOWN screen coords) returns its id"
      ;; row Y-up 570..592 flips to screen sy 8..30
      (is (= :paths (ot/hit-id rects 600 515 15)))
      (is (= :rooms (ot/hit-id rects 600 701 15)))
      (is (= :roof  (ot/hit-id rects 600 763 15))))
    (testing "a click off the cluster returns nil"
      (is (nil? (ot/hit-id rects 600 400 300)))     ; middle of screen
      (is (nil? (ot/hit-id rects 600 763 200))))))   ; right column, wrong row
