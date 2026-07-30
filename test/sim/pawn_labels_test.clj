(ns sim.pawn-labels-test
  "The label layer's core is pure camera math (world->screen), pure anchoring
   (label-anchor over interp/draw-pos) and a zoom gate, so all three assert
   headlessly. The GL draw stays untested like every widget edge."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.pawn-labels :as labels]))

;; --- world->screen ---------------------------------------------------------

(deftest camera-center-projects-to-screen-center
  (is (= [400.0 300.0]
         (labels/world->screen {:x 100.0 :y 80.0 :zoom 1.0} 800 600 100.0 80.0))))

(deftest zoom-scales-offsets-from-center
  (testing "zoom 2 = twice the world per screen pixel, so offsets halve"
    (is (= [500.0 300.0]
           (labels/world->screen {:x 100.0 :y 80.0 :zoom 2.0} 800 600 300.0 80.0)))
    (is (= [400.0 250.0]
           (labels/world->screen {:x 100.0 :y 80.0 :zoom 2.0} 800 600 100.0 -20.0)))))

(deftest pan-shifts-projection
  (let [p1 (labels/world->screen {:x 0.0 :y 0.0 :zoom 1.0} 800 600 50.0 50.0)
        p2 (labels/world->screen {:x 10.0 :y 0.0 :zoom 1.0} 800 600 50.0 50.0)]
    (is (= (- (first p1) 10.0) (first p2))
        "panning the camera right moves the point left on screen")))

;; --- label-anchor ----------------------------------------------------------

(deftest anchor-is-sprite-bottom-center
  (testing "settled pawn at [2 3] on a 10-high grid, 32px tiles: draw-pos is
            [64 192] (the Y-flip), so the anchor is 16px right of that"
    (is (= [80.0 192.0]
           (labels/label-anchor {:pos [2 3]} 32 10)))))

(deftest anchor-follows-the-glide
  (testing "a pawn halfway into a move anchors halfway between cells"
    (let [pawn {:pos [3 3]
                :job {:move {:from [2 3] :to [3 3] :elapsed 5 :cost 10}}}
          [ax _] (labels/label-anchor pawn 32 10)]
      (is (= 96.0 ax) "x = lerp(64, 96, 0.5) + 16 = 96"))))

;; --- zoom gate -------------------------------------------------------------

(deftest labels-vanish-when-zoomed-far-out
  (is (labels/visible-at-zoom? 1.0))
  (is (labels/visible-at-zoom? labels/max-label-zoom) "boundary is inclusive")
  (is (not (labels/visible-at-zoom? (+ labels/max-label-zoom 0.1)))))
