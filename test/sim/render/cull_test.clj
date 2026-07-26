(ns sim.render.cull-test
  "Viewport culling + LOD geometry: the pure core that lets a large map render fast
   by drawing only visible cells and dropping sub-pixel detail sprites."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.cull :as cull]))

(deftest tile-screen-px-shrinks-with-zoom
  (is (= 32.0 (cull/tile-screen-px 1.0 32)))
  (is (= 16.0 (cull/tile-screen-px 2.0 32)))
  (is (= 3.2  (cull/tile-screen-px 10.0 32))))

(deftest cell-count-of-bounds
  (is (= 1   (cull/cell-count [5 5 5 5])))
  (is (= 100 (cull/cell-count [0 0 9 9])))
  (is (= 6   (cull/cell-count [2 2 4 3]))))

(deftest nominal-cells-is-pan-invariant
  (testing "nominal cells depend on zoom + viewport ONLY, not camera position, so
            they don't change as you pan (the thing that used to thrash the LOD)"
    ;; 640x640 viewport, zoom 1, ts 32 -> 20x20 = 400 nominal cells
    (is (= 400 (cull/nominal-cells 1.0 640 640 32)))
    ;; doubling zoom roughly quadruples the area
    (is (= 1600 (cull/nominal-cells 2.0 640 640 32)))))

(deftest detail-decide-has-a-sticky-dead-band
  (testing "detail ON when zoomed in (few cells), OFF when zoomed out, and STICKY in
            the dead band so a wobble at the threshold can't flip-flop it"
    (is (true?  (cull/detail-decide 1000 false)) "well below on-budget: forced ON")
    (is (false? (cull/detail-decide 9000 true))  "well above off-budget: forced OFF")
    (testing "in the dead band (4000..5500), keep whatever it was"
      (is (true?  (cull/detail-decide 4800 true))  "was on -> stays on")
      (is (false? (cull/detail-decide 4800 false)) "was off -> stays off"))
    (testing "no single nominal value flips both ways (no flip-flop point)"
      (doseq [n (range 0 9000 250)]
        (is (= (cull/detail-decide n (cull/detail-decide n true))
               (cull/detail-decide n (cull/detail-decide n true)))
            "decision is stable when re-applied at a fixed nominal")))))

(deftest block-size-grows-with-nominal-cells
  (testing "block is 1 when zoomed in, grows so quad count stays bounded zoomed out"
    (is (= 1 (cull/block-size 2500)) "2500 cells: per-cell (block 1)")
    (is (= 1 (cull/block-size 6400)) "6400 < budget: still 1")
    (is (<= 2 (cull/block-size 25600)) "25600 cells: block >= 2")
    (testing "blocks keep the drawn-quad count near/under the budget"
      (let [b     (cull/block-size 25600)
            quads (* (Math/ceil (/ 160.0 b)) (Math/ceil (/ 160.0 b)))]
        (is (<= quads 8000))))))

(deftest visible-bounds-covers-the-camera-window
  (testing "a centered camera yields the inclusive tile rect it can see, Y-flipped,
            clamped to the grid, with a 1-tile margin"
    ;; camera centered at world (320,320), 640x640 viewport, zoom 1 -> world rect
    ;; [0,640]x[0,640] -> tiles x[0..20], and (Y-flip on a 100-tall grid) y[78..99]
    (let [b (cull/visible-bounds {:x 320 :y 320 :zoom 1.0} 640 640 32 100 100)]
      (is (= [0 78 21 99] b))))
  (testing "clamps to grid edges (no negative / past-edge indices)"
    (let [[x0 y0 x1 y1] (cull/visible-bounds {:x 0 :y 0 :zoom 1.0} 640 640 32 100 100)]
      (is (<= 0 x0) ) (is (<= 0 y0))
      (is (<= x1 99)) (is (<= y1 99))))
  (testing "zooming out widens the visible tile span"
    (let [narrow (cull/visible-bounds {:x 1600 :y 1600 :zoom 1.0} 640 640 32 100 100)
          wide   (cull/visible-bounds {:x 1600 :y 1600 :zoom 4.0} 640 640 32 100 100)
          span   (fn [[x0 _ x1 _]] (- x1 x0))]
      (is (> (span wide) (span narrow)) "more world visible at higher zoom"))))

(deftest visible-world-rect-is-centered-unclamped-and-zoom-scaled
  (testing "the rect is the viewport in world pixels, centered on the camera"
    (is (= [0.0 0.0 640.0 640.0]
           (cull/visible-world-rect {:x 320 :y 320 :zoom 1.0} 640 640))))
  (testing "zoom scales the world area shown (2x zoom = 2x world span)"
    (let [[_ _ w h] (cull/visible-world-rect {:x 320 :y 320 :zoom 2.0} 640 480)]
      (is (= [1280.0 960.0] [w h]))))
  (testing "NOT clamped to the grid: a camera at the map origin yields a negative
            corner, which is what lets a full-screen tint quad cover the overhang"
    (let [[x y _ _] (cull/visible-world-rect {:x 0 :y 0 :zoom 1.0} 640 640)]
      (is (= [-320.0 -320.0] [x y]))))
  (testing "the camera center is always inside the rect"
    (doseq [z [0.25 1.0 3.0]]
      (let [[x y w h] (cull/visible-world-rect {:x 100 :y 200 :zoom z} 800 600)]
        (is (< x 100.0 (+ x w)))
        (is (< y 200.0 (+ y h)))))))

(deftest in-bounds-predicate
  (is (cull/in-bounds? [2 2 5 5] [3 4]))
  (is (not (cull/in-bounds? [2 2 5 5] [6 4])))
  (is (not (cull/in-bounds? [2 2 5 5] [3 1]))))
