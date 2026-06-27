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

(deftest detail-tracks-visible-cell-count
  (testing "detail sprites draw only while few cells are on screen (zoomed in),
            off when many cells are visible (zoomed out / large viewport)"
    (is (true?  (cull/detail? [0 0 9 9])) "100 cells: detail on")
    (is (true?  (cull/detail? [0 0 49 49])) "2500 cells: still on")
    (is (false? (cull/detail? [0 0 79 79])) "6400 cells: detail off (quads only)")
    (is (false? (cull/detail? [0 0 159 159])) "25600 cells: off")))

(deftest block-size-grows-with-visible-cells
  (testing "block is 1 when zoomed in, grows so quad count stays bounded zoomed out"
    (is (= 1 (cull/block-size [0 0 49 49])) "2500 cells: per-cell (block 1)")
    (is (= 1 (cull/block-size [0 0 79 79])) "6400 < budget: still 1")
    (is (<= 2 (cull/block-size [0 0 159 159])) "25600 cells: block >= 2")
    (testing "the drawn-quad count stays near/under the budget"
      (let [b      (cull/block-size [0 0 159 159])
            quads  (* (Math/ceil (/ 160.0 b)) (Math/ceil (/ 160.0 b)))]
        (is (<= quads 8000) "blocks keep quads under the budget")))))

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

(deftest in-bounds-predicate
  (is (cull/in-bounds? [2 2 5 5] [3 4]))
  (is (not (cull/in-bounds? [2 2 5 5] [6 4])))
  (is (not (cull/in-bounds? [2 2 5 5] [3 1]))))
