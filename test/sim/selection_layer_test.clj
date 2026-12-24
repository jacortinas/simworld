(ns sim.selection-layer-test
  "Pure geometry for the world-space selection box — sim.render.layers.selection.
   The draw fn issues libGDX calls (untestable headless); selection-box-rects
   is the testable part, same split as the debug layer's path->segments."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.layers.selection :as selection]))

(deftest box-is-four-edge-rects-around-a-world-pixel
  (testing "four thin rects framing the tile whose bottom-left world-pixel is
            [px py]; the Y-flip now lives upstream in sim.render.interp/draw-pos"
    (let [t    selection/box-thickness
          ;; bottom-left pixel [64 96] (e.g. tile [2 1] at ts=32, height=5);
          ;; tile rect is (64,96) 32x32.
          rects (selection/selection-box-rects [64.0 96.0] 32)]
      ;; order: bottom, top, left, right
      (is (= [[64.0          96.0          32.0 t]
              [64.0          (- 128.0 t)   32.0 t]
              [64.0          96.0          t    32.0]
              [(- 96.0 t)    96.0          t    32.0]]
             rects)))))

(deftest box-frames-a-multicell-footprint
  (testing "the 3-arg form frames an explicit w x h box (a building footprint)"
    (let [t     selection/box-thickness
          ;; a 2-wide, 3-tall footprint box at bottom-left [10 20]: 64 x 96 px
          rects (selection/selection-box-rects [10.0 20.0] 64 96)]
      (is (= [[10.0       20.0        64.0 t]
              [10.0       (- 116.0 t) 64.0 t]
              [10.0       20.0        t    96.0]
              [(- 74.0 t) 20.0        t    96.0]]
             rects)))))

(deftest the-box-goes-around-the-body-or-the-cells
  (let [w {:grid {:width 5 :height 5} :entities {}}]
    (let [[x y bw bh] (selection/frame w {:id 1 :kind :pawn :pos [2 1]} 32)]
      (is (< 64 x (+ x bw) 96) "slimmer than the cell, [64 96] to [96 128]")
      (is (< 128 (+ y bh)) "and over its top, for the head")
      (is (< 90 y 97)))
    (is (= [64.0 96.0 32.0 32.0] (selection/frame w {:id 2 :kind :tree :pos [2 1]} 32)))
    (is (= [64.0 64.0 32.0 64.0] (selection/frame w {:id 3 :kind :building :pos [2 1] :size [1 2]} 32)))))

(deftest box-thickness-is-positive
  (testing "box-thickness is a usable positive line width"
    (is (pos? selection/box-thickness))))
