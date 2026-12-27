(ns sim.zones-layer-test
  "Pure geometry for the stockpile-zone overlay — same headless discipline as
   selection-layer-test. The GL `draw` and the in-window appearance are not
   tested here."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.layers.tint  :as tint]
   [sim.render.layers.zones :as zones]))

(deftest rows-are-turned-over
  (is (= 9 (tint/bottom 0 10)) "the top row of the map is the highest in the world")
  (is (= 0 (tint/bottom 9 10))))

(deftest drag-preview-cells-spans-the-rect
  (testing "the live preview is the inclusive rect of the in-progress drag"
    (is (= #{[0 0] [1 0] [0 1] [1 1]}
           (zones/drag-preview-cells {:start [0 0] :current [1 1]})))
    (is (nil? (zones/drag-preview-cells nil)) "no drag -> nil")))
