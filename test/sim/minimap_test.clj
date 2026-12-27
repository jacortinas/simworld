(ns sim.minimap-test
  "The minimap's coordinate bridge is pure arithmetic (aspect-fit, the
   world-pixel <-> panel mapping, the dot Y-flip, the viewport clamp), so it
   all asserts headlessly. The FBO blit and click warp stay the GL edge."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.minimap :as minimap]))

(def ^:private crect [10 10 146 146])

;; --- aspect fit ------------------------------------------------------------

(deftest square-map-fills-the-content-square
  (is (= [10.0 10.0 146.0 146.0] (minimap/map-rect crect 5120 5120))))

(deftest wide-map-letterboxes-vertically
  (let [[x y w h] (minimap/map-rect crect 200 100)]
    (is (= 146.0 w))
    (is (= 73.0 h) "half as tall as wide, like the map")
    (is (= 10.0 x))
    (is (= (+ 10.0 (/ (- 146.0 73.0) 2.0)) y) "centered in the leftover band")))

;; --- the coordinate bridge -------------------------------------------------

(deftest world-and-mini-roundtrip
  (let [mrect (minimap/map-rect crect 5120 5120)
        [mx my] (minimap/world->mini mrect 5120 5120 2560.0 1280.0)
        back    (minimap/mini->world mrect 5120 5120 mx my)]
    (is (= [2560.0 1280.0] back) "mini->world inverts world->mini exactly")))

(deftest corners-map-to-corners
  (let [mrect [10.0 10.0 146.0 146.0]]
    (is (= [10.0 10.0] (minimap/world->mini mrect 5120 5120 0.0 0.0)))
    (is (= [156.0 156.0] (minimap/world->mini mrect 5120 5120 5120.0 5120.0)))))

(deftest clicks-outside-the-image-return-nil
  (let [mrect (minimap/map-rect crect 200 100)]
    (is (nil? (minimap/mini->world mrect 200 100 12.0 12.0))
        "inside the panel but in the letterbox band is not on the map")))

;; --- dot placement ---------------------------------------------------------

(deftest dot-flip-matches-the-render-transform
  (testing "tile [2 3] on a 10-high grid at 32px centers at (80, 208), the
            same Y-flip every world layer applies"
    (let [[x0 kx y0 ky] (minimap/cells-on [0 0 320 320] 10 10)]
      (is (= [80.0 208.0] [(+ x0 (* 2 kx)) (- y0 (* 3 ky))])))))

;; --- viewport clamp --------------------------------------------------------

(deftest viewport-rect-clamps-to-the-map-image
  (let [bounds [10.0 10.0 146.0 146.0]]
    (is (= [10.0 10.0 50.0 50.0]
           (minimap/clamp-rect [0.0 0.0 60.0 60.0] bounds))
        "a camera overhanging the map edge clips to the image")
    (is (nil? (minimap/clamp-rect [500.0 500.0 10.0 10.0] bounds))
        "fully outside vanishes")))
