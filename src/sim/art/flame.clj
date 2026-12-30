(ns sim.art.flame
  "What every fire in the game is drawn with: 128 units to a tile, y down."
  (:require
   [sim.art.ink :refer [fill! part!]]))

(set! *warn-on-reflection* true)

(defn tongue
  "A tongue of fire `w` wide and `h` high that stands on [x y], leaning by frame `i`; `k` tells
   those of one fire apart."
  [x y w h i k]
  (let [x (double x) y (double y) w (double w) h (double h)
        t    (Math/toRadians (+ (* 90.0 (double i)) (* 80.0 (double k))))
        lean (* 0.22 w (Math/sin t))
        top  (- y (* h (+ 1.0 (* 0.08 (Math/cos t)))))]
    (format "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
            (- x (* 0.5 w)) (- y (* 0.18 h))
            (- x (* 0.52 w)) (- y (* 0.50 h)) (+ (- x (* 0.12 w)) lean) (- y (* 0.62 h)) (+ x lean) top
            (+ x (* 0.18 w) lean) (- y (* 0.60 h)) (+ x (* 0.54 w)) (- y (* 0.50 h)) (+ x (* 0.5 w)) (- y (* 0.18 h))
            (+ x (* 0.40 w)) (+ y (* 0.06 h)) (- x (* 0.40 w)) (+ y (* 0.06 h)) (- x (* 0.5 w)) (- y (* 0.18 h)))))

(defn flame!
  "A small steady flame with an outline, of a torch."
  [g x y w h i]
  (part! g (tongue x y w h i 0) [216 96 38] {:line 4 :depth 0.1 :dark 0.0 :light 0.0})
  (fill! g (tongue x (- (double y) 1) (* 0.70 (double w)) (* 0.72 (double h)) i 1) [242 156 54])
  (fill! g (tongue x (- (double y) 2) (* 0.40 (double w)) (* 0.44 (double h)) i 2) [255 228 142]))
