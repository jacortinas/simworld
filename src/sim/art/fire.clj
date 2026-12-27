(ns sim.art.fire
  "The pictures of fire. Functions [g i] like those in sim.art.things: 128 units to a tile, y down.
   `tongue` and `flame!` are what every fire in the game is drawn with."
  (:require
   [sim.art.ink :refer [fill! part!]]
   [sim.plug    :as plug]))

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

(def ^:private frames 6)

(def ^:private blazes
  "The tongues of a fire by how large it is, [x w h] each, the hindmost first. No outline: many
   stand side by side and have to run into one."
  [[[50 24 40] [76 26 46] [63 30 58]]
   [[38 34 70] [90 34 78] [64 46 104] [48 26 48] [80 28 54]]
   [[28 38 92] [98 40 104] [52 48 136] [78 46 152] [40 32 62] [90 32 70] [64 40 88]]])

(defn- blaze! "128 x 192. The rows are the sizes, the columns the frames." [g i]
  (let [size  (quot (long i) (long frames))
        frame (* 4.0 (/ (double (rem (long i) (long frames))) (double frames)))   ; once round
        layer (fn [narrow low rgb]
                (doseq [[k [x w h]] (map-indexed vector (blazes size))]
                  (fill! g (tongue x (- 178.0 (* 3.0 (double (rem (long k) 3)))) (* (double narrow) (double w)) (* (double low) (double h)) frame (* 1.7 (double k))) rgb)))]
    (layer 1.12 1.05 [176 52 28])
    (layer 0.92 0.90 [226 98 34])
    (layer 0.62 0.68 [246 168 56])
    (layer 0.34 0.42 [255 232 150])))

(plug/add! :image {:id :blaze :draw blaze! :grid [frames 3] :cell [128 192]})
