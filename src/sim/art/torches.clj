(ns sim.art.torches
  "The pictures of sim.torches: a torch that stands, one in the hand, and the button. Functions
   [g i] like those in sim.art.things: 128 units to a tile, y down. The flame has four frames
   and is drawn small and bright: what makes it a fire is the light it throws, not its size."
  (:require
   [sim.art.ink :as ink :refer [fill! line! oval part! round]]
   [sim.plug    :as plug]))

(set! *warn-on-reflection* true)

(def ^:private wood  [116 84 56])
(def ^:private cloth [92 74 66])

(defn- flame
  "A tongue of fire `w` wide and `h` high that stands on [x y], leaning by frame `i`."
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

(defn- fire! [g x y w h i]
  (part! g (flame x y w h i 0) [216 96 38] {:line 4 :depth 0.1 :dark 0.0 :light 0.0})
  (fill! g (flame x (- (double y) 1) (* 0.70 (double w)) (* 0.72 (double h)) i 1) [242 156 54])
  (fill! g (flame x (- (double y) 2) (* 0.40 (double w)) (* 0.44 (double h)) i 2) [255 228 142]))

(defn- standing! "128 x 192: a post with an iron basket, its foot in the middle of the cell." [g i]
  (doseq [d ["M64 158 L42 172" "M64 158 L86 172" "M64 156 L64 176"]]
    (line! g d ink/ink 13) (line! g d wood 7))
  (part! g (round 58 72 12 94 5) wood {:line 4 :depth 4})
  (part! g "M46 60 L82 60 L75 82 L53 82 Z" [96 92 98] {:line 4 :depth 5})
  (fire! g 64 66 32 50 i))

(defn- in-hand! "64 x 128, held at the lower end." [g i]
  (part! g (round 27 58 10 62 5) wood {:line 4 :depth 3})
  (part! g (round 22 50 20 20 7) cloth {:line 4 :depth 4})
  (fire! g 32 56 26 44 i))

(defn- button! [g _]
  (part! g (ink/turned (round 56 60 16 58 6) 64 64 22) wood {:line 5 :depth 5})
  (part! g (ink/turned (round 50 48 28 24 8) 64 64 22) cloth {:line 5 :depth 5})
  (fire! g 71 56 42 48 1))

(plug/add-all! :image
  [{:id :torch         :draw standing! :grid [4 1] :cell [128 192]}
   {:id :torch-in-hand :draw in-hand!  :grid [4 1] :cell [64 128]}
   {:id :icon-torch    :draw button!}])
