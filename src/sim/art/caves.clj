(ns sim.art.caves
  "The pictures of sim.caves: two kinds of mushroom that shine, and picked ones. Functions
   [g i] like those in sim.art.things: 128 units to a tile, y down. The plants are four
   individuals across, by stage down: young, picked or growing, ripe."
  (:require
   [sim.art.ink :as ink :refer [clipped fill! line! oval part! plus]]
   [sim.plug    :as plug])
  (:import
   (java.util Random)))

(set! *warn-on-reflection* true)

(def ^:private stalk [206 202 188])

(defn- cap
  "A mushroom's hat, `w` wide and `h` high, its rim at y."
  [x y w h]
  (let [x (double x) y (double y) w (double w) h (double h)]
    (format "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Z"
            (- x (/ w 2)) y  (- x (/ w 2)) (- y (* 0.75 h)) (- x (* 0.25 w)) (- y h) x (- y h)
            (+ x (* 0.25 w)) (- y h) (+ x (/ w 2)) (- y (* 0.75 h)) (+ x (/ w 2)) y
            x (+ y (* 0.24 h)) (- x (/ w 2)) y)))

(defn- mushroom!
  "One with its foot at [x y], `s` times full size, in color `rgb`; `ripe?` ones have spots
   that shine."
  [g [x y s] rgb wide tall ripe?]
  (let [x (double x) y (double y) s (double s)
        w (* s (double wide)) h (* s (double tall)) top (- y (* 0.62 h))]
    (part! g (plus (oval x (- y 3) (* 0.14 w) 5) (ink/box (- x (* 0.10 w)) top (* 0.20 w) (- y top 3))) stalk {:line 3.6 :depth 3})
    (let [hat (cap x top w (* 0.62 h))]
      (part! g hat rgb {:line 4 :depth 5})
      (when ripe?
        (clipped g hat
                 #(doseq [[dx dy r] [[-0.24 -0.20 0.09] [0.06 -0.40 0.10] [0.27 -0.16 0.07] [0.02 -0.12 0.05]]]
                    (fill! g (oval (+ x (* (double dx) w)) (+ top (* (double dy) h)) (* (double r) w) (* 0.8 (double r) w))
                           [236 252 255])))))))

(def ^:private groups
  "[x y size] of each in a group, the farther ones first."
  [[[40 88 0.72] [90 84 0.62] [66 114 1.0]]
   [[86 86 0.80] [48 96 0.62] [80 116 0.66] [36 117 0.90]]
   [[62 82 0.60] [34 104 0.84] [90 112 1.0]]
   [[44 84 0.66] [94 96 0.90] [58 116 0.84]]])

(defn- plant
  "Drawing function for a kind: `rgb` ripe, `dull` before that."
  [rgb dull wide tall drop]
  (fn [g i]
    (let [i (long i) row (quot i 4) all (nth groups (rem i 4))]
      (doseq [[x y s] (if (zero? row) (take-last 2 all) all)]
        (mushroom! g [x (+ (long y) (long drop)) (* (double s) (double (nth [0.42 0.62 1.0] row)))]
                   (if (= 2 row) rgb dull) wide tall (= 2 row))))))

(defn- picked! "One, some, a heap." [g i]
  (let [r (Random. (+ 77 (long i)))]
    (doseq [[x y s] (nth [[[64 100 1.0]]
                          [[42 86 0.8] [88 88 0.8] [64 110 0.9]]
                          [[64 62 0.8] [40 82 0.8] [88 82 0.8] [26 108 0.8] [64 104 0.85] [102 108 0.8] [46 116 0.7] [84 117 0.7]]]
                         (long i))]
      (mushroom! g [x y s] (if (< (.nextDouble r) 0.75) [120 176 190] [150 132 180]) 46 48 false))))

(plug/add-all! :image
  [{:id :glowcap   :draw (plant [58 190 226] [92 128 138] 50 58 0) :grid [4 3]}
   {:id :dusk-bell :draw (plant [168 120 236] [118 104 142] 40 84 30) :grid [4 3] :cell [128 160]}
   {:id :mushrooms :draw picked! :grid [3 1]}])
