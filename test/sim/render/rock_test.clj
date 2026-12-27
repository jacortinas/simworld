(ns sim.render.rock-test
  "Mountain rock pixels: slopes instead of steps, and no seams between cells."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.render.rock :as rock]
   [sim.tile        :as tile]))

(def ^:private n 32)

(defn- grid-of "Rows of a picture: # is rock, anything else grass." [& rows]
  (reduce (fn [g [x y]] (tile/set-tile g x y :stone))
          (tile/make-grid (count (first rows)) (count rows))
          (for [[y row] (map-indexed vector rows) [x c] (map-indexed vector row) :when (= c \#)] [x y])))

(defn- alpha [grid x y px py]
  (bit-and 255 (aget (rock/cell-pixels grid 5 x y n) (+ (long px) (* n (long py))))))
(defn- solid? [& args] (> (long (apply alpha args)) 200))

(deftest corners-are-cut-and-filled
  (let [g (grid-of "......"
                   ".###.."
                   ".###.."
                   ".##..."
                   "......")]
    (testing "an outer corner is open ground, its cell's middle is rock"
      (is (not (solid? g 1 1 1 1)))
      (is (solid? g 1 1 16 16)))
    (testing "rock leans into the inner corner of the open cell, and only there"
      (is (solid? g 3 3 0 0))
      (is (not (solid? g 3 3 16 16))))
    (is (not (solid? g 5 4 16 16)) "open ground stays open")))

(deftest cells-meet-without-seams
  (testing "a point on a border has one value, whichever cell asks, down to where the
            front face looks"
    (let [g     (grid-of "........"
                         "..####.."
                         ".#####.."
                         ".###.#.."
                         "..##...."
                         "........")
          field (fn [x y u v] (#'rock/field (#'rock/flags-around g (boolean-array (map tile/opaque? (:tiles g))) x y)
                                            (double u) (double v)))
          same? (fn [a b] (< (Math/abs (- (double a) (double b))) 1e-9))]
      (is (every? true? (for [y (range 6) x (range 7) v (range 0 170 5)]
                          (same? (field x y 128 v) (field (inc x) y 0 v)))))
      (is (every? true? (for [y (range 5) x (range 8) u (range 0 129 8) v (range 0 43 6)]
                          (same? (field x y u (+ 128 v)) (field x (inc y) u v))))))))

(deftest which-cells-show-rock
  (let [g (grid-of "......." ".#####." ".#####." ".#####." ".#####." ".#####." ".......")]
    (is (rock/shows? g 1 1))
    (is (rock/shows? g 0 0) "open, but a shadow may fall on it")
    (is (not (rock/shows? g 3 3)) "buried: the fog layer fills it"))
  (is (not (rock/shows? (tile/make-grid 5 5) 2 2)))
  (is (= (seq (rock/cell-pixels (grid-of "##" "#.") 5 0 0 n)) (seq (rock/cell-pixels (grid-of "##" "#.") 5 0 0 n)))
      "same map, same seed, same picture"))

(deftest digging-makes-only-the-edge-around-it-anew
  (let [all    (for [x (range 3 12) y (range 3 12)] [x y])
        before (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) (tile/make-grid 16 16) all)
        dug    (tile/set-tile before 3 6 :rough-stone)
        as-seq (fn [{:keys [edges]}] (mapv #(when % (vec %)) edges))
        old    (rock/outline before 5)
        new    (rock/outline dug 5)]
    (is (= new (rock/outline dug 5)) "asked again, the same")
    (is (identical? (aget ^objects (:edges old) (+ 11 (* 16 11))) (aget ^objects (:edges new) (+ 11 (* 16 11)))) "far off it is kept")
    (is (not= (as-seq old) (as-seq new)))
    (rock/outline before 6)                                   ; forget it
    (is (= (as-seq new) (as-seq (rock/outline dug 5))) "and it is what a new map would have")))
