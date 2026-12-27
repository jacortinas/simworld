(ns sim.render.sight-test
  "How far a light gets, as the shader is told."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.rock  :as rock]
   [sim.render.sight :as sight]
   [sim.tile         :as tile]))

(defn- room
  "Flags for a map 20 wide, with walls at `cells`."
  [& cells]
  (let [a (boolean-array 400)]
    (doseq [[x y] cells] (aset a (+ (long x) (* 20 (long y))) true))
    {:stops a :width 20}))

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 0.08))

(deftest a-ray-ends-at-the-wall-and-says-how-thick-it-is
  (let [row (sight/walls (room [14 10] [10 6] [10 5] [10 4]) [10.5 10.5] 8)
        at  (fn [dx dy] (sight/toward row 8 dx dy))]
    (is (near? 3.5 (:wall (at 1 0))))
    (is (near? 1.0 (:thick (at 1 0))))
    (is (:side? (at 1 0)) "through its left side")
    (is (near? 3.5 (:wall (at 0 -1))))
    (is (near? 3.0 (:thick (at 0 -1))) "three walls one behind the other")
    (is (not (:side? (at 0 -1))))
    (is (= sight/nothing (:wall (at -1 0))) "nothing on that side")))

(deftest a-torch-in-a-doorway-shines-on-both-sides
  (let [row (sight/walls (room [10 9] [10 10] [10 11]) [10.5 10.5] 8)]
    (is (= sight/nothing (:wall (sight/toward row 8 1 0))))
    (is (= sight/nothing (:wall (sight/toward row 8 -1 0))))
    (is (near? 0.5 (:wall (sight/toward row 8 0 1))) "and on the walls beside it")))

(deftest a-body-stands-in-the-way-as-broad-as-it-is
  (let [bare (sight/walls (room) [10.5 10.5] 8)
        row  (sight/with-bodies bare [10.5 10.5] 8 [[13.5 10.5 0.25] [15.5 10.5 0.25] [10.6 10.6 0.25]])
        body (fn [dx dy] (:body (sight/toward row 8 dx dy)))]
    (is (near? 3.0 (body 1 0)) "the first of two in a line")
    (is (near? 3.0 (body 3 0.2)))
    (is (nil? (body 3 0.4)) "past the shoulder")
    (is (nil? (body -1 -1)) "and one who stands in the fire is no wall round it")
    (is (nil? (:body (sight/toward bare 8 1 0))) "the row without them stays as it was")
    (testing "also across the direction where the count begins"
      (is (near? 3.0 (body 3 -0.2))))))

(deftest what-is-nearest-in-each-direction-and-beside-it
  (let [r (java.util.Random. 7)
        cell (fn [] [(.nextInt r 20) (.nextInt r 20)])
        two  (fn [^bytes b k] (+ (* 256 (bit-and 255 (aget b k))) (bit-and 255 (aget b (inc k)))))
        n    sight/rays]
    (dotimes [_ 8]
      (let [bodies (repeatedly 6 (fn [] [(* 20 (.nextDouble r)) (* 20 (.nextDouble r)) 0.24]))
            row    (sight/with-bodies (sight/walls (apply room (repeatedly 12 cell)) [10.5 10.5] 8) [10.5 10.5] 8 bodies)
            near   (sight/nearest row 8)
            wall   (fn [i] (two row (* 4 (Math/floorMod (int i) (int n)))))
            all    (fn [i] (let [b (bit-and 255 (aget row (+ 3 (* 4 (Math/floorMod (int i) (int n))))))]
                             (if (= 255 b) (wall i) (min (wall i) (long (* 256 8 (/ b 254.0)))))))
            reach  (+ 2 (long (Math/ceil (* n (/ sight/beside 2 Math/PI)))))]
        (is (every? true? (for [i (range 0 n 7)
                                :let [round (range (- i reach) (+ i reach 1))]]
                            (and (= (two near (* 4 i)) (reduce min (map all round)))
                                 (= (two near (+ 2 (* 4 i))) (reduce min (map wall round)))))))))))

;; --- mountains ------------------------------------------------------------------

(defn- hills
  "What light meets on a map 20 by 20 with rock at `cells`, and the map."
  [& cells]
  (let [grid (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) (tile/make-grid 20 20) cells)
        {:keys [rocks edges]} (rock/outline grid 5)]
    [{:stops rocks :edges edges :width 20} grid]))

(defn- painted?
  "Is there rock, not just its soft edge, in the picture at (x, y), in cells?"
  [grid x y]
  (let [n 64 cx (long (Math/floor x)) cy (long (Math/floor y))
        px (long (* n (- (double x) cx))) py (long (* n (- (double y) cy)))]
    (< 200 (bit-and 255 (aget (rock/cell-pixels grid 5 cx cy n) (+ px (* n py)))))))

(deftest a-light-that-can-tell-no-difference-reaches-as-far-as-before
  (let [rnd   (java.util.Random. 4)
        light [30.5 30.5]
        lay   (fn [grid from most] (tile/set-tile grid (+ from (.nextInt rnd most)) (+ from (.nextInt rnd most)) (if (.nextBoolean rnd) :stone :grass)))
        met   (fn [grid] (let [{:keys [rocks edges]} (rock/outline grid 5)] {:stops rocks :edges edges :width 60}))
        grids (take 250 (iterate #(if (.nextBoolean rnd) (lay % 24 13) (lay % 0 60))      ; near the light, or anywhere
                                 (nth (iterate #(lay % 0 60) (tile/make-grid 60 60)) 200)))
        pairs (map (fn [a b] [(sight/same-near? (met a) (met b) light 6)
                              (java.util.Arrays/equals (sight/walls (met a) light 6) (sight/walls (met b) light 6))])
                   grids (rest grids))
        kinds (frequencies pairs)]
    (is (nil? (kinds [true false])) "it never says so when there is one")
    (is (< 20 (kinds [true true] 0)) "and says so often enough to be of use")
    (is (< 20 (kinds [false false] 0)) "of changes that do matter")))

(deftest light-ends-where-the-rock-is-seen-to
  (let [[on grid] (hills [14 10] [15 10] [15 11] [5 4])
        light     [10.5 10.5]
        row       (sight/walls on light 9)
        ways      (for [i (range 0 360 3)] [(Math/cos (Math/toRadians i)) (Math/sin (Math/toRadians i))])
        found     (for [[dx dy :as way] ways
                        :let [{:keys [wall thick]} (sight/toward row 9 dx dy)]
                        :when (< (double wall) 9.0)]
                    {:way way :in wall :out (+ (double wall) (double thick))})
        rock-at?  (fn [[dx dy] d] (painted? grid (+ 10.5 (* (double d) (double dx))) (+ 10.5 (* (double d) (double dy)))))]
    (is (< 8 (count found)))
    (is (every? (fn [{:keys [way in]}] (not (rock-at? way (- (double in) 0.06)))) found) "open ground right before it")
    (is (every? (fn [{:keys [way in]}] (rock-at? way (+ (double in) 0.06))) found) "and rock right behind")
    (is (every? (fn [{:keys [way out]}] (rock-at? way (- (double out) 0.03))) found)
        "the shadow starts while there is still rock: no lit strip between the two")
    (testing "the corner of a cell is no rock, and light passes there"
      (is (= sight/nothing (:wall (sight/toward row 9 3.55 -0.49)))))))

(deftest a-wall-against-a-mountain-fills-its-cell
  (let [[on]  (hills [14 9] [15 9] [16 9])
        ^booleans stops (:stops on)
        ^objects edges  (:edges on)
        c     (+ 14 (* 20 10))]
    (is (some? (aget edges c)) "the edge of the rock may lean into it")
    (aset stops c true)
    (aset edges c nil)
    (is (near? 3.5 (:wall (sight/toward (sight/walls on [10.5 10.5] 9) 9 1 0))))))

(deftest lights-at-the-edge-of-the-map
  (testing "whatever is cut off there, every ray comes to an end"
    (is (every? #(= (* 4 sight/rays) (alength ^bytes %))
                (for [seed (range 12)
                      :let [rnd   (java.util.Random. seed)
                            cells (for [x (range 20) y (range 20)
                                        :when (and (or (< x 3) (< 16 x) (< y 3) (< 16 y)) (< (.nextDouble rnd) 0.5))]
                                    [x y])
                            [on]  (apply hills cells)]
                      at   [[1.5 1.5] [18.5 1.3] [0.2 10.5] [19.9 19.9] [10.5 18.7]]]
                  (sight/walls on at 9))))))
