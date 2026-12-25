(ns sim.render.sight-test
  "How far a light gets, as the shader is told."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.sight :as sight]))

(defn- room
  "Flags for a map 20 wide, with walls at `cells`."
  [& cells]
  (let [a (boolean-array 400)]
    (doseq [[x y] cells] (aset a (+ (long x) (* 20 (long y))) true))
    a))

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 0.08))

(deftest a-ray-ends-at-the-wall-and-says-how-thick-it-is
  (let [row (sight/walls (room [14 10] [10 6] [10 5] [10 4]) 20 [10.5 10.5] 8)
        at  (fn [dx dy] (sight/toward row 8 dx dy))]
    (is (near? 3.5 (:wall (at 1 0))))
    (is (near? 1.0 (:thick (at 1 0))))
    (is (:side? (at 1 0)) "through its left side")
    (is (near? 3.5 (:wall (at 0 -1))))
    (is (near? 3.0 (:thick (at 0 -1))) "three walls one behind the other")
    (is (not (:side? (at 0 -1))))
    (is (= sight/nothing (:wall (at -1 0))) "nothing on that side")))

(deftest a-torch-in-a-doorway-shines-on-both-sides
  (let [row (sight/walls (room [10 9] [10 10] [10 11]) 20 [10.5 10.5] 8)]
    (is (= sight/nothing (:wall (sight/toward row 8 1 0))))
    (is (= sight/nothing (:wall (sight/toward row 8 -1 0))))
    (is (near? 0.5 (:wall (sight/toward row 8 0 1))) "and on the walls beside it")))

(deftest a-body-stands-in-the-way-as-broad-as-it-is
  (let [bare (sight/walls (room) 20 [10.5 10.5] 8)
        row  (sight/with-bodies bare [10.5 10.5] 8 [[13.5 10.5 0.25] [15.5 10.5 0.25] [10.6 10.6 0.25]])
        body (fn [dx dy] (:body (sight/toward row 8 dx dy)))]
    (is (near? 3.0 (body 1 0)) "the first of two in a line")
    (is (near? 3.0 (body 3 0.2)))
    (is (nil? (body 3 0.4)) "past the shoulder")
    (is (nil? (body -1 -1)) "and one who stands in the fire is no wall round it")
    (is (nil? (:body (sight/toward bare 8 1 0))) "the row without them stays as it was")
    (testing "also across the direction where the count begins"
      (is (near? 3.0 (body 3 -0.2))))))
