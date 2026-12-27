(ns sim.render.quads-test
  "The corners of a batch get the place of the texture they are from."
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.string :as str]
   [sim.render.quads :as quads]))

(defn- corners
  "`n` pictures of four corners of five numbers each, all different."
  [n]
  (float-array (range (* 20 (long n)))))

(deftest every-corner-knows-its-texture
  (let [from (corners 3) to (float-array 72)
        n    (quads/with-places from 60 to [(int-array [0 20 40 0]) (int-array [0 2 0 0]) 3])
        rows (partition 6 to)]
    (is (= 72 n))
    (is (= (map float (range 60)) (mapcat butlast rows)) "nothing else changes, nor the order")
    (is (= (map float (concat (repeat 4 0) (repeat 4 2) (repeat 4 0))) (map last rows))))
  (testing "a texture that was named but not drawn with is passed over"
    (let [to (float-array 24)]
      (is (= 24 (quads/with-places (corners 1) 20 to [(int-array [0 0]) (int-array [0 1]) 2])))
      (is (= [1.0 1.0 1.0 1.0] (map last (partition 6 to))))))
  (testing "what is left over from the batch before is not sent"
    (is (= 24 (quads/with-places (corners 5) 20 (float-array 24) [(int-array [0]) (int-array [0]) 1])))))

(deftest the-shader-asks-every-place
  (doseq [i (range 1 8)]
    (is (str/includes? quads/paint (str "uniform sampler2D u_place" i ";")))
    (is (str/includes? quads/paint (str "return texture2D(u_place" i ",")))))
