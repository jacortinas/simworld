(ns sim.render.map-picture-test
  "Which part of a picture of the whole map goes to the graphics card when a few cells changed."
  (:require
   [clojure.test               :refer [deftest is]]
   [sim.render.layers.lighting :as lighting]
   [sim.render.terrain-cache   :as terrain-cache])
  (:import
   (java.util Random)))

(def ^:private rows-that-differ @#'lighting/rows-that-differ)

(deftest all-rows-that-differ-are-handed-over
  (let [rnd (Random. 2)]
    (dotimes [_ 200]
      (let [w     (inc (.nextInt rnd 9))
            old   (vec (repeatedly 3 #(byte-array (* w 12))))
            new   (mapv aclone old)
            cells (repeatedly (.nextInt rnd 4) #(vector (.nextInt rnd 3) (.nextInt rnd (* w 12))))]
        (doseq [[k i] cells] (aset ^bytes (nth new k) i (byte 7)))
        (is (= (when (seq cells) [(quot (apply min (map second cells)) w) (quot (apply max (map second cells)) w)])
               (rows-that-differ w old new)))))
    (is (nil? (let [same [(byte-array 9)]] (rows-that-differ 3 same same))))))

(deftest a-smaller-picture-is-made-anew-where-the-larger-one-changed
  (doseq [x0 (range 0 9) x1 (range (inc x0) 12)]
    (let [[a _ b _] (terrain-cache/halved [x0 0 x1 1])]
      (is (= (set (map #(quot % 2) (range x0 x1))) (set (range a b)))))))

(deftest only-small-patches-are-mended
  (is (terrain-cache/mendable? [[0 0 4 4] [9 9 40 40]] 32) "32 cells are 512 pixels at half their size")
  (is (not (terrain-cache/mendable? [[0 0 32 4]] 32)))
  (is (not (terrain-cache/mendable? (repeat 13 [0 0 4 4]) 32)))
  (is (not (terrain-cache/mendable? nil 32)) "all of the map"))
