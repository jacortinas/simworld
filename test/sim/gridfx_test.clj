(ns sim.gridfx-test
  "Tests for the pure pixel-art grid transforms. Every case is a grid small enough
   to verify by eye in the assertion itself, which is the point of the transforms
   being string math: the craft they encode (mirroring, silhouette outlines, one
   light direction) becomes checkable instead of a per-sprite judgement call."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.gridfx :as gx]))

(deftest blanks-are-space-dot-and-off-grid
  (is (gx/blank? \space))
  (is (gx/blank? \.))
  (is (gx/blank? nil) "off the edge reads as empty, so neighbor tests need no bounds check")
  (is (gx/filled? \X))
  (is (not (gx/filled? \.))))

(deftest cells-and-rows-round-trip
  (let [g ["ab" "cd"]]
    (is (= [[\a \b] [\c \d]] (gx/cells g)))
    (is (= g (gx/rows (gx/cells g))))))

(deftest paint-clips-instead-of-throwing
  (let [cs (gx/blank-cells 2 2)]
    (is (= ["X " "  "] (gx/rows (gx/paint cs 0 0 \X))))
    (is (= (gx/rows cs) (gx/rows (gx/paint cs 5 5 \X))) "off-canvas writes are dropped")
    (is (= (gx/rows cs) (gx/rows (gx/paint cs -1 0 \X))))))

(deftest mirror-x-reflects-and-can-overlap-the-seam
  (testing "plain mirror doubles the width"
    (is (= ["abba" "cddc"] (gx/mirror-x ["ab" "cd"]))))
  (testing "overlapping the seam gives an odd width with a single center column"
    (is (= ["aba"] (gx/mirror-x ["ab"] true)))
    (is (= 5 (count (first (gx/mirror-x ["abc"] true)))))))

(deftest outline-stamps-only-transparent-orthogonal-neighbors
  (is (= [".#." "#X#" ".#."] (gx/outline ["..." ".X." "..."] \#))
      "a lone pixel gets a plus-shaped ring, corners untouched")
  (testing "diagonals? seals the corners too"
    (is (= ["###" "#X#" "###"] (gx/outline ["..." ".X." "..."] \# true))))
  (testing "filled cells are never overwritten"
    (is (= ["XX"] (gx/outline ["XX"] \#))))
  (testing "the outline clips at the border unless the grid is padded"
    (is (= ["X#" "#."] (gx/outline ["X." ".."] \#))
        "a corner pixel loses the two edges that fall off the grid")
    (is (= [" #  " "#X# " " #  "] (-> ["X."] (gx/pad 1) (gx/outline \#)))
        "padding first gives the same pixel a full ring")))

(deftest pad-grows-every-side
  (let [p (gx/pad ["X"] 2)]
    (is (= 5 (count p)))
    (is (every? #(= 5 (count %)) p))
    (is (= \X (nth (nth p 2) 2)))))

(deftest drop-shade-lights-up-left-and-shadows-down-right
  (let [g ["...." ".XXX" ".XXX" ".XXX"]
        s (gx/drop-shade g {\X [\d \l]})]
    (testing "the top and left edges catch the light"
      (is (= ".lll" (nth s 1)))
      (is (= \l (nth (nth s 2) 1))))
    (testing "the bottom and right edges turn away"
      (is (= \d (nth (nth s 2) 3)))
      (is (= "ldd" (subs (nth s 3) 1))))
    (testing "an interior cell keeps the body char"
      (is (= \X (nth (nth (gx/drop-shade ["....." ".XXX." ".XXX." ".XXX." "....."]
                                         {\X [\d \l]})
                          2) 2))))))

(deftest drop-shade-prefers-light-when-both-apply
  (is (= ["l"] (gx/drop-shade ["X"] {\X [\d \l]}))
      "a 1px sliver reads as lit, not as a shadow smear"))

(deftest recolor-substitutes-and-leaves-the-rest
  (is (= ["zb."] (gx/recolor ["ab."] {\a \z})))
  (is (= ["ab."] (gx/recolor ["ab."] {}))))
