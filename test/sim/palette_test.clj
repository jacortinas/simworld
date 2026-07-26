(ns sim.palette-test
  "Tests for the forge's master palette. Two things are worth pinning: that the
   ramps still MATCH the already-shipped hand art they were seeded from (the whole
   claim that forged art blends in by construction), and that every ramp is a real
   three-step ramp rather than one color typed three times."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.palette :as pal]))

(defn- luma [[r g b]] (+ (* 0.30 r) (* 0.59 g) (* 0.11 b)))

(deftest ramps-are-monotonic-three-step-ramps
  (doseq [[k [s b l]] pal/ramps]
    (testing (str k)
      (is (= 3 (count (pal/ramp k))))
      (is (every? #(and (= 3 (count %)) (every? nat-int? %)) [s b l]))
      (is (< (luma s) (luma b) (luma l)) "shadow < body < light in luminance"))))

(deftest ramps-match-the-shipped-hand-art
  (testing "foliage is the tuft decal's blade ramp"
    (is (= [42 78 36] (pal/shadow :foliage)))
    (is (= [78 132 56] (pal/body :foliage)))
    (is (= [128 182 74] (pal/light :foliage))))
  (testing "wood-built is the door's wood, and the wood outline is its frame"
    (is (= [150 98 52] (pal/body :wood-built)))
    (is (= [58 36 18] (pal/outline :wood))))
  (testing "stone is the pebble decal's ramp, blooms keep their petal bodies"
    (is (= [152 152 158] (pal/body :stone)))
    (is (= [242 242 232] (pal/body :bloom-white)))
    (is (= [246 214 96] (pal/body :bloom-yellow)))
    (is (= [228 130 178] (pal/body :bloom-pink)))))

(deftest outlines-are-dark-but-never-pure-black
  (doseq [[family c] pal/outlines]
    (testing (str family)
      (is (< (luma c) 90) "an outline is a very dark tint")
      (is (not= [0 0 0] c) "pure black punches a hole in a lit scene"))))

(deftest unknown-ramps-and-families-fail-loudly
  (is (thrown? clojure.lang.ExceptionInfo (pal/ramp :no-such-ramp))
      "an authoring typo should throw, not silently paint a hole")
  (is (thrown? clojure.lang.ExceptionInfo (pal/outline :no-such-family))))

(deftest ramp-chars-and-palette-of-assemble-a-sprite-palette
  (is (= {\d [42 78 36] \g [78 132 56] \l [128 182 74]}
         (pal/ramp-chars "dgl" :foliage)))
  (let [p (pal/palette-of {"dgL" :foliage "qpP" :bloom-pink} \# :bloom)]
    (is (= 7 (count p)))
    (is (= [228 130 178] (p \p)))
    (is (= (pal/outline :bloom) (p \#))))
  (testing "a ramp swap is the same call against another ramp key"
    (is (= (set (keys (pal/palette-of {"qpP" :bloom-pink})))
           (set (keys (pal/palette-of {"qpP" :bloom-white})))))))
