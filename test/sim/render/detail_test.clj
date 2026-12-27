(ns sim.render.detail-test
  "Which level of detail holds at which size of a tile (sim.render.detail), and that the pages of
   people have room enough round each picture."
  (:require
   [clojure.test       :refer [deftest is testing]]
   [sim.render.detail  :as detail]
   [sim.render.people  :as people]
   [sim.render.rock    :as rock]))

(defn- walk
  "What `k` was at each of the sizes `pxs`, one after the other."
  [k pxs]
  (map k (rest (reductions (fn [was px] (detail/levels px was)) nil pxs))))

(deftest a-tile-is-measured-in-real-pixels
  (is (== 128.0 (detail/px-a-tile 0.25 1.0)))
  (is (== 256.0 (detail/px-a-tile 0.25 2.0)) "a high-density screen shows twice as many")
  (is (== 40.0 (detail/px-a-tile 0.8 1.0))))

(deftest a-level-holds-a-little-longer-on-the-way-out
  (is (= [0 0 1 1 0] (map #(detail/step [10] %1 %2) [9.9 5 10 9 8.5] [nil 0 0 1 1])))
  (is (= 2 (detail/step [10 20] 50 0)) "a jump goes all the way")
  (is (= 0 (detail/step [10 20] 1 2))))

(deftest a-notch-of-the-wheel-to-and-fro-never-flickers
  (doseq [k     (remove #{:px :edges :afar} (keys (detail/levels 40.0 nil)))
          start (range 3.0 260.0 0.37)
          :let  [pxs  (take 12 (cycle [start (* start 1.1) (* start 1.1 0.9)]))
                 seen (drop 3 (walk k pxs))]]
    (is (apply = seen) (str k " at " start))))

(deftest soft-edges-fade-and-are-gone-before-the-pictures-of-blocks-come
  (let [out (map #(* 40.0 (Math/pow 0.97 %)) (range 80))
        was (rest (reductions (fn [was px] (detail/levels px was)) nil out))]
    (is (= 1.0 (:edges (first was))))
    (is (not-any? #(and (:far? %) (pos? (:edges %))) was))
    (is (some :far? was))
    (is (every? #(< -0.2 % 0.2) (map - (map :edges was) (map :edges (rest was)))) "never at one blow")))

(deftest what-nobody-has-seen-is-black-close-up-and-pale-from-afar
  (let [color (fn [px] (rock/unseen-rgb (:afar (detail/levels px nil))))
        out   (map #(* 128.0 (Math/pow 0.9 %)) (range 40))]
    (is (= (map double rock/fog-rgb) (color 128.0) (color 50.0)) "so that a cave is dark")
    (is (= (rock/unseen-rgb 1.0) (color 12.0) (color 4.0)))
    (is (every? #(<= 0.0 % 10.0) (map (fn [a b] (- (first (color b)) (first (color a)))) out (rest out)))
        "bit by bit")
    (is (< (apply max (rock/unseen-rgb 1.0)) 100) "and always darker than rock one can see")))

(deftest people-are-drawn-with-enough-pixels
  (doseq [px (range 3.0 129.0)
          :let [{:keys [scale]} (nth detail/people (:people (detail/levels px nil)))]]
    (is (<= (* 1.2 px) (* 1.03 128 (double scale))) (str px " px a tile"))))

(deftest pictures-of-people-never-touch-when-they-are-halved
  (let [whole (bit-shift-left 1 (long @#'people/halvings))]
    (doseq [{:keys [w h slot-w slot-h]} (#'people/empty-shelves)
            [size slot] [[w slot-w] [h slot-h]]
            :let [border (long @#'people/border)]]
      (is (zero? (rem (long slot) whole)))
      (is (zero? (rem border whole)) "a picture begins with a whole pixel of every halving")
      ;; half a pixel of the last halving beyond the picture is what smoothing reads
      (is (<= (* whole (long (Math/ceil (/ (+ border (long size) (/ whole 2.0)) whole)))) (long slot))))))
