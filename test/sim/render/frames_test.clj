(ns sim.render.frames-test
  "What the debug overlay says of the last frames."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.frames :as frames]))

(def ^:private ms 1000000)

(deftest late-frames-are-counted
  (let [gaps   [16 17 16 17 50 16 17 16 17 16]
        began  (mapv #(* ms (long %)) (reductions + 0 gaps))
        worked (mapv #(* ms (long %)) [5 5 5 5 40 5 5 5 5 5 5])
        {:keys [a-second work most-work late longest of]} (frames/summary began worked)]
    (is (= [1 10 50.0] [late of longest]) "one, however long the others are")
    (is (= [5.0 40.0] [work most-work]))
    (is (< 50 a-second 51))))

(deftest any-screen-has-its-own-usual
  (testing "144 a second: 7 ms is not late, 14 is"
    (is (= 1 (:late (frames/summary (mapv #(* ms (long %)) (reductions + 0 [7 7 7 14 7 7])) (repeat 7 ms)))))))

(deftest the-frame-being-drawn-is-not-one-of-them
  (testing "it has taken the place of the oldest, and would be the first and the last at once"
    (doseq [n [600 601 1234]]
      (is (= 599 (count (frames/whole n))))
      (is (not-any? #(= (rem n 600) (rem (long %) 600)) (frames/whole n)))))
  (is (= [0 1 2] (frames/whole 3))))

(deftest nothing-to-say-yet
  (is (nil? (frames/summary [] [])))
  (is (nil? (frames/summary [5] [1]))))
