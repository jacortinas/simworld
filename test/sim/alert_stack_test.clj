(ns sim.alert-stack-test
  "The alert stack's pure half: pill geometry, hit-testing, the critical
   pulse and the camera jump target. The GL draw and the atom-touching click!
   stay untested like every widget edge."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.alert-stack :as stack]))

;; --- geometry --------------------------------------------------------------

(deftest pills-stack-downward-from-the-alerts-slot
  (let [[a b] (stack/stack-rects 800 600 2)
        [_ ay _ _] (:rect a)
        [_ by _ _] (:rect b)]
    (is (= 0 (:index a)))
    (is (> (double ay) (double by)) "index 1 sits below index 0 (Y-up coords)")))

(deftest hit-index-flips-touch-coords
  (let [rects (stack/stack-rects 800 600 2)
        [x y w h] (:rect (first rects))
        ;; touch coords are Y-DOWN: the pill's screen top is vh - (y + h)
        sy (+ (- 600 (+ (double y) (double h))) (/ (double h) 2.0))]
    (is (= 0 (stack/hit-index rects 600 (+ (double x) (/ (double w) 2.0)) sy)))
    (is (nil? (stack/hit-index rects 600 5 5)) "far corner misses")))

;; --- critical pulse --------------------------------------------------------

(deftest pulse-breathes-within-bounds
  (testing "a 900ms sine bounded [0.44, 1.0], period-stable"
    (doseq [t [0 150 450 600 899 1234 98765]]
      (let [p (stack/pulse-factor t)]
        (is (<= 0.44 p 1.0) (str "t=" t))))
    (is (= (stack/pulse-factor 100) (stack/pulse-factor 1000))
        "one full period apart, same brightness")))

;; --- jump target -----------------------------------------------------------

(deftest jump-target-centers-the-pawns-tile
  (testing "tile [2 3] on a 10-high grid at 32px: center is (80, 208) after
            the render Y-flip ((10-3-1)*32 + 16)"
    (let [w {:grid {:width 10 :height 10}
             :entities {7 {:id 7 :kind :pawn :pos [2 3]}}}]
      (is (= [80.0 208.0] (stack/jump-target w 7 32)))
      (is (= [80.0 208.0] (stack/jump-target w [2 3] 32)) "a place, for what has nobody left to show"))))

(deftest jump-target-degrades-to-nil
  (let [w {:grid {:width 10 :height 10}
           :entities {7 {:id 7 :kind :pawn :pos nil}}}]
    (is (nil? (stack/jump-target w 7 32)) "pawn with no :pos (carried corpse edge)")
    (is (nil? (stack/jump-target w 99 32)) "pawn gone entirely")))
