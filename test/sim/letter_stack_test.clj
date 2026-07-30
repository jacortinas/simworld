(ns sim.letter-stack-test
  "Pure geometry of the letter stack and dialog: pill stacking (newest at the
   bottom, growing upward), the shared hit-test, and the dialog's centered
   rect + button row. GL draw and the atom-touching click handlers stay
   untested, as everywhere."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.letter-dialog :as dialog]
   [sim.ui.letter-stack  :as stack]
   [sim.ui.panel         :as panel]))

;; --- stack geometry --------------------------------------------------------

(deftest newest-letter-sits-on-the-baseline
  (let [rects (stack/stack-rects 800 600 3)
        ys    (mapv (fn [{:keys [rect]}] (double (nth rect 1))) rects)]
    (is (= 3 (count rects)))
    (is (= (* 600 stack/baseline-frac) (nth ys 2))
        "highest index (newest) rests on the baseline")
    (is (apply > ys) "older letters (lower index) sit higher up")))

(deftest stack-hit-uses-the-shared-hit-test
  (let [rects (stack/stack-rects 800 600 2)
        [x y w h] (:rect (first rects))
        sy    (+ (- 600 (+ (double y) (double h))) (/ (double h) 2.0))]
    (is (= 0 (panel/hit-index rects 600 (+ (double x) (/ (double w) 2.0)) sy)))
    (is (nil? (panel/hit-index rects 600 5 5)))))

;; --- dialog geometry -------------------------------------------------------

(deftest dialog-centers-on-the-viewport
  (let [[x y w h] (dialog/dialog-rect 800 600)]
    (is (= 400 (+ x (quot w 2))) "horizontal center")
    (is (= 300 (+ y (quot h 2))) "vertical center")))

(deftest button-row-is-right-aligned-and-conditional
  (let [rect (dialog/dialog-rect 800 600)
        with (dialog/button-rects rect true)
        sans (dialog/button-rects rect false)]
    (is (= #{:close :dismiss :jump} (set (keys with))))
    (is (= #{:close :dismiss} (set (keys sans)))
        "no Jump button when the letter has no placed target")
    (let [cx (first (:close with)) dx (first (:dismiss with)) jx (first (:jump with))]
      (is (> (long cx) (long dx) (long jx)) "close rightmost, jump leftmost"))
    (testing "buttons stay inside the dialog"
      (let [[x _ w _] rect]
        (doseq [[_ [bx _ bw _]] with]
          (is (>= (long bx) (long x)))
          (is (<= (+ (long bx) (long bw)) (+ (long x) (long w)))))))))

(deftest hit-button-finds-the-right-verb
  (let [rect (dialog/dialog-rect 800 600)
        btns (dialog/button-rects rect true)
        [bx by bw bh] (:dismiss btns)]
    (is (= :dismiss (dialog/hit-button btns
                                       (+ (double bx) (/ (double bw) 2.0))
                                       (+ (double by) (/ (double bh) 2.0)))))
    (is (nil? (dialog/hit-button btns 1.0 1.0)))))
