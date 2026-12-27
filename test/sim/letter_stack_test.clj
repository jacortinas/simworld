(ns sim.letter-stack-test
  "Pure geometry of the letter stack and dialog: pill stacking (newest at the
   bottom, growing upward), the shared hit-test, and the dialog's centered
   rect + button row. GL draw and the atom-touching click handlers stay
   untested, as everywhere."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.alert-stack   :as alert-stack]
   [sim.ui.letter-dialog :as dialog]
   [sim.ui.letter-stack  :as stack]
   [sim.ui.old-panel         :as panel]))

;; --- stack geometry --------------------------------------------------------

(deftest newest-letter-sits-on-the-baseline
  (let [rects (stack/stack-rects 800 600 3 0)
        ys    (mapv (fn [{:keys [rect]}] (double (nth rect 1))) rects)]
    (is (= 3 (count rects)))
    (is (= (* 600 stack/baseline-frac) (nth ys 2))
        "highest index (newest) rests on the baseline")
    (is (apply > ys) "older letters (lower index) sit higher up")))

(deftest stack-hit-uses-the-shared-hit-test
  (let [rects (stack/stack-rects 800 600 2 0)
        [x y w h] (:rect (first rects))
        sy    (+ (- 600 (+ (double y) (double h))) (/ (double h) 2.0))]
    (is (= 0 (panel/hit-index rects 600 (+ (double x) (/ (double w) 2.0)) sy)))
    (is (nil? (panel/hit-index rects 600 5 5)))))

(deftest letters-that-would-run-into-the-alerts-fold-into-one-pill
  (let [alert-floor (fn [vh n] (double (nth (:rect (last (alert-stack/stack-rects 800 vh n))) 1)))]
    (doseq [vh [600 900 1400], alerts [1 3 5], n [1 4 12 200]]
      (let [rects  (stack/stack-rects 800 vh n alerts)
            [x y w h] (:rect (first rects))
            folded (:folded (first rects) 0)]
        (is (<= (+ (double y) (double h)) (alert-floor vh alerts)) "clear of the lowest alert")
        (is (= n (+ (dec (count rects)) (max 1 folded))) "every letter is shown or counted")
        (is (= (range (max 0 (dec folded)) n) (map :index rects)) "the newest stay in sight")
        (is (not-any? :folded (rest rects)))
        (is (not= 1 folded) "a pill never stands for one letter alone")))
    (is (nil? (:folded (first (stack/stack-rects 800 1400 12 1)))) "a tall window shows them all")))

(deftest the-folded-pill-opens-what-will-not-wait
  (let [ls   [{:id 0} {:id 1 :expires 900} {:id 2} {:id 3}]
        opens (fn [ls pill] (:id (stack/opens ls pill)))]
    (is (= 1 (opens ls {:index 2 :folded 3})))
    (is (= 2 (opens (update ls 1 dissoc :expires) {:index 2 :folded 3})) "else the newest in it")
    (is (= 3 (opens ls {:index 3})))
    (is (= 0 (opens (assoc-in ls [3 :expires] 900) {:index 0 :folded 1})) "one in sight has its own pill")))

;; --- dialog geometry -------------------------------------------------------

(deftest dialog-centers-on-the-viewport
  (let [[x y w h] (dialog/dialog-rect 800 600)]
    (is (= 400 (+ x (quot w 2))) "horizontal center")
    (is (= 300 (+ y (quot h 2))) "vertical center")))

(deftest button-row-is-right-aligned-and-conditional
  (let [rect (dialog/dialog-rect 800 600)
        with (dialog/button-rects rect (dialog/verbs {} true))
        sans (dialog/button-rects rect (dialog/verbs {} false))]
    (is (= #{:close :dismiss :jump} (set (keys with))))
    (is (= #{:close :dismiss} (set (keys sans)))
        "no Jump button when the letter has no placed target")
    (let [cx (first (:close with)) dx (first (:dismiss with)) jx (first (:jump with))]
      (is (> (long cx) (long dx) (long jx)) "close rightmost, jump leftmost"))
    (is (= [:close :reject :accept] (dialog/verbs {:joiner {:name "Mira"}} false))
        "a question is answered, not dismissed")
    (let [[x] rect
          all (dialog/button-rects rect (dialog/verbs {:joiner {:name "Mira"}} true))]
      (is (= #{:close :reject :accept :jump} (set (keys all))) "with a look at them, if they are on the map")
      (is (every? (fn [[_ [bx]]] (>= (long bx) (long x))) all) "and room for all four"))
    (testing "buttons stay inside the dialog"
      (let [[x _ w _] rect]
        (doseq [[_ [bx _ bw _]] with]
          (is (>= (long bx) (long x)))
          (is (<= (+ (long bx) (long bw)) (+ (long x) (long w)))))))))

(deftest hit-button-finds-the-right-verb
  (let [rect (dialog/dialog-rect 800 600)
        btns (dialog/button-rects rect [:close :dismiss :jump])
        [bx by bw bh] (:dismiss btns)]
    (is (= :dismiss (dialog/hit-button btns
                                       (+ (double bx) (/ (double bw) 2.0))
                                       (+ (double by) (/ (double bh) 2.0)))))
    (is (nil? (dialog/hit-button btns 1.0 1.0)))))
