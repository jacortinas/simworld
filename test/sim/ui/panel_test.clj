(ns sim.ui.panel-test
  "Pure geometry for the shared panel vocabulary: the inset/outset pair, the
   top-down row stack, the viewport clamp, and tooltip placement. The theme
   Colors and the draw!/button! chrome are the untested GL edge (constructing a
   Color needs no GL context, which is why this ns loads headlessly at all)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.ui.old-panel :as panel]))

(deftest content-rect-insets-by-border-and-padding
  (let [[x y w h] (panel/content-rect [100 200 260 120] false)
        in (+ panel/border-px panel/ipad)]
    (is (= (+ 100 in) x))
    (is (= (+ 200 in) y))
    (is (= (- 260 (* 2 in)) w))
    (is (= (- 120 (* 2 in)) h)))
  (testing "a title strip eats height off the TOP only"
    (let [[_ y _ h]  (panel/content-rect [100 200 260 120] false)
          [_ ty _ th] (panel/content-rect [100 200 260 120] true)]
      (is (= y ty) "the bottom edge does not move")
      (is (= (- h panel/title-h) th)))))

(deftest outer-rect-is-the-inverse-of-content-rect
  (testing "sizing a panel from content, then measuring it back, round-trips"
    (doseq [title? [false true]]
      (let [[w h] (panel/outer-rect [200 90] title?)
            [_ _ cw ch] (panel/content-rect [0 0 w h] title?)]
        (is (= 200 cw))
        (is (= 90 ch))))))

(deftest row-rects-stack-top-down
  (let [rects (panel/row-rects [10 20 100 90] 18 3)]
    (is (= 3 (count rects)))
    (testing "index 0 is the TOPMOST row (every consumer lists downward)"
      (is (= [10 92 100 18] (nth rects 0)))     ; top 110 - 18
      (is (= [10 74 100 18] (nth rects 1)))
      (is (= [10 56 100 18] (nth rects 2))))
    (testing "rows do not overlap and share the content x/width"
      (is (every? #(= 10 (first %)) rects))
      (is (every? #(= 100 (nth % 2)) rects))))
  (is (= [] (panel/row-rects [10 20 100 90] 18 0)) "no rows -> no rects"))

(deftest fits?-clamps-against-the-viewport
  (is (true?  (panel/fits? [0 0 800 600] 800 600)) "exactly filling counts as fitting")
  (is (true?  (panel/fits? [10 10 100 50] 800 600)))
  (is (false? (panel/fits? [750 10 100 50] 800 600)) "runs off the right edge")
  (is (false? (panel/fits? [10 580 100 50] 800 600)) "runs off the top")
  (is (false? (panel/fits? [-1 10 100 50] 800 600))  "starts off the left"))

(deftest tooltip-at-needs-both-a-hit-and-a-tooltip
  (let [rects [{:id :a :rect [0 0 50 20] :tooltip "Alpha"}
               {:id :b :rect [60 0 50 20]}]]                 ; no :tooltip
    (is (= :a (:id (panel/tooltip-at rects 25 10))) "hovered and captioned")
    (is (nil? (panel/tooltip-at rects 80 10))  "hovered but no caption -> nil")
    (is (nil? (panel/tooltip-at rects 500 500)) "not hovered -> nil")))

(deftest tooltip-rect-clamps-to-the-viewport
  (testing "normally the tooltip sits up-right of the cursor"
    (is (= [114 110 90 24] (panel/tooltip-rect 90 24 100 100 800 600))))
  (testing "near the right edge it flips to the cursor's left, staying on screen"
    (let [[x _ w _] (panel/tooltip-rect 90 24 780 100 800 600)]
      (is (<= (+ x w) 800))
      (is (< x 780) "flipped to the left of the cursor")))
  (testing "near the top edge it flips below the cursor"
    (let [[_ y _ h] (panel/tooltip-rect 90 24 100 595 800 600)]
      (is (<= (+ y h) 600))))
  (testing "the clamped result never starts off-screen"
    (let [[x y _ _] (panel/tooltip-rect 900 700 10 10 800 600)]
      (is (>= x 0))
      (is (>= y 0)))))

(deftest severity-color-degrades-for-an-unknown-severity
  (is (= panel/sev-critical (panel/severity-color :critical)))
  (is (= panel/sev-warn     (panel/severity-color :warn)))
  (is (= panel/sev-note     (panel/severity-color :note)))
  (is (= panel/sev-note     (panel/severity-color :made-up))
      "an unknown severity reads as the calmest, never throws"))

(deftest state-fill-covers-every-button-state
  (is (= panel/fill-active (panel/state-fill :active)))
  (is (= panel/fill-open   (panel/state-fill :open)))
  (is (= panel/fill-strong (panel/state-fill :strong)))
  (is (= panel/fill-sunken (panel/state-fill :disabled)))
  (is (= panel/fill-raised (panel/state-fill :idle)))
  (is (= panel/fill-raised (panel/state-fill nil)) "unknown -> neutral"))

(deftest bar-color-bands-are-one-rule-for-every-meter
  (is (= panel/bar-bad  (panel/bar-color 0.1)))
  (is (= panel/bar-warn (panel/bar-color 0.3)))
  (is (= panel/bar-ok   (panel/bar-color 0.9)))
  (is (= panel/bar-warn (panel/bar-color 0.25)) "boundary belongs to the band above")
  (is (= panel/bar-ok   (panel/bar-color 0.5))))
