(ns sim.ui.layout-test
  "The anchor convention is pure geometry; these pin each corner so future
   widgets can trust where :top-right etc. land."
  (:require
   [clojure.test  :refer [deftest is testing]]
   [sim.ui.layout :as layout]))

;; A 800x600 viewport, a 100x20 box, pad = 8. Expected bottom-left [x y] per
;; corner (UI-cam, Y-up):
;;   left   x = 8                    right  x = 800-8-100 = 692
;;   bottom y = 8                    top    y = 600-8-20  = 572
(deftest anchor-pins-each-corner
  (let [vw 800 vh 600 w 100 h 20]
    (testing "the four corners inset by pad, in UI-cam Y-up coords"
      (is (= [8.0   572.0] (layout/anchor :top-left     vw vh w h)))
      (is (= [692.0 572.0] (layout/anchor :top-right    vw vh w h)))
      (is (= [8.0   8.0]   (layout/anchor :bottom-left  vw vh w h)))
      (is (= [692.0 8.0]   (layout/anchor :bottom-right vw vh w h))))))

(deftest anchor-tracks-viewport-size
  (testing "right/top edges follow the viewport so resize stays pinned"
    ;; widen + shorten: right edge moves with vw, top edge with vh
    (is (= [892.0 372.0] (layout/anchor :top-right 1000 400 100 20)))))

;; --- column stacking -------------------------------------------------------
;; The bottom-right column is [time 22][environment 70][inspect :grow] over a
;; base of (hud-bar-h 30 - pad 8) = 22, with gap 4 between occupants:
;;   time        offset 22
;;   environment offset 22 + 22 + 4 = 48
;;   inspect     offset 48 + 70 + 4 = 122

(deftest column-offset-stacks-occupants-outermost-first
  (testing "the first occupant of a column sits at the corner (plus any base)"
    (is (= 0  (layout/column-offset :top-right :overlays)))
    (is (= 0  (layout/column-offset :bottom-left :build)))
    (is (= 22 (layout/column-offset :bottom-right :time))
        "the bottom-right column starts above the HUD bar"))
  (testing "each later occupant clears everything outside it, plus a gap"
    (is (= 26  (layout/column-offset :bottom-left :detail)))     ; 22 + gap 4
    (is (= 48  (layout/column-offset :bottom-right :environment)))
    (is (= 122 (layout/column-offset :bottom-right :inspect)))))

(deftest column-offset-degrades-for-unknown-ids
  (testing "an unregistered widget renders AT the corner rather than off-screen"
    (is (= 0  (layout/column-offset :top-left :nope)))
    (is (= 22 (layout/column-offset :bottom-right :nope)) "still clears the HUD bar")
    (is (= 0  (layout/column-offset :nowhere :anything)))))

(deftest grow-entries-are-terminal
  (testing ":grow contributes nothing to occupants after it"
    ;; :alerts is :grow in the top-right column; anything after it would share
    ;; the offset of the entry right before it plus its gap.
    (is (= 194 (layout/column-offset :top-right :alerts))
        "22 + gap (overlays) + 164 + gap (minimap)")))

(deftest slot-pushes-inward-from-the-corner
  (let [vw 800 vh 600 w 100 h 20]
    (testing "a bottom-right slot is the anchor pushed UP by its column offset"
      ;; anchor bottom-right = [692 8]; time offset 22 -> y 30 (the bar's top)
      (is (= [692.0 30.0]  (layout/slot :bottom-right :time vw vh w h)))
      (is (= [692.0 56.0]  (layout/slot :bottom-right :environment vw vh w h)))
      (is (= [692.0 130.0] (layout/slot :bottom-right :inspect vw vh w h))))
    (testing "a top-right slot is the anchor pushed DOWN"
      ;; anchor top-right = [692 572]; overlays outermost, then the minimap,
      ;; then alerts (22+4 + 164+4 = 194 in)
      (is (= [692.0 572.0] (layout/slot :top-right :overlays vw vh w h)))
      (is (= [692.0 378.0] (layout/slot :top-right :alerts vw vh w h))))
    (testing "the x coordinate is the plain anchor: a column never moves sideways"
      (is (= 692.0 (first (layout/slot :bottom-right :inspect vw vh w h))))
      (is (= 8.0   (first (layout/slot :bottom-left :detail vw vh w h)))))))

;; --- reserved corners on the top edge --------------------------------------

(deftest center-x-centers-until-it-would-hit-a-corner-cluster
  (testing "a narrow row on a wide viewport is exactly centered"
    (is (= 700 (layout/center-x 1600 200))))
  (testing "at 800 the corners bite: the row is nudged left of true center"
    (is (= 174 (layout/center-x 800 248)) "clamped to the band's right edge")
    (is (>= (layout/center-x 800 248) 80) "and never onto the left cluster"))
  (testing "a row wider than the band still starts at the band, never off-screen"
    (is (= 140 (layout/center-x 800 600)))))

(deftest top-band-width-is-the-viewport-minus-both-corners
  (is (= 282 (layout/top-band-width 800)))
  (is (= 1082 (layout/top-band-width 1600)))
  (is (pos? (layout/top-band-width 100)) "never zero or negative on a tiny window"))
