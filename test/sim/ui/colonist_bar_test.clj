(ns sim.ui.colonist-bar-test
  "Pure core for the top-center colonist bar: initials, the centered/wrapping
   chip layout, and the Y-flipped hit-test. Tints, pips and selection are the GL
   / ui-state edge."
  (:require
   [clojure.test        :refer [deftest is testing]]
   [sim.entity          :as entity]
   [sim.ui-state        :as ui]
   [sim.ui.colonist-bar :as bar]
   [sim.world           :as world])
  (:import
   (com.badlogic.gdx Gdx Graphics)))

(deftest initials-handle-every-name-shape
  (is (= "JD" (bar/initials "Jane Doe")))
  (is (= "M"  (bar/initials "Mira")) "one word gives one letter")
  (is (= "P3" (bar/initials "pawn-3")) "the bare REPL spawn name splits on the hyphen")
  (is (= "JD" (bar/initials "Jane Q Doe")) "only the first two parts")
  (is (= "?"  (bar/initials "")) "an empty name still renders something")
  (is (= "?"  (bar/initials nil)) "and a missing one degrades, never throws"))

(defn- rects [n] (bar/chip-rects 800 600 (range 1 (inc n))))

(defn- overlapping?
  "Do any two rects intersect? The property the bar must never violate."
  [rs]
  (let [box (fn [{:keys [rect]}]
              (let [[x y w h] rect] [x y (+ x w) (+ y h)]))]
    (boolean
     (some (fn [[a b]]
             (let [[ax0 ay0 ax1 ay1] (box a) [bx0 by0 bx1 by1] (box b)]
               (and (< ax0 bx1) (< bx0 ax1) (< ay0 by1) (< by0 ay1))))
           (for [a rs b rs :when (< (:pawn-id a) (:pawn-id b))] [a b])))))

(deftest chips-sit-on-the-top-edge-inside-the-reserved-band
  ;; n caps at 5: the 340px band fits five 58px chips per row at 800 wide
  (doseq [n [1 3 5]]
    (let [rs (rects n)]
      (is (= n (count rs)) "one chip per colonist")
      (is (= (range 1 (inc n)) (map :pawn-id rs)) "id order is preserved")
      (testing (str n " chips: pinned to the top, one row, no overlaps")
        (is (every? #(= (- 600 8 bar/chip-h) (second (:rect %))) rs))
        (is (not (overlapping? rs))))
      (testing (str n " chips: clear of the corner clusters")
        (is (>= (long (first (:rect (first rs)))) 140) "clear of the resource readout")
        (let [[x _ w _] (:rect (last rs))]
          (is (<= (+ (long x) (long w)) (- 800 320)) "clear of the overlay toggles"))))))

(deftest a-wide-viewport-centers-the-row-exactly
  (testing "the clamp only bites when the row would reach a corner cluster"
    (let [rs   (bar/chip-rects 1600 900 [1 2 3])
          left (long (first (:rect (first rs))))
          [x _ w _] (:rect (last rs))]
      (is (<= (Math/abs (- left (- 1600 (+ (long x) (long w))))) 1)
          "with room to spare, left margin equals right margin"))))

(deftest the-bar-wraps-instead-of-running-off-the-edge
  ;; 800 wide, the top band is 800 - 140 - 320 = 340, chips 58 + gap 4 -> 5 per row
  (let [rs (rects 27)
        ys (distinct (map #(second (:rect %)) rs))]
    (is (= 27 (count rs)))
    (is (= 6 (count ys)) "five per row: 5+5+5+5+5+2 across six rows")
    (is (apply > ys) "later rows hang BELOW the first")
    (is (not (overlapping? rs)) "wrapping never overlaps")
    (testing "the short final row is laid out independently of the full ones"
      (let [last-row (filter #(= (last ys) (second (:rect %))) rs)]
        (is (= 2 (count last-row)))
        (is (not= (first (:rect (first rs))) (first (:rect (first last-row))))
            "a 2-chip row starts further right than a 5-chip one")))
    (testing "every chip stays inside the band, never off the viewport"
      (is (every? (fn [{[x _ w _] :rect}] (and (>= x 140) (<= (+ x w) 480))) rs)))))

(deftest a-narrow-viewport-still-lays-out-one-chip-per-row
  (let [rs (bar/chip-rects 40 600 [1 2])]
    (is (= 2 (count rs)))
    (is (not= (second (:rect (first rs))) (second (:rect (second rs))))
        "too narrow for two across, so they stack")))

(deftest hit-id-flips-y-and-finds-the-chip
  (let [rs (rects 3)
        {:keys [pawn-id rect]} (second rs)
        [x y w h] rect
        sx (+ x (/ w 2))
        sy (- 600 (+ y (/ h 2)))]          ; flip to Y-down screen coords
    (is (= pawn-id (bar/hit-id rs 600 sx sy)))
    (is (nil? (bar/hit-id rs 600 sx 400)) "below the bar hits nothing")
    (is (nil? (bar/hit-id rs 600 5 sy))   "left of the first chip hits nothing")))

(deftest double-click-needs-the-same-chip-soon-enough
  (let [prev {:id 7 :ms 1000}]
    (is (bar/double-click? prev 7 1200))
    (is (not (bar/double-click? nil 7 1200)) "first click ever")
    (is (not (bar/double-click? prev 8 1200)) "two different colonists")
    (is (not (bar/double-click? prev 7 1500)) "too slow: two single clicks")
    (is (not (bar/double-click? prev 7 900)) "the system clock was set back")))

(deftest a-double-click-goes-to-the-colonist-at-the-standard-zoom
  (let [[w {:keys [id]}] (entity/spawn (world/initial-world {:width 20 :height 20})
                                       (entity/make-pawn "Mira" [5 4]))
        [x y cw ch]      (:rect (first (bar/chip-rects 800 600 [id])))
        click            #(bar/click! (+ x (/ cw 2)) (- 600 (+ y (/ ch 2))) 32)
        before           [Gdx/graphics @world/world @ui/ui-state]
        far-out          {:x 0.0 :y 0.0 :zoom 6.0}]
    (try
      (set! Gdx/graphics (reify Graphics (getWidth [_] 800) (getHeight [_] 600)))
      (reset! world/world w)
      (reset! ui/ui-state {:camera far-out :selected nil})
      (reset! @#'bar/last-click nil)
      (is (true? (click)))
      (is (= [id far-out] [(ui/selected) (ui/camera)]) "one click only selects")
      (is (true? (click)))
      (is (= {:x (* 32 5.5) :y (* 32 15.5) :zoom ui/standard-zoom} (ui/camera)))
      (finally
        (set! Gdx/graphics (before 0))
        (reset! world/world (before 1))
        (reset! ui/ui-state (before 2))
        (reset! @#'bar/last-click nil)))))

(deftest a-huge-colony-ends-in-a-more-chip
  (let [cap (bar/capacity 1920 1080)]
    (testing "everyone shows while they fit"
      (is (= (range cap) (bar/visible-ids (range cap) cap))))
    (testing "past that, the last slot becomes the +N chip and the bar stays put"
      (let [ids (bar/visible-ids (range 5000) cap)
            rs  (bar/chip-rects 1920 1080 ids)]
        (is (= cap (count ids)))
        (is (= ::bar/more (peek ids)))
        (is (every? (fn [{[_ y _ _] :rect}] (>= (long y) 720)) rs)
            "never lower than the top third")))
    (testing "a tiny window still shows one row"
      (is (pos? (bar/capacity 40 60))))))
