(ns sim.ground-test
  "Headless tests for the pure ground-decoration math (sim.render.ground). No GL:
   these prove the numbers (determinism, ranges, continuity, density), which is
   exactly the half that can be tested. Whether it LOOKS right is judged by eye
   through the snapshot renderer, which reuses these same fns."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs          :as defs]
   [sim.tile          :as tile]
   [sim.render.ground :as ground]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private grass [0.36 0.62 0.30])

(defn- seed-of [n] (ground/ground-seed {:ground-seed n}))

;; ---------------------------------------------------------------------------
;; ground-seed
;; ---------------------------------------------------------------------------

(deftest ground-seed-is-a-pure-function-of-the-seed-of-the-map
  (is (= (seed-of 42) (seed-of 42)) "same map, same ground")
  (is (not= (seed-of 42) (seed-of 43)) "different maps decorate differently")
  (is (= (seed-of 42) (ground/ground-seed {:ground-seed 42 :rng-seed 5})) "whoever lives there")
  (is (integer? (ground/ground-seed {})) "a world with no seed still decorates"))

;; ---------------------------------------------------------------------------
;; A1: jitter-color
;; ---------------------------------------------------------------------------

(deftest jitter-color-is-deterministic
  (let [s (seed-of 7)]
    (is (= (ground/jitter-color s 3 4 grass) (ground/jitter-color s 3 4 grass))
        "same (seed, x, y, color) gives the same result")
    (is (not= (ground/jitter-color s 3 4 grass) (ground/jitter-color s 4 4 grass))
        "the horizontal neighbor differs")
    (is (not= (ground/jitter-color s 3 4 grass) (ground/jitter-color s 3 5 grass))
        "the vertical neighbor differs")
    (is (not= (ground/jitter-color s 3 4 grass)
              (ground/jitter-color (seed-of 8) 3 4 grass))
        "another world seed decorates the same cell differently")))

(deftest jitter-color-stays-in-range-and-keeps-the-hue
  (let [s (seed-of 11)]
    (testing "channels stay in 0..1 for every cell of a decent-sized field"
      (doseq [y (range 40) x (range 40)]
        (doseq [c (ground/jitter-color s x y grass)]
          (is (<= 0.0 (double c) 1.0)))))
    (testing "the brightness octaves scale all channels by ONE bounded factor"
      (doseq [y (range 40) x (range 40)]
        (let [[r g b] (ground/jitter-color s x y grass)
              f       (/ (double r) (nth grass 0))]
          ;; cell-jitter 5% x mottle 10% => [0.855, 1.155]
          (is (<= 0.85 f 1.16) "factor within the two octaves' combined range")
          (is (< (Math/abs (- (/ (double g) (nth grass 1)) f)) 1e-9)
              "green scaled by the same factor (hue preserved)")
          (is (< (Math/abs (- (/ (double b) (nth grass 2)) f)) 1e-9)
              "blue scaled by the same factor (hue preserved)"))))))

(deftest jitter-color-mottle-flag-pulls-green-only
  (let [s (seed-of 13)
        plain   (ground/jitter-color s 5 6 grass false)
        mottled (ground/jitter-color s 5 6 grass true)]
    (is (= (nth plain 0) (nth mottled 0)) "red untouched by the mottle flag")
    (is (= (nth plain 2) (nth mottled 2)) "blue untouched by the mottle flag")
    (is (not= (nth plain 1) (nth mottled 1))
        "green is pulled by the low-frequency patch value")))

;; ---------------------------------------------------------------------------
;; A2: blend-edges
;; ---------------------------------------------------------------------------

(defn- grid-of
  "A 3x3 grid of `base` with `center` at (1,1) and optional [x y k] overrides."
  [base & overrides]
  (reduce (fn [g [x y k]] (tile/set-tile g x y k))
          (tile/make-grid 3 3 base)
          overrides))

(deftest blend-edges-receives-from-higher-priority-neighbors-only
  (testing "dirt (10) with grass (30) to the -y side gets one :n fringe"
    (let [g  (grid-of :dirt [1 0 :grass])
          es (ground/blend-edges g 1 1)]
      (is (= 1 (count es)))
      (is (= :n (:dir (first es))))
      (is (= [1 0] (:cell (first es))) "the fringe names the neighbor cell")
      (is (= :grass (:terrain (first es))))
      (is (= (tile/terrain-color :grass) (:color (first es))))))
  (testing "the grass side receives nothing: higher priority never blends inward"
    (is (= [] (ground/blend-edges (grid-of :grass [1 0 :dirt]) 1 1)))))

(deftest blend-edges-is-empty-without-a-priority-difference
  (testing "uniform field, no seam"
    (is (= [] (ground/blend-edges (grid-of :grass) 1 1))))
  (testing "rock stands on the ground beside it, so the two have no edge"
    (is (= :grass (ground/surface (grid-of :stone [1 0 :grass]) 1 1)))
    (is (= [] (ground/blend-edges (grid-of :stone [1 0 :grass]) 1 1)))
    (is (= [] (ground/blend-edges (grid-of :grass [1 0 :stone]) 1 1))))
  (testing "buried rock, and off the map"
    (is (= :stone (ground/surface (grid-of :stone) 1 1)))
    (is (nil? (ground/surface (grid-of :stone) -1 1))))
  (testing "the same holds for built walls, which keep a crisp silhouette"
    (is (= [] (ground/blend-edges (grid-of :wall [1 0 :grass]) 1 1)))
    (is (= [] (ground/blend-edges (grid-of :grass [1 0 :wall]) 1 1)))))

(deftest blend-edges-covers-all-four-sides-deterministically
  (let [g  (grid-of :water [1 0 :grass] [1 2 :grass] [0 1 :grass] [2 1 :grass])
        es (ground/blend-edges g 1 1)]
    (is (= [:n :s :w :e :nw-in :ne-in :sw-in :se-in] (mapv :dir es))
        "water (0) is outranked on every side and rounded at every corner, in a fixed order")
    (is (= (ground/blend-edges g 1 1) (ground/blend-edges g 1 1)) "and repeatably"))
  (testing "out-of-bounds neighbors never contribute"
    (is (= [] (ground/blend-edges (tile/make-grid 1 1 :water) 0 0)))))

(deftest blend-edges-ranks-the-whole-passable-ladder
  (testing "water < dirt < gravel < grass, each receiving only from above it"
    (is (= 1 (count (ground/blend-edges (grid-of :water [1 0 :dirt]) 1 1))))
    (is (= 1 (count (ground/blend-edges (grid-of :dirt [1 0 :gravel]) 1 1))))
    (is (= 1 (count (ground/blend-edges (grid-of :gravel [1 0 :grass]) 1 1))))
    (is (= 0 (count (ground/blend-edges (grid-of :gravel [1 0 :dirt]) 1 1))))))

;; ---------------------------------------------------------------------------
;; A3: clutter-at
;; ---------------------------------------------------------------------------

(deftest clutter-at-is-deterministic
  (let [s (seed-of 3)
        g (tile/make-grid 8 8 :grass)]
    (is (= (ground/clutter-at s g 2 3) (ground/clutter-at s g 2 3))
        "same cell, same scatter (a re-bake must not reshuffle the meadow)")
    (is (= (mapv #(ground/clutter-at s g % 1) (range 8))
           (mapv #(ground/clutter-at s g % 1) (range 8)))
        "a whole row replays identically")
    (is (not= (mapv #(ground/clutter-at s g % 1) (range 8))
              (mapv #(ground/clutter-at (seed-of 4) g % 1) (range 8)))
        "another world seed scatters differently (a single cell may be bare in
         both, so compare a run of cells)")))

(deftest clutter-at-yields-nothing-without-a-clutter-table
  (let [s (seed-of 5)]
    (testing "stone and water carry no :clutter, so nothing scatters on them"
      (is (every? empty? (for [y (range 8) x (range 8)]
                           (ground/clutter-at s (tile/make-grid 8 8 :stone) x y))))
      (is (every? empty? (for [y (range 8) x (range 8)]
                           (ground/clutter-at s (tile/make-grid 8 8 :water) x y)))))
    (testing "and an out-of-bounds cell scatters nothing"
      (is (= [] (ground/clutter-at s (tile/make-grid 4 4 :grass) 9 9))))))

(deftest clutter-at-placements-are-well-formed
  (let [s     (seed-of 19)
        g     (tile/make-grid 40 40 :grass)
        pool  (set (:graphics (:clutter (defs/terrain :grass))))
        all   (for [y (range 40) x (range 40) c (ground/clutter-at s g x y)] c)]
    (is (seq all) "the grass table does place decals")
    (doseq [{:keys [graphic offset flip?]} all]
      (is (contains? pool graphic) "graphics come from the terrain's own pool")
      (let [[dx dy] offset]
        (is (<= 0.0 (double dx) 0.75) "x offset stays inside the cell")
        (is (<= 0.0 (double dy) 0.75) "y offset stays inside the cell"))
      (is (boolean? flip?)))
    (is (every? #(<= (count %) 2)
                (for [y (range 40) x (range 40)] (ground/clutter-at s g x y)))
        "never more than 2 decals per cell")))

(deftest clutter-density-matches-the-content-table
  (testing "expected decals per cell tracks :density over a big field"
    (let [s     (seed-of 23)
          n     100
          g     (tile/make-grid n n :grass)
          d     (double (:density (:clutter (defs/terrain :grass))))
          total (reduce + (for [y (range n) x (range n)]
                            (count (ground/clutter-at s g x y))))
          per   (/ (double total) (* n n))]
      (is (< (Math/abs (- per d)) (* 0.15 d))
          (str "measured " per " decals/cell vs the table's " d))))
  (testing "a sparser table scatters proportionally less"
    (let [s  (seed-of 23)
          n  100
          gg (tile/make-grid n n :grass)
          gd (tile/make-grid n n :dirt)
          cnt (fn [g] (reduce + (for [y (range n) x (range n)]
                                  (count (ground/clutter-at s g x y)))))]
      (is (< (cnt gd) (cnt gg)) "dirt (0.10) is barer than grass (0.30)"))))

(deftest jitter-color-low-frequency-octave-is-continuous
  (testing "the slow octave interpolates: neighbors never jump its full range"
    ;; Isolating the low-frequency component: average a cell's factor over a run
    ;; of cells would fight the high-frequency octave, so compare BLOCK means of
    ;; adjacent lattice-scale windows instead. Adjacent windows must differ by
    ;; far less than the octave's full 20% swing.
    (let [s     (seed-of 17)
          mean  (fn [x0 y0]
                  (let [cells (for [y (range y0 (+ y0 4)) x (range x0 (+ x0 4))]
                                (/ (double (nth (ground/jitter-color s x y grass) 0))
                                   (nth grass 0)))]
                    (/ (reduce + cells) (count cells))))]
      (doseq [y (range 0 24 4) x (range 0 24 4)]
        (is (< (Math/abs (- (mean x y) (mean (+ x 4) y))) 0.16)
            "adjacent windows drift, they do not jump")))))

(deftest flower-reads-the-nectar-flag-not-the-id
  (testing "the shipped nectar decals are exactly the blooms"
    (is (= #{:clutter/bloom-white :clutter/bloom-yellow :clutter/bloom-pink}
           (into #{} (filter ground/flower?) (defs/ids :graphic)))))
  (testing "tufts and pebbles bear no nectar"
    (is (not (ground/flower? :clutter/tuft)))
    (is (not (ground/flower? :clutter/pebble))))
  (testing "an unknown id degrades to false, like every use-time content read"
    (is (not (ground/flower? :clutter/no-such-thing)))
    (is (not (ground/flower? nil)))))

(deftest blend-edges-round-the-corners
  (testing "a higher terrain touching only diagonally creeps in at that corner"
    (is (= [:nw] (map :dir (ground/blend-edges (grid-of :dirt [0 0 :grass]) 1 1))))
    (is (= [:se] (map :dir (ground/blend-edges (grid-of :dirt [2 2 :grass]) 1 1)))))
  (testing "a side that already brings it over makes the corner redundant"
    (is (= [:n] (map :dir (ground/blend-edges (grid-of :dirt [0 0 :grass] [1 0 :grass]) 1 1)))))
  (testing "the same terrain on both sides rounds the corner between them off"
    (is (= [:n :w :nw-in] (map :dir (ground/blend-edges (grid-of :dirt [1 0 :grass] [0 1 :grass]) 1 1)))))
  (testing "lower terrain is painted first, so the highest ends on top"
    (is (= [:gravel :grass]
           (map :terrain (ground/blend-edges (grid-of :dirt [1 0 :grass] [2 1 :gravel]) 1 1))))))
