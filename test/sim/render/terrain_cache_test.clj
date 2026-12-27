(ns sim.render.terrain-cache-test
  "The pure half of the terrain cache: which cells to repaint after a grid change.
   The property that matters is COVERAGE: every cell whose picture differs between
   the two grids must fall inside a dirty rect, or the texture goes stale."
  (:require
   [clojure.test             :refer [deftest is testing]]
   [sim.fog                  :as fog]
   [sim.render.ground        :as ground]
   [sim.render.rock          :as rock]
   [sim.render.terrain-cache :as cache]
   [sim.render.walls         :as walls]
   [sim.tile                 :as tile]))

(defn- rock-grid
  "A 12x12 grass grid with a solid 8x8 mountain in the middle."
  []
  (reduce (fn [g [x y]] (tile/set-tile g x y :stone))
          (tile/make-grid 12 12)
          (for [x (range 2 10) y (range 2 10)] [x y])))

(defn- picture
  "Everything the bake reads for one cell."
  [grid x y]
  [(tile/tile-at grid x y)
   (ground/blend-edges grid x y)
   (ground/clutter-at 7 grid x y)
   (walls/ground-links grid x y)
   (fog/fogged? grid x y)
   (when (rock/shows? grid x y) (vec (rock/cell-pixels grid 7 x y 8)))])

(deftest dirty-rects-cover-every-cell-that-looks-different
  (let [g (rock-grid)]
    (doseq [cells [[[2 5]] [[5 5]] [[0 0]] [[11 11]] [[2 2] [9 9]] [[4 4] [5 4] [6 4]]]]
      (let [g'      (reduce (fn [g [x y]] (tile/set-tile g x y :gravel)) g cells)
            rects   (cache/dirty-rects g g')
            covered (into #{} (for [[x0 y0 x1 y1] rects
                                    x (range x0 (inc x1)) y (range y0 (inc y1))]
                                [x y]))]
        (is (<= (reduce + (for [[x0 y0 x1 y1] rects] (* (- (inc x1) x0) (- (inc y1) y0)))) (* 25 (count cells)))
            "no more to paint than a patch for each")
        (is (every? (fn [[x y]] (tile/in-bounds? 12 12 x y)) covered) "clamped to the map")
        (is (empty? (for [x (range 12) y (range 12)
                          :when (and (not= (picture g x y) (picture g' x y))
                                     (not (covered [x y])))]
                      [x y]))
            (str "stale cells after changing " cells))))))

(defn- mountain
  "A 20x20 grass grid with a mountain in the corner [0 0] to [8 8]; `open` cells in it are not
   rock."
  [open]
  (reduce (fn [g [x y]] (tile/set-tile g x y (if (contains? open [x y]) :rough-stone :stone)))
          (tile/make-grid 20 20)
          (for [x (range 9) y (range 9)] [x y])))

(deftest breaking-into-a-cave-repaints-all-of-it
  (let [cave    (set (for [x (range 1 6) y (range 3 7)] [x y]))
        g       (mountain cave)
        g'      (mountain (into cave [[6 4] [7 4] [8 4]]))
        covered (into #{} (for [[x0 y0 x1 y1] (cache/dirty-rects g g')
                                x (range x0 (inc x1)) y (range y0 (inc y1))]
                            [x y]))]
    (is (fog/fogged? g 1 3))
    (is (not (fog/fogged? g' 1 3)))
    (is (empty? (for [x (range 20) y (range 20)
                      :when (and (not= (picture g x y) (picture g' x y))
                                 (not (covered [x y])))]
                  [x y])))))

(deftest a-cave-is-not-painted-many-times-over
  (let [cave  (set (for [x (range 1 8) y (range 1 8)] [x y]))
        rects (cache/dirty-rects (mountain cave) (mountain (conj cave [8 4])))]
    (is (>= 200 (reduce + (for [[x0 y0 x1 y1] rects] (* (- (inc x1) x0) (- (inc y1) y0))))) "50 patches would be 1250")))

(deftest a-cave-does-not-show-in-the-rock-around-it
  (let [seen (fn [g] (for [x (range 20) y (range 20) :when (not (fog/fogged? g x y))]
                       [x y (when (rock/shows? g x y) (vec (rock/cell-pixels g 7 x y 8)))]))]
    (is (= (seen (mountain #{})) (seen (mountain #{[7 7]}))))))

(deftest dirty-rects-edge-cases
  (let [g (tile/make-grid 20 20)]
    (is (= [] (cache/dirty-rects g (tile/set-tile g 3 3 (tile/tile-at g 3 3))))
        "a new grid with the same tiles needs no paint")
    (testing "nil means bake everything"
      (is (nil? (cache/dirty-rects nil g)) "first bake")
      (is (nil? (cache/dirty-rects :stale g)) "invalidated by a content reload")
      (is (nil? (cache/dirty-rects (tile/make-grid 10 40) g)) "another map size")
      (is (nil? (cache/dirty-rects g (reduce (fn [g i] (tile/set-tile g (rem i 20) (quot i 20) :stone))
                                             g (range 300))))
          "too many changes to patch"))))
