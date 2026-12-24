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
        (is (= (count cells) (count rects)))
        (is (every? (fn [[x y]] (tile/in-bounds? 12 12 x y)) covered) "clamped to the map")
        (is (empty? (for [x (range 12) y (range 12)
                          :when (and (not= (picture g x y) (picture g' x y))
                                     (not (covered [x y])))]
                      [x y]))
            (str "stale cells after changing " cells))))))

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
