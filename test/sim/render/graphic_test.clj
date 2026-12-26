(ns sim.render.graphic-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs :as defs]
   [sim.render.graphic :as graphic]))

(deftest facing-for-derives-direction-from-move
  (let [to (fn [x y] (graphic/facing-for {:from [5 5] :to [x y]}))]
    (is (= [:east :west :north :south] [(to 6 5) (to 4 5) (to 5 4) (to 5 6)]))
    (testing "diagonals face the way they move sideways"
      (is (= [:east :east :west :west] [(to 6 4) (to 6 6) (to 4 4) (to 4 6)])))
    (testing "idle and a zero-length segment face the viewer"
      (is (= [:south :south] [(graphic/facing-for nil) (to 5 5)])))))

(deftest source-for-prefers-the-facing
  (let [door {:image "a.png" :facings {:east {:image "b.png"}}}]
    (is (= ["a.png" "b.png" "a.png"] (map #(graphic/source-for door %) [:south :east nil])))))

(deftest cell-index-reads-what-pick-asks-for
  (let [i (fn [g w] (graphic/cell-index g w))]
    (is (= 0 (i {:image "a.png"} {:seed 9})) "no grid, one cell")
    (is (= 1 (i {:grid [8 1] :pick :seed} {:seed 9})))
    (is (= 13 (i {:grid [4 4] :pick :links} {:links 13 :seed 9})))
    (is (= [0 1 1 2 2] (map #(i {:grid [3 1] :pick :stack} {:count %}) [1 2 5 6 75])))
    (is (= [0 1 1 2] (map #(i {:grid [3 1] :pick :stack :steps [11 40]} {:count %}) [10 11 39 40])))
    (is (= [1 5 9] (map #(i {:grid [4 3] :pick :stage} {:stage % :seed 9}) [0 1 2])) "a row for each stage")
    (is (= [0 0 1 3 0] (map #(i {:grid [4 1] :pick :time :fps 10} {:now-ms %}) [0 99 100 399 400])))
    (is (= 2 (i {:grid [3 1] :pick :seed} {:index 5})) "an explicit index wins, wrapped")
    (is (= 0 (i {:grid [3 1] :pick :stack} {})) "knowing nothing still draws something")))

(deftest only-a-full-stack-looks-full
  (doseq [id    (defs/ids :thing)
          :let  [{:keys [stack-limit graphic]} (defs/thing id)
                 look (defs/graphic graphic)]
          :when (and stack-limit (= :stack (:pick look)))]
    (is (= [1 2] (map #(graphic/cell-index look {:count %}) [(dec stack-limit) stack-limit])) (str id))))

(deftest cell-seed-varies-between-neighbors
  (let [vs (for [x (range 40) y (range 40)] (rem (graphic/cell-seed x y) 8))]
    (is (every? #(<= 120 % 280) (vals (frequencies vs))) "all eight variants, about evenly")
    (is (< (count (filter (fn [[x y]] (= (rem (graphic/cell-seed x y) 8) (rem (graphic/cell-seed (inc x) y) 8)))
                          (for [x (range 40) y (range 40)] [x y])))
           320)
        "and rarely the same one side by side")))

(deftest links-is-a-bit-per-neighbor
  (let [l (fn [& on] (graphic/links (fn [x y] (contains? (set on) [x y])) 5 5))]
    (is (= [0 1 2 4 8 15] [(l) (l [5 4]) (l [5 6]) (l [6 5]) (l [4 5]) (l [5 4] [5 6] [6 5] [4 5])]))))

(deftest draw-rect-sizes-and-offsets-in-tile-units
  (testing "default draw-size [1 1], no offset -> a tile-sized quad at the anchor"
    (is (= [64.0 96.0 32.0 32.0] (graphic/draw-rect {} [64 96] 32))))
  (testing "draw-size [1 2] grows two tiles tall, anchored at the bottom-left"
    (is (= [64.0 96.0 32.0 64.0] (graphic/draw-rect {:draw-size [1 2]} [64 96] 32))))
  (testing "draw-offset shifts the quad in tile units"
    (is (= [80.0 104.0 32.0 32.0]
           (graphic/draw-rect {:draw-offset [0.5 0.25]} [64 96] 32))))
  (testing "the oversized quad grows UPWARD: the returned y equals the anchor y,
            so a 1x2 plant is still 'at' its base cell for sorting and selection"
    (let [[x y _ h] (graphic/draw-rect {:draw-size [1 2]} [64 96] 32)]
      (is (= [64.0 96.0] [x y]))
      (is (= 64.0 h))))
  (testing "a wider-than-tall plant stays centered on its cell with a half-tile
            negative offset (the whole multi-tile vocabulary, no code)"
    (is (= [48.0 96.0 64.0 64.0]
           (graphic/draw-rect {:draw-size [2 2] :draw-offset [-0.5 0]} [64 96] 32))))
  (testing "scale shrinks about the middle of the foot: a sapling stays planted"
    (is (= [72.0 96.0 16.0 32.0] (graphic/draw-rect {:draw-size [1 2]} [64 96] 32 0.5)))))

(deftest a-whole-picture-is-drawn-once-from-its-bottom-left
  (is (= [[3 5] [4 5] [3 6] [4 6]] (graphic/cells-to-draw {} [3 5] [2 2])) "tiled over every cell")
  (is (= [[3 6]] (graphic/cells-to-draw {:whole? true} [3 5] [2 2])) "y grows down the screen")
  (is (= [[3 5]] (graphic/cells-to-draw nil [3 5] [1 1])) "missing art is a plain cell"))

(deftest a-whole-picture-covers-exactly-its-building
  (doseq [k (defs/ids :thing)
          :let [{:keys [size graphic]} (defs/thing k) gr (defs/graphic graphic)]]
    (when (> (apply * (or size [1 1])) 1)
      (is (:whole? gr) (str k " is bigger than a cell, so its art should say how to cover it")))
    (when (:whole? gr)
      (is (= (or size [1 1]) (:draw-size gr)) (str k)))
    (when-let [cover (:cover gr)]
      (is (= (select-keys gr [:draw-size :grid :pick]) (select-keys (defs/graphic cover) [:draw-size :grid :pick]))
          (str k "'s cover has the same variants in the same place")))))
