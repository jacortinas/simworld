(ns sim.fog-test
  "The rock-fog core: fogged? must hide BURIED opaque rock (no open neighbor) and caves
   sealed in it, leave exposed faces and open ground visible, and -- since it is a pure
   function of the grid -- reveal the next layer the instant a face is mined to open floor."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.command :as command]
   [sim.entity :as entity]
   [sim.tile :as tile]
   [sim.fog  :as fog]
   [sim.zone :as zone]))

(defn- block
  "A `w`x`h` grass grid with the rectangle [x0..x1]x[y0..y1] filled with `terrain`."
  [w h x0 y0 x1 y1 terrain]
  (reduce (fn [g [x y]] (tile/set-tile g x y terrain))
          (tile/make-grid w h :grass)
          (for [y (range y0 (inc y1)) x (range x0 (inc x1))] [x y])))

(deftest only-buried-rock-is-fogged
  (testing "a 5x5 stone block in a grass field: the inner 3x3 is buried (fogged),
            the outer ring is exposed faces (visible), grass is always visible"
    (let [g (block 9 9 2 2 6 6 :stone)]
      (testing "buried interior is fogged"
        (is (fog/fogged? g 4 4) "the dead center has no open neighbor")
        (is (fog/fogged? g 3 3) "an inner corner is still fully buried")
        (is (fog/fogged? g 5 5) "every inner cell of the 3x3 core is fogged"))
      (testing "exposed rock faces are visible (touch grass)"
        (is (not (fog/fogged? g 2 2)) "outer corner touches grass diagonally")
        (is (not (fog/fogged? g 4 2)) "outer edge touches grass above")
        (is (not (fog/fogged? g 2 4)) "outer edge touches grass to the left"))
      (testing "open ground is never fogged"
        (is (not (fog/fogged? g 0 0)))
        (is (not (fog/fogged? g 8 8)))))))

(deftest mining-a-face-reveals-the-layer-behind-it
  (testing "fog is a pure projection of the grid, so turning one rock cell to open
            floor (a mine) flips its buried neighbor to exposed with no fog state"
    (let [g0 (block 9 9 2 2 6 6 :stone)]
      (is (fog/fogged? g0 4 3) "(4,3) starts buried behind the (4,2) face")
      (let [g1 (tile/set-tile g0 4 2 :gravel)]   ; mine the exposed face at (4,2)
        (is (not (fog/fogged? g1 4 3))
            "with (4,2) now open floor, (4,3) is an exposed face -> visible")
        (is (not (fog/fogged? g1 4 2)) "the mined-out cell itself is open floor")))))

(deftest map-edge-mountains-stay-fogged
  (testing "off-map reads as solid: an all-stone grid is fogged to the border,
            including corners (no outside vantage to see the rock face from)"
    (let [g (tile/make-grid 5 5 :stone)]
      (is (fog/fogged? g 0 0) "border corner is still buried (off-map is solid)")
      (is (fog/fogged? g 2 0) "border edge is buried")
      (is (fog/fogged? g 2 2) "interior is buried"))))

(deftest only-opaque-terrain-fogs
  (testing "vision-opacity is its own flag: a player :wall is impassable but NOT
            opaque, so a wall interior is never fogged (you know what is behind it)"
    (let [g (block 9 9 2 2 6 6 :wall)]
      (is (not (fog/fogged? g 4 4)) "buried wall is visible -- :wall is not opaque")
      (is (not (tile/opaque? :wall)) "the flag itself: wall is not opaque")
      (is (tile/opaque? :stone)     "rock is opaque")
      (is (not (tile/opaque? :grass)) "open ground is not opaque"))))

(deftest out-of-bounds-is-not-fogged
  (let [g (tile/make-grid 5 5 :stone)]
    (is (not (fog/fogged? g -1 0)) "nothing to draw off-map")
    (is (not (fog/fogged? g 5 5)) "past the far edge")))

(defn- drawn
  "A grid drawn as rows of characters: # rock, % fallen rock, ~ deep water, else grass."
  [& rows]
  {:width (count (first rows)) :height (count rows)
   :tiles (mapv {\# :stone \% :collapsed-rocks \~ :deep-water \. :grass} (apply str rows))})

(defn- picture
  "What the player sees of `grid`: ? where it is hidden."
  [{:keys [width height] :as grid}]
  (for [y (range height)]
    (apply str (for [x (range width)] (if (fog/fogged? grid x y) \? \.)))))

(deftest a-sealed-cave-is-dark-until-somebody-breaks-in
  (let [grid (drawn "..............."
                    ".######........"
                    ".#..#.#........"
                    ".#.##.#........"
                    ".######........"
                    "..............."
                    "...............")]
    (is (= ["..............."
            "..............."
            "..????........."
            "..????........."
            "..............."
            "..............."
            "..............."]
           (picture grid)))
    (is (= ["..............."
            "..............."
            ".....?........."
            ".....?........."
            "..............."
            "..............."
            "..............."]
           (picture (tile/set-tile grid 1 2 :rough-stone)))
        "all of it at once and the rock around it, but not the next cave")))

(deftest the-tools-do-not-give-a-cave-away
  (let [w {:grid (drawn "#...."
                        ".#..."
                        "#....")
           :kinds (entity/empty-kinds)}]
    (is (fog/fogged? (:grid w) 0 1))
    (is (not (command/can-build? w [0 1])))
    (is (command/can-build? w [2 1]))
    (is (= #{[2 1]} (:cells (first (:zones (zone/add-stockpile w [0 1] [2 1]))))))))

(deftest what-hides-and-what-does-not
  (is (= ["????" "??.." "?..." "?..."] (picture (drawn "..##" "..##" "##.." "##..")))
      "a gap at a corner shows nothing")
  (is (= ["...." "...." "...." "...."] (picture (drawn "...." "~~~~" "...." "...."))) "one sees across deep water")
  (is (= ["...." "...." "...." "...."] (picture (drawn "...." "%%%%" "%%%%" "....")))
      "and knows what was behind the rock that fell"))
