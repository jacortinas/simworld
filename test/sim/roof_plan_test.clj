(ns sim.roof-plan-test
  "Auto-roof planning: which cells WANT a roof. An enclosed room and its walls are
   pending until roofed; the manual :roof-cells area adds to the set; already-
   roofed cells drop out. Pure, like sim.rooms / sim.roof. Mirrors rooms-test's
   boxed-world (a 5x5 wall box inside a 7x7 grid -> a 3x3 enclosed interior)."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs      :as defs]
   [sim.entity    :as entity]
   [sim.regions   :as regions]
   [sim.roof      :as roof]
   [sim.roof-plan :as roof-plan]
   [sim.rooms     :as rooms]
   [sim.tile      :as tile]))

;; enclosed?/from-grid read terrain defs; reload + clear the identity memos each
;; test so a sibling ns can't leave a stale cache or partial registry.
(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'regions/cache nil)
    (reset! @#'rooms/cache nil)
    (reset! @#'roof-plan/enclosed-cache nil)
    (t)))

(def ^:private box-ring
  (vec (for [x (range 1 6) y (range 1 6)
             :when (or (= x 1) (= x 5) (= y 1) (= y 5))]
         [x y])))

(def ^:private house
  (set (for [x (range 1 6) y (range 1 6)] [x y])))   ; the 3x3 room and its walls

(defn- walled-world
  "7x7 grass world with the full 5x5 wall box (no gap) and an all-open roof grid:
   the 3x3 interior is an enclosed room."
  []
  (let [base (-> {:grid (tile/make-grid 7 7) :entities {} :kinds (entity/empty-kinds)}
                 (assoc :roof-grid (roof/make-roof-grid 7 7)))]
    (reduce (fn [w p] (entity/add-entity w (entity/make-building p))) base box-ring)))

(deftest enclosed-cells-are-the-room-and-its-walls
  (is (= house (roof-plan/enclosed-cells (walled-world)))))

(defn- world-of
  "A world drawn as rows of characters: # rock, W wall, D door, ~ deep water, else grass."
  [rows]
  (let [cells (for [[y row] (map-indexed vector rows) [x c] (map-indexed vector row)] [[x y] c])]
    (reduce (fn [w [[x y :as pos] c]]
              (case c
                \# (update w :grid tile/set-tile x y :stone)
                \~ (update w :grid tile/set-tile x y :deep-water)
                \W (entity/add-entity w (entity/make-building pos))
                \D (entity/add-entity w (entity/make-door pos))
                w))
            {:grid (tile/make-grid (count (first rows)) (count rows)) :entities {} :kinds (entity/empty-kinds)
             :roof-grid (roof/make-roof-grid (count (first rows)) (count rows))}
            cells)))

(defn- hall
  "A walled room of `w` by `h` cells, one cell clear of the map's edge."
  [w h]
  (let [side (str "." (apply str (repeat (+ w 2) "W")) ".")
        row  (str ".W" (apply str (repeat w ".")) "W.")
        out  (apply str (repeat (+ w 4) "."))]
    (world-of (concat [out side] (repeat h row) [side out]))))

(deftest only-a-room-of-ours-is-roofed-by-itself
  (let [cells #(roof-plan/enclosed-cells (world-of %))]
    (is (empty? (cells ["......." ".#####." ".#...#." ".#####." "......."])) "a valley")
    (is (= #{[2 2] [3 2] [4 2] [5 2] [4 1] [5 1] [4 3] [5 3] [1 1] [2 1] [3 1] [1 2] [1 3] [2 3] [3 3]}
           (cells ["......." ".#####." ".#...D." ".#####." "......."]))
        "until somebody puts a door in it")
    (is (empty? (cells ["......." ".WWW~~." ".W...~." ".WWW~~." "......."])) "a lake is no wall"))
  (testing "a walled field is not a house"
    (is (= (* 22 18) (count (roof-plan/enclosed-cells (hall 20 16)))))
    (is (empty? (roof-plan/enclosed-cells (hall 20 17))))))

(deftest the-middle-of-a-wide-hall-stays-open
  (let [pending (roof-plan/pending-cells (hall 15 15))]          ; the room is [2 2] to [16 16]
    (is (contains? pending [7 9]) "6 cells from the wall")
    (is (not (contains? pending [8 9])))
    (is (not (contains? pending [9 9])))))

(deftest a-roof-grows-out-from-its-walls
  (let [w (walled-world)]
    (is (= (disj house [3 3]) (set (roof-plan/ready-cells w))) "nothing holds the middle yet")
    (is (= #{[3 3] [2 3]} (set (filter #{[3 3] [2 3]} (roof-plan/ready-cells (roof/set-roof-in w 3 2 :thin))))))
    (testing "3 by 3 at a time, but only what is wanted and will hold"
      (is (= (set (for [x (range 1 4) y (range 1 4)] [x y])) (roof-plan/patch w [2 2] {})))
      (is (= #{[1 1] [2 1] [1 2] [2 2]} (roof-plan/patch w [1 1] {})) "nothing outside")
      (is (= #{[1 1] [2 1] [1 2]} (roof-plan/patch w [1 1] {[2 2] :a-tree})))
      (is (= #{[8 9] [7 9]}
             (roof-plan/patch (assoc (hall 15 15) :roof-cells #{[8 9]}) [8 9] {[7 8] 1 [7 10] 1}))
          "what is asked for, and what is in reach"))))

(deftest pending-is-the-unroofed-enclosed-set
  (testing "with an open roof grid, every enclosed cell is pending"
    (is (= house (roof-plan/pending-cells (walled-world)))))
  (testing "roofing one interior cell drops it from the pending set"
    (is (= (disj house [3 3]) (roof-plan/pending-cells (roof/set-roof-in (walled-world) 3 3 :thin))))))

(deftest fully-roofed-room-has-nothing-pending
  (testing "once every cell is roofed, pending is empty (auto-roof done)"
    (is (empty? (roof-plan/pending-cells
                 (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) (walled-world) house))))))

(deftest open-map-wants-no-roof
  (testing "an outdoor map (no enclosed room) has nothing pending"
    (let [w (assoc {:grid (tile/make-grid 7 7) :entities {} :kinds (entity/empty-kinds)}
                   :roof-grid (roof/make-roof-grid 7 7))]
      (is (empty? (roof-plan/enclosed-cells w)))
      (is (empty? (roof-plan/pending-cells w))))))

(deftest manual-roof-cells-extend-the-pending-set
  (testing "a manual :roof-cells entry on open ground is pending too (forced roof)"
    (let [w (-> (walled-world) (assoc :roof-cells #{[6 6]}))]   ; a corner, outside the box
      (is (contains? (roof-plan/pending-cells w) [6 6]))
      (is (= (conj house [6 6]) (roof-plan/pending-cells w))))))

(deftest no-roof-area-suppresses-pending
  (testing "a :no-roof-cells entry removes that enclosed cell from the pending set"
    (let [w (-> (walled-world) (assoc :no-roof-cells #{[3 3]}))]
      (is (not (contains? (roof-plan/pending-cells w) [3 3])))
      (is (= (disj house [3 3]) (roof-plan/pending-cells w))))))

(deftest removal-cells-are-thin-roofs-in-the-no-roof-area
  (testing "only a THIN-roofed cell inside the no-roof area is up for teardown"
    (let [w (-> (walled-world)
                (roof/set-roof-in 3 3 :thin)        ; a built thin roof
                (roof/set-roof-in 4 4 :thick)        ; pretend overhead mountain
                (assoc :no-roof-cells #{[3 3] [4 4] [2 2]}))]   ; [2 2] is unroofed
      (is (= #{[3 3]} (roof-plan/removal-cells w))
          "thick is never torn down here, and an unroofed cell has nothing to remove"))))

(deftest a-roof-comes-down-from-its-open-edge
  (let [w     (reduce (fn [w x] (roof/set-roof-in w x 1 :thin))
                      (world-of ["W......" "......." "......."]) (range 6))
        order (sort-by #(roof-plan/removal-order w %) (map #(vector % 1) (range 6)))]
    (is (= [5 1] (first order)))
    (is (= #{[0 1] [1 1]} (set (take-last 2 order))) "what lies against the wall last")))
