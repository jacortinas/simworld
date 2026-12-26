(ns sim.zone-test
  "Stockpile zones are plain world state built from a drag rectangle. The model
   + rectangle geometry are pure, so these tests build worlds and assert on the
   resulting :zones without any input/rendering."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity :as entity]
   [sim.world  :as world]
   [sim.tile   :as tile]
   [sim.save   :as save]
   [sim.zone   :as zone]))

(deftest cells-in-rect-inclusive-and-normalized
  (testing "inclusive rectangle, independent of drag direction"
    (is (= #{[0 0] [1 0] [0 1] [1 1]} (zone/cells-in-rect [0 0] [1 1])))
    (is (= (zone/cells-in-rect [0 0] [1 1]) (zone/cells-in-rect [1 1] [0 0]))
        "drag direction does not matter")
    (is (= #{[3 3]} (zone/cells-in-rect [3 3] [3 3])) "single cell")))

(deftest add-stockpile-creates-a-zone-of-passable-cells
  (let [w0 (world/initial-world {:width 10 :height 10})   ; all grass (passable)
        w  (zone/add-stockpile w0 [0 0] [2 0])]
    (is (= 1 (count (zone/zones w))))
    (is (= #{[0 0] [1 0] [2 0]} (:cells (first (zone/zones w)))))
    (is (= :stockpile (:kind (first (zone/zones w)))))
    (is (zone/cell-zoned? w [1 0]))
    (is (not (zone/cell-zoned? w [5 5])))))

(deftest add-stockpile-skips-impassable-cells
  (testing "impassable cells (walls) inside the rect are not zoned (note: water
            is passable in this sim, so :wall is the impassable terrain)"
    (let [w0 (-> (world/initial-world {:width 10 :height 10})
                 (update :grid tile/set-tile 1 0 :wall))
          w  (zone/add-stockpile w0 [0 0] [2 0])]
      (is (= [#{[0 0]} #{[2 0]}] (map :cells (zone/zones w))) "the wall cell is skipped"))))

(deftest no-zone-goes-under-a-wall
  (testing "one that stands, an old one, or one that is only ordered; a door is no obstacle"
    (let [w0 (reduce entity/add-entity (world/initial-world {:width 10 :height 10})
                     [(entity/make-built :wall [1 0]) (entity/make-built :old-wall [3 0])
                      (entity/make-blueprint :wood-wall [5 0]) (entity/make-built :door [7 0])])]
      (doseq [[kind props] [[:stockpile nil] [:growing {:crop :rice-plant}]]
              :let [[w _] (zone/paint w0 kind [0 0] [8 0] :props props)]]
        (is (= #{#{[0 0]} #{[2 0]} #{[4 0]} #{[6 0] [7 0] [8 0]}} (set (map :cells (zone/zones w)))) kind))
      (is (= [w0 nil] (zone/paint w0 :stockpile [1 0] [1 0])) "a click on a wall paints nothing"))))

(deftest painting-extends-the-zone-it-touches
  (let [w0    (world/initial-world {:width 12 :height 12})
        cells (fn [w] (mapv :cells (zone/zones w)))
        paint (fn [w kind a b & more] (first (apply zone/paint w kind a b more)))
        one   (zone/add-stockpile w0 [0 0] [1 0])]
    (testing "the only one of its kind under the rectangle"
      (is (= [#{[0 0] [1 0] [2 0]}] (cells (zone/add-stockpile one [1 0] [2 0])))))
    (testing "a rectangle apart from it is a zone of its own, with an id of its own"
      (let [w (zone/add-stockpile one [5 5] [5 5])]
        (is (= [#{[0 0] [1 0]} #{[5 5]}] (cells w)))
        (is (= [1 2] (map :id (zone/zones w))))))
    (testing "with two of them under it, neither grows, unless one is chosen"
      (let [two (zone/add-stockpile one [3 0] [3 0])]
        (is (= [#{[0 0] [1 0]} #{[3 0]} #{[2 0]}] (cells (zone/add-stockpile two [0 0] [3 0]))))
        (is (= [#{[0 0] [1 0]} #{[2 0] [3 0]}]
               (cells (paint two :stockpile [0 0] [3 0] :into-id 2))))))
    (testing "another kind is left alone, and keeps its cells"
      (let [w (paint one :growing [0 0] [3 0] :props {:crop :rice-plant})]
        (is (= [#{[0 0] [1 0]} #{[2 0] [3 0]}] (cells w)))
        (is (= [nil :rice-plant] (map :crop (zone/zones w))))
        (is (= #{[0 0] [1 0]} (zone/stockpile-cells w)) "nothing is stored in a field")))
    (testing "what does not hang together with it becomes another zone"
      (let [w (update w0 :grid tile/set-tile 2 0 :stone)
            w (zone/add-stockpile w [0 0] [0 0])]
        (is (= [#{[0 0] [1 0]} #{[3 0] [4 0]}] (cells (zone/add-stockpile w [0 0] [4 0]))))))))

(deftest every-zone-hangs-together
  (let [w0    (reduce #(update %1 :grid tile/set-tile 2 %2 :rough-stone) (world/initial-world {:width 6 :height 3}) (range 3))
        cells (fn [w] (map (juxt :id :crop (comp count :cells)) (zone/zones w)))
        [w id] (zone/paint w0 :growing [0 0] [5 2] :props {:crop :rice-plant})]
    (is (= [[1 :rice-plant 9] [2 :rice-plant 6]] (cells w)) "bare rock between two halves makes two zones")
    (is (= 1 id) "the bigger one being the one to go on with")
    (testing "one that is cut in two goes on as the bigger part"
      (is (= [[2 :rice-plant 6] [1 :rice-plant 3] [3 :rice-plant 3]]
             (sort-by (juxt (comp - last) first) (cells (zone/remove-cells w [4 0] [4 2])))))
      (is (= [[1 :rice-plant 6] [2 :rice-plant 6]] (cells (zone/remove-cells w [5 0] [5 2]))) "not when only trimmed"))
    (is (= (:zones w) (:zones (zone/remove-cells w [2 0] [2 2]))) "erasing where nothing is changes nothing")))

(deftest a-zone-is-found-changed-and-removed-by-its-id
  (let [[w id] (zone/paint (world/initial-world {:width 6 :height 6}) :growing [0 0] [1 1])]
    (is (= id (:id (zone/zone-at w [1 1]))))
    (is (nil? (zone/zone-at w [2 2])))
    (is (= :corn-plant (:crop (zone/zone (zone/change w id {:crop :corn-plant}) id))))
    (is (empty? (zone/zones (zone/remove-zone w id))))
    (is (= [w nil] (zone/paint w :growing [0 0] [1 1])) "nothing left to paint")
    (is (= [id] (map :id (zone/zones (zone/remove-cells w :stockpile [0 0] [5 5])))) "erasing goes by kind")))

(deftest add-stockpile-empty-is-noop
  (testing "a rect with no zonable cells adds no zone"
    (let [w0 (-> (world/initial-world {:width 10 :height 10})
                 (update :grid tile/set-tile 0 0 :wall))
          w  (zone/add-stockpile w0 [0 0] [0 0])]
      (is (empty? (zone/zones w))))))

(deftest stockpile-cells-unions-all-zones
  (let [w (-> (world/initial-world {:width 10 :height 10})
              (zone/add-stockpile [0 0] [0 0])
              (zone/add-stockpile [5 5] [5 5]))]
    (is (= #{[0 0] [5 5]} (zone/stockpile-cells w)))))

(deftest remove-cells-shrinks-a-zone
  (testing "erasing part of a zone's rectangle removes just those cells"
    (let [w0 (-> (world/initial-world {:width 10 :height 10})
                 (zone/add-stockpile [0 0] [3 0]))      ; {[0 0][1 0][2 0][3 0]}
          w  (zone/remove-cells w0 [2 0] [3 0])]        ; erase [2 0],[3 0]
      (is (= #{[0 0] [1 0]} (:cells (first (zone/zones w)))))
      (is (not (zone/cell-zoned? w [2 0]))))))

(deftest remove-cells-drops-a-fully-covered-zone
  (testing "a zone whose every cell is erased is removed entirely"
    (let [w0 (-> (world/initial-world {:width 10 :height 10})
                 (zone/add-stockpile [0 0] [1 0]))
          w  (zone/remove-cells w0 [0 0] [2 2])]        ; covers the whole zone
      (is (empty? (zone/zones w))))))

(deftest remove-cells-leaves-other-cells-and-zones
  (testing "only cells inside the erase rect are removed; other zones untouched"
    (let [w0 (-> (world/initial-world {:width 10 :height 10})
                 (zone/add-stockpile [0 0] [2 0])       ; zone A
                 (zone/add-stockpile [5 5] [6 5]))      ; zone B
          w  (zone/remove-cells w0 [0 0] [0 0])]        ; erase only [0 0] from A
      (is (= #{[1 0] [2 0]} (:cells (first (zone/zones w)))) "A shrank")
      (is (= #{[5 5] [6 5]} (zone/stockpile-cells (assoc w :zones [(second (zone/zones w))])))
          "B is untouched")
      (is (= 2 (count (zone/zones w))) "both zones remain (A still non-empty)"))))

(deftest zones-survive-save-load
  (testing "zones are plain world state and round-trip through nippy"
    (let [w (-> (world/initial-world {:width 10 :height 10})
                (zone/add-stockpile [0 0] [2 0]))]
      (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-zone-test")]
        (save/save! w "zonetest")
        (is (= (zone/stockpile-cells w)
               (zone/stockpile-cells (save/load! "zonetest"))))))))
