(ns sim.inspect-test
  "Pure inspect logic, no GL. Builds tiny worlds from sim.tile/sim.entity
   and asserts the concept-line strings and selectable filtering.

   Every describe-tile vector carries a shelter sub-line ('  Indoors' /
   '  Outdoors') right after the terrain line: these bare test worlds have no
   :roof-grid, so they all read Outdoors; the roofed case builds one. After it comes how light
   it is, which `described` leaves out and one test of its own asks for."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs    :as defs]
   [sim.roof    :as roof]
   [sim.tile    :as tile]
   [sim.zone    :as zone]
   [sim.entity  :as entity]
   [sim.world   :as world]
   [sim.inspect :as inspect]))

;; Reload bundled defs before each test so a sibling ns swapping def sources can't
;; leave the registry partial (the pawn identity lines read trait/backstory defs).
;; Mirrors sim.defs-test / sim.entity-test.
(use-fixtures :each (fn [t] (defs/load!) (t)))

;; A 5x5 grass grid with a few terrain pokes; entities added per-test.
(defn- world-with
  "Build a world whose :grid is 5x5 grass with `terrain-pokes` ([x y key] ...)
   applied, and whose :entities is the given seq keyed by :id."
  [terrain-pokes entities]
  (let [grid (reduce (fn [g [x y k]] (tile/set-tile g x y k))
                     (tile/make-grid 5 5 :grass)
                     terrain-pokes)]
    (entity/reindex-kinds
     {:grid grid
      :clock 7500                             ; noon, when nobody is chilly
      :entities (into {} (map (juxt :id identity)) entities)})))

(defn- light-line? [line] (boolean (re-find #"^  (Dark|Lit|Brightly lit) \(" line)))
(defn- warmth-line? [line] (boolean (re-find #"^  -?\d+°F$" line)))

(defn- described
  "describe-tile without the lines that say how light and how warm it is."
  [w & where]
  (some->> (apply inspect/describe-tile w where) (into [] (remove (some-fn light-line? warmth-line?)))))

(deftest how-light-it-is
  (let [w     (assoc (world/initial-world {:width 9 :height 9}) :clock 7500)
        light (fn [w tile] (filterv light-line? (inspect/describe-tile w tile)))]
    (is (= ["  Brightly lit (100%)"] (light w [2 2])))
    (is (= ["  Dark (0%)"] (light (assoc w :clock 22500) [2 2])) "at midnight")
    (is (= ["  Lit (50%)"] (light (entity/add-entity (assoc w :clock 22500) (entity/make-built :campfire [3 2])) [2 2])))
    (is (= [] (light (update w :grid tile/set-tile 2 2 :stone) [2 2])) "nobody asks it of rock")))

(deftest how-warm-it-is
  (let [w    (assoc (world/initial-world {:width 9 :height 9}) :clock 7500)
        warm (fn [w tile] (filterv warmth-line? (inspect/describe-tile w tile)))]
    (is (= ["  63°F"] (warm w [2 2])) "at noon")
    (is (= ["  45°F"] (warm (assoc w :clock 27500) [2 2])) "at four in the morning")
    (is (= [] (warm (update w :grid tile/set-tile 2 2 :stone) [2 2])))))

(deftest what-lies-in-the-dark-is-not-told
  (let [w    (reduce (fn [w [x y]] (roof/set-roof-in w x y :thick)) (world/initial-world {:width 15 :height 15})
                     (for [x (range 15) y (range 15)] [x y]))
        w    (reduce entity/add-entity w [(entity/make-item :wood [7 7]) (assoc (entity/make-pawn "Mo" [7 7]) :faction :someone)])
        seen (assoc-in w [:gloom :seen] #{(+ (* 15 7) 7)})]
    (is (= ["Too dark to see"] (inspect/describe-tile w [7 7])))
    (is (= [] (inspect/selectable-at w [7 7])))
    (is (= [:item] (map :kind (inspect/selectable-at seen [7 7])))
        "goods stay where they were seen, a stranger does not")))

(deftest off-map-is-nil
  (testing "describe-tile returns nil outside the grid"
    (let [w (world-with [] [])]
      (is (nil? (described w [-1 0])))
      (is (nil? (described w [0 -1])))
      (is (nil? (described w [5 0])))
      (is (nil? (described w [0 5]))))))

(deftest bare-grass-tile
  (testing "a passable grass tile: terrain + shelter, speed as a percentage"
    (is (= ["Grass 87%" "  Outdoors"]
           (described (world-with [] []) [2 2])))))

(deftest impassable-tile-omits-percent
  (testing "impassable terrain shows (impassable), no speed %"
    (let [w (world-with [[1 1 :stone]] [])]
      (is (= ["Stone (impassable)" "  Outdoors"]
             (described w [1 1]))))))

(deftest move-speed-percentages
  (testing "how fast a healthy colonist walks there, against bare floor"
    (let [w (world-with [[0 0 :dirt] [1 0 :gravel] [2 0 :water]] [])]
      (is (= ["Dirt 87%"   "  Outdoors"] (described w [0 0])))
      (is (= ["Gravel 87%" "  Outdoors"] (described w [1 0])))
      (is (= ["Water 30%"  "  Outdoors"] (described w [2 0]))))))

(defn- ring
  "`terrain` all round [2 2]."
  [terrain]
  (for [x (range 1 4) y (range 1 4) :when (not= [2 2] [x y])] [x y terrain]))

(deftest a-roofed-room-reads-indoors
  (let [w (-> (world-with (ring :wall) [])
              (assoc :roof-grid (roof/make-roof-grid 5 5))
              (roof/set-roof-in 2 2 :thin)
              (roof/set-roof-in 0 0 :thin))]
    (is (= ["Grass 87%" "  Indoors" "  Roofed"]  (described w [2 2])))
    (is (= ["Grass 87%" "  Outdoors" "  Roofed"] (described w [0 0])) "a roof with no room to it")
    (is (= ["Grass 87%" "  Outdoors" "  Overhead mountain"] (described (roof/set-roof-in w 0 0 :thick) [0 0])))
    (is (= ["Grass 87%" "  Outdoors"] (described w [4 0])))))

(deftest land-nobody-has-seen-gives-nothing-away
  (let [w (assoc (world-with (ring :stone) []) :mine-cells #{[4 4]})]
    (is (= ["Undiscovered"] (described w [0 0])))
    (is (= ["Undiscovered" "  Marked: mine"] (described w [4 4])))
    (is (= ["Stone (impassable)" "  Outdoors"] (described w [1 1])))))

(deftest stockpile-cell-shows-zone-line
  (testing "a zoned cell adds a Stockpile sub-line after the shelter line"
    (let [w (zone/add-stockpile (world-with [] []) [1 1] [1 2])]
      (is (= ["Grass 87%" "  Outdoors" "  Stockpile zone 1"]
             (described w [1 1])))
      (is (= ["Grass 87%" "  Outdoors"]
             (described w [3 3])) "unzoned cell shows none"))))

(deftest entity-lines-people-first-then-by-id
  (testing "terrain+shelter first, then one label per selectable entity, as a click takes them"
    (let [tree {:id 7 :kind :tree :pos [3 3]}
          pawn {:id 9 :kind :pawn :name "Dave" :pos [3 3]}
          item {:id 4 :kind :item :material :wood :pos [3 3]}
          w    (world-with [] [tree pawn item])]
      (is (= ["Grass 87%" "  Outdoors" "Dave" "  Mood 62%" "Wood" "Tree"]
             (described w [3 3]))))))

(deftest generated-pawn-shows-identity-sublines
  (testing "a generated pawn yields its name plus gender/age, backstory, trait, and
            mood sub-lines (mood last, as current state under the identity)"
    (let [pawn {:id 1 :kind :pawn :name "Mira Kade" :pos [2 2]
                :gender :female :age 43
                :backstory {:childhood :colony-kid :adulthood :cook}
                :traits #{:steadfast :tough}}
          w    (world-with [] [pawn])]
      (is (= ["Grass 87%"
              "  Outdoors"
              "Mira Kade"
              "  female, 43"
              "  Colony Kid / Line Cook"
              "  Steadfast, Tough"
              "  Mood 62%"]
             (described w [2 2]))))))

(deftest bare-pawn-shows-name-and-mood
  (testing "an un-generated pawn (no identity fields) yields its name and a neutral
            mood line, but no identity sub-lines"
    (let [pawn {:id 1 :kind :pawn :name "Dave" :pos [2 2]}
          w    (world-with [] [pawn])]
      (is (= ["Grass 87%" "  Outdoors" "Dave" "  Mood 62%"]
             (described w [2 2]))))))

(deftest mood-line-reflects-hunger-and-traits
  (testing "a hungry pessimist's mood line drops and names the situational thought"
    (let [pawn {:id 1 :kind :pawn :name "Glum" :pos [2 2]
                :traits #{:pessimist} :needs {:food 0.2}}      ; hungry band + -0.06 trait
          w    (world-with [] [pawn])]
      ;; 0.62 - 0.06 hungry - 0.06 pessimist = 0.50 -> 50%, tagged (Hungry);
      ;; the Pessimist trait still contributes its identity sub-line above mood.
      (is (= ["Grass 87%" "  Outdoors" "Glum" "  Pessimist" "  Mood 50% (Hungry)"]
             (described w [2 2]))))))

(deftest tree-shows-growth-and-chop-mark
  (testing "a real tree shows its growth, and a designated tree adds a chop line"
    (let [growing {:id 1 :kind :tree :pos [2 2] :growth 0.6}
          mature  {:id 1 :kind :tree :pos [2 2] :growth 1.0}
          marked  {:id 1 :kind :tree :pos [2 2] :growth 1.0 :chop? true}]
      (is (= ["Grass 87%" "  Outdoors" "Tree" "  Growing 60%"]
             (described (world-with [] [growing]) [2 2])))
      (is (= ["Grass 87%" "  Outdoors" "Tree" "  Mature"]
             (described (world-with [] [mature]) [2 2])))
      (is (= ["Grass 87%" "  Outdoors" "Tree" "  Mature" "  Marked: chop"]
             (described (world-with [] [marked]) [2 2]))))))

(deftest a-bush-says-when-it-can-be-picked-and-berries-how-long-they-keep
  (let [lines (fn [e] (drop 2 (described (assoc (world-with [] [(assoc e :id 1)]) :clock 67500) [2 2])))
        bush  #(entity/make-flora :berry-bush [2 2] %)]
    (is (= ["Berry bush" "  Growing 40%"] (lines (bush 0.4))))
    (is (= ["Berry bush" "  Growing 80%" "  Marked: harvest"]
           (lines (assoc (bush 0.8) :chop? true)))
        "it can be picked by now, but would give less")
    (is (= ["Berry bush" "  Mature" "  Ready to harvest"] (lines (bush 1.0))))
    (is (= ["Berries x12" "  Spoils in 3 days"]
           (lines (assoc (entity/make-item :berries [2 2] 12) :spoils-at 157500))))
    (is (= "  Spoils in 1 hour" (last (lines (assoc (entity/make-item :berries [2 2]) :spoils-at 68500)))))))

(deftest people-come-first-and-by-where-they-are-drawn
  (let [w   (world-with [] [{:id 1 :kind :tree :pos [1 1]}
                            {:id 2 :kind :pawn :name "A" :pos [1 2]
                             :move {:from [1 2] :to [1 2] :elapsed 0 :cost 10}}])
        ids (fn [point] (map :id (inspect/selectable-at w [1 1] point 0.0)))]
    (is (= [2 1] (ids [1.5 1.95])) "the hair of whoever stands below the tree")
    (is (= [1] (ids [1.5 1.5])))
    (is (= [1] (ids [1.05 1.95])) "beside the head")
    (is (some #{"A"} (described w [1 1] [1.5 1.95] 0.0)) "the readout agrees")))

(deftest selectable-at-filters-and-sorts
  (testing "only selectable kinds, at the tile, sorted by id; carried items excluded"
    (let [tree    {:id 2 :kind :tree :pos [1 1]}
          pawn    {:id 1 :kind :pawn :name "A" :pos [1 1]}
          carried {:id 3 :kind :item :material :wood :pos nil :carried-by 1}
          elsewhere {:id 4 :kind :tree :pos [2 2]}
          w (world-with [] [tree pawn carried elsewhere])]
      (is (= [1 2] (map :id (inspect/selectable-at w [1 1]))))
      (is (= []    (inspect/selectable-at w [0 0])) "bare tile -> empty"))))

(deftest building-is-selectable-from-any-footprint-cell
  (testing "a multi-cell building is selectable from every cell it covers, and
            labelled by its def"
    (let [wall {:id 5 :kind :building :def :wall :pos [1 1] :size [3 1]}
          w    (world-with [] [wall])]
      (is (= [5] (map :id (inspect/selectable-at w [1 1]))) "origin cell")
      (is (= [5] (map :id (inspect/selectable-at w [3 1]))) "far footprint cell")
      (is (= []  (inspect/selectable-at w [4 1])) "just past the footprint")
      (is (= ["Grass 87%" "  Outdoors" "Stone wall"] (described w [2 1]))
          "shows as a labelled line on a covered tile"))))

(deftest a-bed-names-its-owner
  (let [bed  {:id 5 :kind :building :def :bed :state :built :pos [1 1] :size [1 2]}
        mira {:id 6 :kind :pawn :name "Mira" :pos [4 4] :own-bed 5}
        w    (world-with [] [bed mira])]
    (is (= ["Bed" "  Owner: Mira"] (drop 2 (described w [1 2]))))))

(deftest blueprint-building-labels-with-its-state
  (testing "a blueprint reads as '<Type> (blueprint)' plus a progress sub-line; a built one is one plain line"
    (let [ghost {:id 7 :kind :building :def :wall :state :blueprint :pos [2 2]}
          built {:id 8 :kind :building :def :wall :state :built     :pos [3 2]}
          w     (world-with [] [ghost built])]
      (is (= ["Grass 87%" "  Outdoors" "Stone wall (blueprint)" "  stone 0/5, built 0%"]
             (described w [2 2])))
      (is (= ["Grass 87%" "  Outdoors" "Stone wall"] (described w [3 2])))
      (is (= ["Grass 87%" "  Outdoors" "Stone wall" "  Marked: deconstruct"]
             (described (assoc-in w [:entities 8 :deconstruct?] true) [3 2]))))))

(deftest blueprint-progress-line-reflects-delivery-and-work
  (testing "the sub-line tracks delivered material and construction percent"
    (let [bp {:id 9 :kind :building :def :wall :state :blueprint :pos [1 1]
              :delivered {:stone 3} :work-done 175}                ; 3/5 stone, 175/350 work
          w  (world-with [] [bp])]
      (is (= ["Grass 87%" "  Outdoors" "Stone wall (blueprint)" "  stone 3/5, built 50%"]
             (described w [1 1]))))))

(deftest long-labels-truncate-with-ellipsis
  (testing "a label past max-line-len is cut to exactly max-line-len ending in ..."
    (let [pawn {:id 1 :kind :pawn :name (apply str (repeat 50 \X)) :pos [0 0]}
          w    (world-with [] [pawn])
          line (nth (described w [0 0]) 2)]
      (is (= inspect/max-line-len (count line)))
      (is (clojure.string/ends-with? line "...")))))

(deftest a-field-says-what-grows-there-and-what-stops-it
  (let [w     (first (zone/paint (world/initial-world {:width 4 :height 4}) :growing [0 0] [1 1]
                                 :props {:crop :rice-plant}))
        lines (fn [w growth]
                (set (described (entity/add-entity w (entity/make-flora :rice-plant [1 1] growth)) [1 1])))]
    (is (some #{"  Growing zone 1: Rice plant"} (described w [0 0])))
    (is (contains? (lines w 1.0) "  Ready to harvest"))
    (is (not (contains? (lines w 0.8) "  Ready to harvest")))
    (is (contains? (lines (roof/set-roof-in w 1 1 :thin) 0.5) "  Too dark to grow"))
    (is (contains? (lines (assoc w :clock 20000 :active-incidents [{:def :cold-snap :since 0 :until 90000}]) 0.5)
                   "  Too cold to grow"))
    (is (not-any? #(re-find #"Too" %) (lines w 0.5)))))
