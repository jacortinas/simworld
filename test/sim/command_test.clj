(ns sim.command-test
  "Cycle-select logic in sim.command/left-click!. Drives the real world +
   ui-state atoms (the two atoms command bridges) and restores them after."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.render.layers.mine-overlay :as mine-overlay]
   [sim.inspect :as inspect]
   [sim.world    :as world]
   [sim.ui-state :as ui]
   [sim.tools    :as tools]
   [sim.tile     :as tile]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.events   :as events]
   [sim.letters  :as letters]
   [sim.research :as research]
   [sim.command  :as command]
   [sim.zone     :as zone]))

;; Snapshot and restore both globals so tests don't leak into the live atoms.
(use-fixtures :each
  (fn [run]
    (let [w @world/world
          u @ui/ui-state]
      (try (run)
           (finally
             (reset! world/world w)
             (reset! ui/ui-state u))))))

(defn- setup!
  "Reset the world to a 5x5 grass grid holding `entities` (by id) and clear
   the selection."
  [entities]
  (reset! world/world
          (entity/reindex-kinds
           {:clock 0
            :grid (tile/make-grid 5 5 :grass)
            :entities (into {} (map (juxt :id identity)) entities)
            :events [] :log []}))
  (ui/select! nil))

(deftest cycle-advances-and-wraps
  (testing "repeated clicks on one tile advance through people first, then the rest, wrapping"
    (let [tree {:id 1 :kind :tree :pos [3 3]}
          pawn {:id 2 :kind :pawn :name "Dave" :pos [3 3]}]
      (setup! [tree pawn])
      (command/left-click! 3 3)
      (is (= 2 (ui/selected)) "first click -> the person")
      (command/left-click! 3 3)
      (is (= 1 (ui/selected)) "second click -> the tree")
      (command/left-click! 3 3)
      (is (= 2 (ui/selected)) "third click wraps to the first"))))

(deftest a-click-takes-whoever-is-drawn-there
  (let [walker {:id 2 :kind :pawn :name "Dave" :pos [3 3]
                :move {:from [2 3] :to [3 3] :elapsed 1 :cost 10}}]
    (setup! [walker])
    (command/left-click! 3 3 [3.6 3.5] 0.0)
    (is (nil? (ui/selected)) "the cell they are only on their way to")
    (command/left-click! 2 3 [2.6 3.5] 0.0)
    (is (= 2 (ui/selected)) "where they are seen")
    (command/left-click! 2 3 [2.2 3.5] 0.0)
    (is (nil? (ui/selected)) "beside them")
    (command/left-click! 2 3 [2.2 3.5] 0.1)
    (is (= 2 (ui/selected)) "but close enough from far away")))

(deftest empty-tile-clears
  (testing "clicking a tile with no selectable entities clears the selection"
    (let [pawn {:id 2 :kind :pawn :name "Dave" :pos [3 3]}]
      (setup! [pawn])
      (command/left-click! 3 3)
      (is (= 2 (ui/selected)))
      (command/left-click! 0 0)
      (is (nil? (ui/selected)) "empty tile -> nil"))))

(deftest different-tile-selects-its-first
  (testing "clicking a different populated tile selects that tile's first entity"
    (let [a {:id 5 :kind :tree :pos [1 1]}
          b {:id 9 :kind :tree :pos [2 2]}]
      (setup! [a b])
      (command/left-click! 1 1)
      (is (= 5 (ui/selected)))
      (command/left-click! 2 2)
      (is (= 9 (ui/selected)) "new tile starts at its first, not a cycle"))))

(deftest single-entity-tile-stays-selected
  (testing "repeated clicks on a one-entity tile re-select it (mod 1 = idempotent)"
    (let [pawn {:id 3 :kind :pawn :name "Solo" :pos [4 4]}]
      (setup! [pawn])
      (command/left-click! 4 4)
      (is (= 3 (ui/selected)) "first click selects it")
      (command/left-click! 4 4)
      (is (= 3 (ui/selected)) "second click re-selects the same id (wrap of a 1-elem list)"))))

(deftest right-click-orders-a-selected-pawn
  (testing "right-clicking a passable tile with a pawn selected assigns a go-to job"
    (let [pawn {:id 2 :kind :pawn :name "Dave" :pos [3 3] :move-ticks 6.5
                :job nil :carrying nil}]
      (setup! [pawn])
      (command/left-click! 3 3)                 ; select the pawn
      (is (= 2 (ui/selected)))
      (command/right-click! 4 4)                ; order a move to a passable tile
      (is (= :go-to (:type (:job (get-in @world/world [:entities 2]))))
          "pawn receives a go-to job"))))

(deftest somebody-breaking-down-takes-no-orders
  (setup! [{:id 2 :kind :pawn :name "Dave" :pos [3 3] :job nil
            :mental-state {:id :sad-wander :age 0}}])
  (ui/select! 2)
  (command/right-click! 4 4)
  (is (nil? (:job (get-in @world/world [:entities 2]))))
  (is (= 2 (ui/selected)) "but stays selected"))

(deftest nor-does-somebody-who-is-down
  (testing "who would give up the bed they lie in to somebody else, for an order they cannot follow"
    (let [lying {:type :downed :state :in-progress :bed-id 7}]
      (setup! [{:id 2 :kind :pawn :name "Dave" :pos [3 3] :blood 0.2 :job lying}])
      (ui/select! 2)
      (command/right-click! 4 4)
      (is (= lying (:job (get-in @world/world [:entities 2])))))))

(deftest right-click-ignores-a-selected-non-pawn
  (testing "right-clicking with a tree selected does NOT stamp a job on the tree"
    (let [tree {:id 1 :kind :tree :pos [3 3]}]
      (setup! [tree])
      (command/left-click! 3 3)                 ; select the tree
      (is (= 1 (ui/selected)))
      (command/right-click! 4 4)                ; attempt an order
      (is (nil? (:job (get-in @world/world [:entities 1])))
          "tree must not receive a job")
      (is (empty? (filter #(= :job/assigned (:type %)) (:log @world/world)))
          "and no false :job/assigned log entry is written")
      (is (nil? (ui/selected)) "nobody to order, so the click deselects"))))

(deftest right-click-steps-back-to-the-default-view
  (setup! [{:id 1 :kind :tree :pos [3 3]}])
  (swap! ui/ui-state assoc :mode :build/wall :drag {:start [0 0] :current [1 1]}
         :selected 1 :build-menu-open :structure :architect-open? true)
  (let [view  #(select-keys @ui/ui-state [:mode :drag :selected :build-menu-open :architect-open?])
        after (fn [] (command/right-click! 4 4) (view))]
    (is (= {:mode :select :drag nil :selected 1 :build-menu-open :structure :architect-open? true}
           (after)) "first the armed tool")
    (is (nil? (:selected (after))) "then the selection")
    (is (nil? (:build-menu-open (after))) "then the open category")
    (is (false? (:architect-open? (after))) "then the build menu")
    (is (= (view) (after)) "and at the default view it does nothing")))

(deftest right-click-with-a-tool-armed-never-orders-the-pawn
  (setup! [{:id 2 :kind :pawn :name "Dave" :pos [3 3] :job nil}])
  (ui/select! 2)
  (ui/set-mode! :mine)
  (command/right-click! 4 4)
  (is (= :select (ui/mode)))
  (is (= 2 (ui/selected)) "still selected, ready for the next order")
  (is (nil? (:job (get-in @world/world [:entities 2])))))

(deftest a-refused-order-keeps-the-pawn-selected
  (setup! [{:id 2 :kind :pawn :name "Dave" :pos [3 3] :job nil}])
  (ui/select! 2)
  (command/right-click! 99 99)
  (is (= 2 (ui/selected))))

(deftest can-build-allows-open-passable-cells
  (let [w {:grid (tile/make-grid 3 3) :entities {} :kinds (entity/empty-kinds)}]
    (is (command/can-build? w [1 1]))))

(deftest can-build-rejects-impassable-and-oob
  (let [w {:grid (tile/set-tile (tile/make-grid 3 3) 1 1 :wall)
           :entities {} :kinds (entity/empty-kinds)}]
    (is (not (command/can-build? w [1 1])) "impassable terrain")
    (is (not (command/can-build? w [5 5])) "out of bounds")))

(deftest can-build-rejects-occupied-and-built
  (let [w (-> {:grid (tile/make-grid 3 3) :entities {} :kinds (entity/empty-kinds)}
              (entity/add-entity (entity/make-pawn "p" [0 0]))
              (entity/add-entity (entity/make-building [2 2])))]
    (is (not (command/can-build? w [0 0])) "pawn occupies the cell")
    (is (not (command/can-build? w [2 2])) "already a building")))

(defn- learn! [& nodes]
  (doseq [n nodes] (swap! world/world research/finish n)))

(deftest nothing-is-built-before-it-is-understood
  (world/reset-world!)
  (let [built #(mapv :def (entity/buildings @world/world))]
    (command/build-wall! 3 3)
    (command/build-line! :wall [2 2] [5 2])
    (command/build! :bed 7 7)
    (is (= [] (built)) "neither stone walls nor beds")
    (is (not (command/can-place? @world/world :wall [3 3])))
    (command/build-line! :wood-wall [2 2] [2 2])
    (command/build! :research-bench 5 5)
    (is (= [:wood-wall :research-bench] (built)) "known from the start")
    (learn! :stonework)
    (command/build-wall! 3 3)
    (command/build! :bed 7 7)
    (is (= [:wood-wall :research-bench :wall] (built)) "stone now, beds still not")))

(deftest a-big-building-needs-its-whole-footprint
  (world/reset-world!)
  (learn! :carpentry)
  (command/build! :research-bench 5 5)                    ; 2 wide: [5 5] [6 5]
  (is (command/can-build? @world/world [6 4]) "the origin of a bed here is free")
  (is (not (command/can-place? @world/world :bed [6 4])) "but not its foot, on the bench")
  (command/build! :bed 6 4)
  (command/build! :bed 7 4)                               ; 2 tall: [7 4] [7 5]
  (is (= [[:research-bench [5 5] [2 1]] [:bed [7 4] [1 2]]]
         (mapv (juxt :def :pos :size) (entity/buildings @world/world)))))

(deftest choosing-research-toggles
  (world/reset-world!)
  (command/toggle-research! :stonework)
  (is (= :stonework (research/current @world/world)))
  (command/toggle-research! :carpentry)
  (is (= :carpentry (research/current @world/world)))
  (command/toggle-research! :carpentry)
  (is (nil? (research/current @world/world))))

(deftest build-and-deconstruct-wall-mutate-the-world
  (world/reset-world!)
  (learn! :stonework)
  (command/build-wall! 3 3)
  (let [b (first (entity/buildings @world/world))]
    (is (= 1 (count (entity/buildings @world/world))) "a wall designation placed")
    (is (entity/blueprint? b) "placement now designates a BLUEPRINT, not an instant wall")
    (is (= :wall (:def b)))
    (is (not (contains? b :blocks-path?)) "the ghost does not block paths until built"))
  (command/deconstruct-building! 3 3)
  (is (zero? (count (entity/buildings @world/world))) "deconstruct cancels the designation"))

(deftest a-blueprint-goes-at-once-and-a-building-is-marked
  (let [scene (fn [building]
                (world/reset-world!)
                (swap! world/world entity/add-entity building)
                (command/deconstruct-building! 3 3)
                [(map :deconstruct? (entity/buildings @world/world))
                 (map (juxt :def :count) (entity/items @world/world))])]
    (is (= [[] [[:wood 25]]] (scene (assoc (entity/make-blueprint :bed [3 3]) :delivered {:wood 25})))
        "with all that was brought to it, as one stack")
    (is (= [[true] []] (scene (entity/make-building [3 3]))))
    ((:on-click (tools/tool :deconstruct)) 3 3 true)
    (is (= [nil] (map :deconstruct? (entity/buildings @world/world))) "a shift-click takes the mark off")))

(deftest line-span-clamps-a-drag-to-a-line
  (is (= [[2 5] [3 1]] (command/line-span [2 5] [4 5])) "horizontal drag -> n-wide line")
  (is (= [[2 5] [1 3]] (command/line-span [2 5] [2 7])) "vertical drag -> n-tall line")
  (is (= [[2 5] [1 1]] (command/line-span [2 5] [2 5])) "a click -> 1x1")
  (is (= [[1 5] [3 1]] (command/line-span [3 5] [1 5])) "origin is the min corner"))

(deftest can-build-checks-the-whole-footprint
  (let [w {:grid (tile/set-tile (tile/make-grid 5 5) 3 1 :wall)
           :entities {} :kinds (entity/empty-kinds)}]
    (is (command/can-build? w [1 1] [2 1]) "a clear 2-wide span is buildable")
    (is (not (command/can-build? w [2 1] [2 1])) "a span hitting the wall at [3 1] is not")))

(deftest build-span-places-one-sized-door
  (world/reset-world!)
  (command/build-span! :door [3 3] [5 3])                 ; 3-wide horizontal gate
  (let [doors (entity/buildings @world/world)
        d     (first doors)]
    (is (= 1 (count doors)) "one door entity spans the whole gate")
    (is (entity/blueprint? d) "the gate is designated as a blueprint")
    (is (= [3 3] (:pos d)) "origin at the min corner")
    (is (= [3 1] (:size d)) "size = the dragged line")
    (is (= :door (:def d)))
    (testing "and deconstruct-span removes it from any of its cells"
      (command/deconstruct-span! [5 3] [5 3])            ; click the far gate cell
      (is (zero? (count (entity/buildings @world/world)))))))

(deftest build-and-deconstruct-door-mutate-the-world
  (world/reset-world!)
  (command/build-door! 3 3)
  (let [d (first (entity/buildings @world/world))]
    (is (= 1 (count (entity/buildings @world/world))) "door designation placed")
    (is (= :door (:def d)) "the designated building is a door")
    (is (entity/blueprint? d) "it is a blueprint, not a built door")
    (is (not (contains? d :portal?)) "a ghost is not yet a region portal")
    (is (not (contains? d :open-ticks)) "and not yet a timed door"))
  ;; the shared deconstruct cancels a door designation just like a wall
  (command/deconstruct-building! 3 3)
  (is (zero? (count (entity/buildings @world/world))) "door designation removed"))

(deftest build-line-places-one-blueprint-per-cell
  (testing "dragging walls paints a line of independent 1x1 wall blueprints"
    (world/reset-world!)
    (learn! :stonework)
    (command/build-line! :wall [2 2] [5 2])                 ; a 4-wide horizontal line
    (let [bps (entity/blueprints @world/world)]
      (is (= 4 (count bps)) "one blueprint per cell of the line")
      (is (every? #(= :wall (:def %)) bps))
      (is (every? entity/blueprint? bps))
      (is (every? #(= [1 1] (:size % [1 1])) bps) "each is 1x1, not one sized entity")
      (is (= #{[2 2] [3 2] [4 2] [5 2]} (set (map :pos bps))) "covers the dragged line"))))

(deftest build-line-skips-unbuildable-cells
  (testing "a drag fills the buildable cells and silently skips the rest"
    (world/reset-world!)
    (learn! :stonework)
    (swap! world/world entity/add-entity (entity/make-pawn "blocker" [3 2]))  ; occupies [3 2]
    (command/build-line! :wall [2 2] [5 2])
    (is (= #{[2 2] [4 2] [5 2]} (set (map :pos (entity/blueprints @world/world))))
        "the occupied cell is skipped; the rest are placed")))

(deftest build-wood-wall-line-places-wood-blueprints
  (testing "the wood-wall tool paints wood-wall blueprints whose bill is WOOD,
            the sink that closes the chop loop"
    (world/reset-world!)
    (command/build-line! :wood-wall [2 2] [4 2])
    (let [bps (entity/blueprints @world/world)]
      (is (= 3 (count bps)) "one blueprint per cell")
      (is (every? #(= :wood-wall (:def %)) bps))
      (is (every? #(= {:wood 5} (:cost (defs/thing (:def %)))) bps) "the material bill is wood"))))

(deftest build-campfire-places-a-blueprint-that-does-not-glow-yet
  (testing "a campfire is designated like any structure: a wood-billed blueprint,
            and only the BUILT form emits light"
    (world/reset-world!)
    (command/build-campfire! 3 3)
    (let [bps (entity/blueprints @world/world)]
      (is (= 1 (count bps)))
      (is (= :campfire (:def (first bps))))
      (is (= {:wood 20} (:cost (defs/thing :campfire))))
      (is (nil? (:light (first bps)))
          "the :light key is content read at USE time, never stamped on the instance"))))

(deftest designate-chop-marks-trees-in-the-rect
  (testing "the chop marquee marks trees inside it (:chop?), leaves trees outside
            it, and the shift-cancel twin clears the marks"
    (world/reset-world!)
    (swap! world/world #(-> %
                            (entity/add-entity (entity/make-tree [3 3]))
                            (entity/add-entity (entity/make-tree [4 4]))
                            (entity/add-entity (entity/make-tree [5 5] 0.4))
                            (entity/add-entity (entity/make-tree [9 9]))))
    (command/designate-chop! [2 2] [5 5])
    (let [marked (set (map :pos (filter :chop? (entity/trees @world/world))))]
      (is (= #{[3 3] [4 4]} marked) "only trees in the rect are marked, and no sapling")
      (is (not (contains? marked [9 9])) "a tree outside the rect is untouched"))
    (command/cancel-chop! [2 2] [5 5])
    (is (not-any? :chop? (entity/trees @world/world)) "shift-cancel clears the marks")))

(deftest painting-a-harvest-leaves-the-trees-alone
  (let [w      (reduce entity/add-entity (world/initial-world {:width 12 :height 12})
                       [(entity/make-tree [3 3])
                        (entity/make-flora :berry-bush [4 3] 0.7)
                        (entity/make-flora :berry-bush [5 3] 0.6)     ; nothing on it yet
                        (entity/make-flora :sunflower [6 3])])
        marked (fn [w] (set (map :pos (filter :chop? (entity/trees w)))))
        paint  (fn [w order on?] (command/mark-plants w order [0 0] [9 9] on?))]
    (is (= #{[4 3]} (marked (paint w :harvest true))))
    (is (= #{[3 3]} (marked (paint w :chop true))) "and chopping leaves the bushes")
    (is (= #{[3 3]} (marked (-> w (paint :harvest true) (paint :chop true) (paint :harvest false))))
        "each is called off on its own")))

(deftest designate-mine-marks-only-rock-cells
  (testing "the mine marquee marks ROCK cells inside it, ignores non-rock, and the
            shift-cancel twin clears them"
    (world/reset-world!)
    (swap! world/world update :grid #(-> % (tile/set-tile 3 3 :stone) (tile/set-tile 4 4 :stone)))
    (command/designate-mine! [2 2] [5 5])     ; rect covers [3 3] [4 4] rock + grass cells
    (is (= #{[3 3] [4 4]} (:mine-cells @world/world)) "only rock cells in the rect are marked")
    (command/cancel-mine! [2 2] [5 5])
    (is (empty? (:mine-cells @world/world)) "shift-cancel clears the marks")))

(deftest a-dig-plan-does-not-tell-what-is-in-the-mountain
  (let [rock  (fn [g cells] (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) g cells))
        block (for [x (range 2 9) y (range 2 9)] [x y])
        cave  #{[5 5] [5 6]}
        w     (update (world/initial-world {:width 40 :height 40}) :grid rock (remove cave block))
        plan  (command/mark-mine w [0 0] [9 9] true)
        shown #(set (mine-overlay/marked-cells %))]
    (is (= (set block) (shown plan)) "no hole where the cave is")
    (testing "until somebody breaks in: then there is nothing left to mine there"
      (let [in (update plan :grid #(reduce (fn [g y] (tile/set-tile g 5 y :dirt)) % (range 2 5)))]
        (is (= (set (remove (into cave [[5 2] [5 3] [5 4]]) block)) (shown in)))
        (is (not-any? #{"  Marked: mine"} (inspect/describe-tile in [5 5])))))
    (is (empty? (:mine-cells (command/mark-mine plan [0 0] [9 9] false))))))

(deftest cycle-work-priority-advances-a-pawns-priority
  (testing "clicking a Work-tab cell cycles that pawn's priority for a work type"
    (world/reset-world!)
    (let [pid (:id (world/spawn-pawn! "P" [1 1]))]
      (command/cycle-work-priority! pid :build)        ; default (absent, =3) -> 4
      (is (= 4 (get-in (entity/entity @world/world pid) [:work-priorities :build])))
      (command/cycle-work-priority! pid :build)        ; 4 -> off
      (is (= 0 (get-in (entity/entity @world/world pid) [:work-priorities :build])))
      (command/cycle-work-priority! pid :build)        ; off -> 1
      (is (= 1 (get-in (entity/entity @world/world pid) [:work-priorities :build]))))))

(deftest answering-a-wanderer-closes-the-letter
  (doseq [[answer! people] [[command/accept-joiner! 1] [command/reject-joiner! 0]]]
    (reset! world/world (events/handle (world/initial-world {})
                                       {:type :incident :incident :wanderer-joins}))
    (let [id (:id (first (letters/letters @world/world)))]
      (ui/set-open-letter! id)
      (answer! id)
      (is (nil? (ui/open-letter)))
      (is (nil? (letters/by-id @world/world id)))
      (is (= people (count (entity/pawns @world/world)))))))

;; --- zones ------------------------------------------------------------------

(defn- farmland!
  "An empty 12x12 world, in which the colony knows how to farm unless told otherwise."
  [& {:keys [known?] :or {known? true}}]
  (reset! world/world (cond-> (world/initial-world {:width 12 :height 12})
                        known? (assoc-in [:research :done] #{:planting})))
  (ui/select! nil))

(deftest a-click-reaches-the-zone-under-what-stands-in-it
  (farmland!)
  (command/commit-stockpile! [2 2] [4 4])
  (swap! world/world entity/add-entity (entity/make-pawn "Ann" [3 3]))
  (let [pawn (first (entity/pawns @world/world))]
    (ui/select! nil)
    (command/left-click! 3 3)
    (is (= [(:id pawn) nil] [(ui/selected) (ui/selected-zone)]) "who stands there first")
    (command/left-click! 3 3)
    (is (= [nil 1] [(ui/selected) (ui/selected-zone)]) "then the ground")
    (command/left-click! 3 3)
    (is (= [(:id pawn) nil] [(ui/selected) (ui/selected-zone)]))
    (command/left-click! 4 4)
    (is (= 1 (ui/selected-zone)))
    (command/left-click! 9 9)
    (is (= [nil nil] [(ui/selected) (ui/selected-zone)]))))

(deftest a-field-is-painted-chosen-and-taken-away
  (farmland!)
  (let [field #(first (zone/zones @world/world :growing))]
    (command/commit-growing! [2 2] [4 4])
    (is (= [:potato-plant 9] [(:crop (field)) (count (:cells (field)))]))
    (is (= (:id (field)) (ui/selected-zone)) "its pane opens, for the crop to be chosen")
    (command/grow! (:id (field)) :rice-plant)
    (is (= :rice-plant (:crop (field))))
    (command/commit-growing! [5 2] [5 4])
    (is (= [:rice-plant 12] [(:crop (field)) (count (:cells (field)))]) "the next stroke adds to it")
    (command/toggle-field! (:id (field)) :sow?)
    (is (false? (:sow? (field))))
    (command/toggle-field! (:id (field)) :sow?)
    (is (true? (:sow? (field))))
    (testing "with the tool in hand, a click on a zone selects it"
      (ui/select! nil)
      (command/commit-growing! [3 3] [3 3])
      (is (= (:id (field)) (ui/selected-zone))))
    (testing "erasing goes by kind"
      (command/erase-zone! :stockpile [0 0] [11 11])
      (is (= 12 (count (:cells (field)))))
      (command/erase-zone! :growing [5 0] [5 11])
      (is (= 9 (count (:cells (field))))))
    (testing "a wall takes its cell out of the field, a campfire does not"
      (swap! world/world update-in [:research :done] conj :stonework)
      (command/build! :campfire 2 2)
      (is (= 9 (count (:cells (field)))))
      (command/build-wall! 4 4)
      (is (= 8 (count (:cells (field)))))
      (command/build-line! :wall [3 2] [3 4])
      (is (= [3 2] (map (comp count :cells) (zone/zones @world/world :growing))) "and may cut it in two")
      (command/erase-zone! :growing [4 2] [4 4]))
    (testing "painting away from the selected zone starts another, even beside a third"
      (command/commit-growing! [8 8] [9 9])
      (command/commit-growing! [1 2] [1 4])
      (is (= [3 4 3] (map (comp count :cells) (zone/zones @world/world :growing))))
      (command/erase-zone! :growing [1 2] [1 4])
      (is (nil? (ui/selected-zone)) "and nothing is selected once that is erased")
      (command/erase-zone! :growing [8 8] [9 9]))
    (command/delete-zone! (:id (field)))
    (is (nil? (field)))
    (is (nil? (ui/selected-zone)))))

(deftest nobody-farms-before-they-know-how
  (farmland! :known? false)
  (command/commit-growing! [2 2] [4 4])
  (is (empty? (zone/zones @world/world)))
  (is (nil? (ui/selected-zone)))
  (testing "nor can a field be given a crop they do not know"
    (reset! world/world (first (zone/paint @world/world :growing [2 2] [4 4] :props {:crop :rice-plant})))
    (command/grow! 1 :corn-plant)
    (is (= :rice-plant (:crop (first (zone/zones @world/world)))))))
