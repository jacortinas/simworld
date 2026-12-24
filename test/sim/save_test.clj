(ns sim.save-test
  "sim.save freezes the world to nippy and thaws it back. The DERIVED :schedule,
   :kinds and :item-cells indexes are stripped on save and rebuilt on load; everything else
   round-trips, INCLUDING the :next-entity-id counter, which is now plain world
   state (mint-at-add) rather than a process-global atom. These tests assert data
   fidelity, that the derived indexes rebuild, and that the id counter round-trips
   (with an old-save back-compat default).

   Headless: no GL, no clock thread, just the pure world map through nippy."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity   :as entity]
   [sim.research :as research]
   [sim.save     :as save]
   [sim.world    :as world]
   [sim.zone     :as zone]))

(defn- temp-dir
  "A unique scratch dir per save so concurrent/repeated runs never collide."
  []
  (str (System/getProperty "java.io.tmpdir") "/sim-save-test-" (System/nanoTime)))

(deftest round-trips-world-data
  (testing "every saved (non-derived) key thaws back unchanged"
    (let [w (-> (world/initial-world {:width 10 :height 10})
                (entity/add-entity (entity/make-pawn "Ada" [1 1]))
                (entity/add-entity (entity/make-item :wood [2 2]))
                (zone/add-stockpile [0 0] [2 0])
                (zone/paint :growing [0 4] [2 5] :props {:crop :rice-plant :sow? false})
                first)]
      (binding [save/*save-dir* (temp-dir)]
        (save/save! w "rt")
        (let [loaded (save/load! "rt")]
          (is (= (dissoc w :schedule :kinds) (dissoc loaded :schedule :kinds))
              "all non-derived state is byte-identical across the round-trip")
          (is (some? (:schedule loaded))
              "the derived schedule index is rebuilt on load, not read from disk")
          (is (some? (:kinds loaded))
              "the derived kinds index is rebuilt on load, not read from disk")
          (is (= (:kinds w) (:kinds loaded))
              "the rebuilt kinds index matches the incrementally-maintained one")
          (is (= {[2 2] #{2}} (:item-cells w) (:item-cells loaded))
              "and so does the index of what lies where"))))))

(deftest id-counter-round-trips
  (testing "the entity id counter rides the save; no process-global atom to reseed"
    (let [w      (-> (world/initial-world {:width 10 :height 10})
                     (entity/add-entity (entity/make-pawn "Ada" [1 1]))
                     (entity/add-entity (entity/make-pawn "Bel" [2 2])))
          max-id (entity/max-entity-id w)]
      (binding [save/*save-dir* (temp-dir)]
        (save/save! w "ids")
        (let [loaded (save/load! "ids")]
          (is (= (:next-entity-id w) (:next-entity-id loaded))
              "the counter round-trips as plain world state")
          (is (> (:next-entity-id loaded) max-id)
              "the counter sits past every loaded id, so the next mint cannot collide")
          (let [[_ minted] (entity/spawn loaded (entity/make-pawn "Cyd" [3 3]))]
            (is (> (:id minted) max-id)
                "the next minted entity gets a fresh id, no collision with a loaded one")))))))

(deftest old-save-without-counter-key-gets-default
  (testing "a save lacking :next-entity-id (pre-counter shape) loads with the counter past max id"
    (let [w      (-> (world/initial-world {:width 8 :height 8})
                     (entity/add-entity (entity/make-pawn "Ada" [1 1]))
                     (entity/add-entity (entity/make-pawn "Bel" [2 2]))
                     (dissoc :next-entity-id))   ; simulate an old save shape
          max-id (entity/max-entity-id w)]
      (binding [save/*save-dir* (temp-dir)]
        (save/save! w "old")
        (let [loaded (save/load! "old")]
          (is (= (inc max-id) (:next-entity-id loaded))
              "absent key defaults to (inc max-entity-id) on load"))))))

(deftest old-save-without-research-keeps-its-stone-walls
  (testing "a colony from before research and sleep is not locked out of what it was
            building, and its worn-out colonists do not all collapse on the first tick"
    (let [w (-> (world/initial-world {:width 8 :height 8})
                (entity/add-entity (assoc-in (entity/make-pawn "Ada" [1 1]) [:needs :rest] 0.0))
                (dissoc :research))]
      (binding [save/*save-dir* (temp-dir)]
        (save/save! w "before-research")
        (let [loaded (save/load! "before-research")]
          (is (nil? (research/locked-by loaded :wall)))
          (is (= :carpentry (research/locked-by loaded :bed)))
          (is (= 1.0 (get-in (first (entity/pawns loaded)) [:needs :rest]))))
        (testing "a newer save is left alone"
          (save/save! (-> w (assoc :research (assoc research/empty-state :points {:carpentry 12.5}))) "new")
          (let [loaded (save/load! "new")]
            (is (= 12.5 (research/points loaded :carpentry)))
            (is (= :stonework (research/locked-by loaded :wall)))
            (is (= 0.0 (get-in (first (entity/pawns loaded)) [:needs :rest])))))))))
