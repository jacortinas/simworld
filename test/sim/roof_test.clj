(ns sim.roof-test
  "The roof grid: the per-cell overhead layer that decides indoors/outdoors. The
   load-bearing test is `roof-survives-mining`: roof state must DIVERGE from
   terrain (a mined-out mountain stays roofed), which is exactly why roofs are
   stored, not derived. Pure/headless, like sim.fog / sim.rooms."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs :as defs]
   [sim.roof :as roof]
   [sim.tile :as tile]))

;; from-grid / opaque? read terrain defs; reload bundled defs each test so a
;; sibling ns can't leave the registry partial (mirrors sim.fog-test).
(use-fixtures :each (fn [t] (defs/load!) (t)))

(deftest make-roof-grid-is-all-open
  (testing "a fresh roof grid is entirely nil (open sky), sized like the terrain grid"
    (let [rg (roof/make-roof-grid 4 3)]
      (is (= 4 (:width rg)))
      (is (= 3 (:height rg)))
      (is (= 12 (count (:cells rg))))
      (is (every? nil? (:cells rg))))))

(deftest from-grid-seeds-thick-over-rock
  (testing ":thick roof lands over opaque rock (:stone), nil over open terrain"
    (let [grid (-> (tile/make-grid 3 1 :grass)
                   (tile/set-tile 1 0 :stone))   ; one rock cell in the middle
          rg   (roof/from-grid grid)]
      (is (nil?    (roof/roof-at rg 0 0)) "grass -> open sky")
      (is (= :thick (roof/roof-at rg 1 0)) "rock -> overhead mountain")
      (is (nil?    (roof/roof-at rg 2 0)) "grass -> open sky"))))

(deftest roof-at-and-set-roof-round-trip
  (testing "set-roof writes a cell; out-of-bounds reads are nil and writes are no-ops"
    (let [rg (-> (roof/make-roof-grid 3 3)
                 (roof/set-roof 1 1 :thin))]
      (is (= :thin (roof/roof-at rg 1 1)))
      (is (nil? (roof/roof-at rg 0 0)) "untouched cell stays open")
      (is (nil? (roof/roof-at rg -1 0)) "out of bounds reads nil")
      (is (= rg (roof/set-roof rg 9 9 :thick)) "out-of-bounds write is ignored"))))

(deftest indoors-outdoors-over-a-world
  (testing "roofed -> indoors; open in-bounds -> outdoors; out of bounds -> neither"
    (let [world {:grid      (tile/make-grid 3 1 :grass)
                 :roof-grid (-> (roof/make-roof-grid 3 1)
                                (roof/set-roof 0 0 :thick))}]
      (is (roof/indoors?  world 0 0))
      (is (roof/roofed?   world 0 0))
      (is (roof/outdoors? world 1 0))
      (is (not (roof/indoors?  world 1 0)))
      (is (not (roof/outdoors? world 5 0)) "out of bounds is not outdoors (no cell)"))))

(deftest roofed-degrades-without-a-grid
  (testing "a world with no :roof-grid reads as all-open (pre-roof world/save)"
    (let [world {:grid (tile/make-grid 2 2 :grass)}]
      (is (not (roof/roofed? world 0 0)))
      (is (not (roof/indoors? world 0 0))))))

(deftest set-roof-in-threads-the-world
  (testing "set-roof-in mutates the world's roof grid in place"
    (let [w  {:grid (tile/make-grid 2 2 :grass) :roof-grid (roof/make-roof-grid 2 2)}
          w' (roof/set-roof-in w 1 0 :thin)]
      (is (= :thin (roof/roof-at (:roof-grid w') 1 0)))
      (is (roof/indoors? w' 1 0)))))

(deftest ensure-grid-defaults-from-terrain-and-is-idempotent
  (testing "ensure-grid seeds :thick from rock when absent, and leaves an existing grid"
    (let [grid (-> (tile/make-grid 2 1 :grass) (tile/set-tile 0 0 :stone))
          w0   {:grid grid}
          w1   (roof/ensure-grid w0)]
      (is (= :thick (roof/roof-at (:roof-grid w1) 0 0)) "seeded over rock")
      (is (nil? (roof/roof-at (:roof-grid w1) 1 0)))
      (is (identical? (:roof-grid w1) (:roof-grid (roof/ensure-grid w1)))
          "idempotent: an existing roof grid is left untouched"))))

(deftest roof-survives-mining
  (testing "THE invariant: mining rock to floor leaves the thick roof overhead, so a
            dug-out mountain interior stays INDOORS. Roof state diverges from terrain;
            this is why roofs are stored, not derived from the grid."
    (let [grid0 (-> (tile/make-grid 1 1 :grass) (tile/set-tile 0 0 :stone))
          w0    {:grid grid0 :roof-grid (roof/from-grid grid0)}]
      (is (= :thick (roof/roof-at (:roof-grid w0) 0 0)) "rock starts thick-roofed")
      (is (roof/indoors? w0 0 0))
      ;; mine it out: terrain becomes a passable floor, but the roof is untouched
      (let [w1 (assoc w0 :grid (tile/set-tile grid0 0 0 :gravel))]
        (is (tile/passable? (tile/tile-at (:grid w1) 0 0)) "now a walkable floor")
        (is (= :thick (roof/roof-at (:roof-grid w1) 0 0)) "roof PERSISTS over the dug-out cell")
        (is (roof/indoors? w1 0 0) "still indoors -- a roofed mountain interior")))))
