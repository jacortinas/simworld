(ns sim.roof-collapse-test
  "Roof collapse: when a holder is removed, stranded roof caves in. A thin one hurts whoever
   is under it; an overhead mountain buries its cell. Headless, like breakdowns.breakdowns-test."
  (:require
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.command       :as command]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.health        :as health]
   [sim.letters       :as letters]
   [sim.log           :as log]
   [sim.pathgrid      :as pathgrid]
   [sim.roof          :as roof]
   [sim.roof-collapse :as roof-collapse]
   [sim.roof-support  :as roof-support]
   [sim.schedule      :as schedule]
   [sim.simulation    :as simulation]
   [sim.tile          :as tile]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'pathgrid/cache nil)
    (reset! @#'roof-support/cache nil)
    (t)))

(defn- world [grid]
  {:clock 0 :grid grid :entities {} :kinds (entity/empty-kinds)
   :schedule (schedule/empty-index) :log log/empty-log :rng-seed 1 :next-entity-id 1
   :roof-grid (roof/from-grid grid)})

(defn- under-roof
  "A 9x9 map with one stranded roof tile of `kind` at [4 4] and `entities` in it, due to fall."
  [kind & entities]
  (reduce entity/add-entity
          (assoc (world (tile/make-grid 9 9))
                 :clock 30
                 :roof-grid (roof/set-roof (roof/make-roof-grid 9 9) 4 4 kind))
          entities))

(defn- fall [w] (roof-collapse/roof-collapse-system w nil))
(defn- letters-of [w] (filter #(= :roof-collapse (:def %)) (:letters w)))

(deftest a-thin-roof-comes-down-on-the-head
  (let [w (fall (under-roof :thin (entity/make-pawn "Ana" [4 4]) (entity/make-pawn "Bo" [5 4])
                            (entity/make-item :food [4 4] 3)))
        [ana bo] (entity/pawns w)]
    (is (not (roof/roofed? w 4 4)))
    (is (seq (:health ana)))
    (is (nil? (:health bo)) "next to it is safe")
    (is (= [:food] (map :def (entity/items w))) "it leaves nothing to pick up")
    (is (= [[4 4] [(:id ana)]] ((juxt :cell :crushed) (first (log/of-type w :roof/collapse)))))
    (is (empty? (:letters (fall (under-roof :thin)))) "no news where nobody was"))
  (testing "always from above, and never enough to kill the healthy at once"
    (let [hurt (for [seed (range 200)]
                 (first (entity/pawns (fall (assoc (under-roof :thin (entity/make-pawn "Ana" [4 4]))
                                                   :rng-seed seed)))))]
      (is (every? some? hurt))
      (is (= #{:head :jaw :left-eye :right-eye} (set (mapcat #(map :part (:health %)) hurt)))))))

(deftest a-cave-in-is-one-letter-naming-everybody-hit
  (let [w (-> (under-roof :thick (entity/make-pawn "Ana" [4 4]) (entity/make-pawn "Bo" [5 4]))
              (update :roof-grid roof/set-roof 5 4 :thin)
              fall)]
    (is (= 1 (count (letters-of w))))
    (is (re-find #"Ana, Bo" (letters/body (first (letters-of w)))))
    (is (= ["Bo"] (map :name (entity/pawns w))))))

(deftest a-cave-in-says-what-is-lost
  (let [w (fall (under-roof :thick (entity/make-item :wood [4 4] 75) (entity/make-built :bed [4 3])
                            (entity/make-flora :sunflower [4 4])))]
    (is (re-find #"down on wood, bed\." (letters/body (first (letters-of w)))))
    (is (= [[4 4]] (:targets (first (letters-of w))))))
  (testing "but not when nothing is"
    (is (empty? (letters-of (fall (under-roof :thick (entity/make-flora :sunflower [4 4]))))))
    (is (empty? (letters-of (fall (under-roof :thin (entity/make-item :wood [4 4] 75))))))))

(deftest who-is-bleeding-to-death-drops-everything
  (let [work   {:type :mine :target-cell [5 5] :phase :mine :state :in-progress}
        blow   (fn [seed job]
                 (first (entity/pawns (fall (assoc (under-roof :thin (assoc (entity/make-pawn "Ana" [4 4]) :job job))
                                                   :rng-seed seed)))))
        dying? #(and (health/bleeding-out? %) (not (health/downed? %)))
        hurt   (map #(blow % work) (range 60))]
    (is (some dying? hurt))
    (is (every? #(nil? (:job %)) (filter dying? hurt)))
    (is (every? #(= work (:job %)) (remove health/downed? (remove dying? hurt))) "a lesser wound can wait")
    (testing "an order stands, and a sleeper is where they should be"
      (doseq [job [(assoc work :priority :forced) {:type :sleep :phase :asleep :state :in-progress}]]
        (is (every? #(= job (:job %)) (filter dying? (map #(blow % job) (range 60)))))))))

(deftest a-mountain-buries-everything-under-it
  (let [w0  (under-roof :thick (entity/make-pawn "Ana" [4 4]) (entity/make-item :food [4 4] 3)
                        (entity/make-built :bed [4 3]) (entity/make-flora :sunflower [4 4]))
        ;; Bo is on the way to that bed in Ana's arms
        [ana bo] (entity/pawns (entity/add-entity w0 (entity/make-pawn "Bo" [4 4])))
        w   (-> (entity/add-entity w0 (entity/make-pawn "Bo" [4 4]))
                (entity/update-entity (:id ana) assoc :carrying (:id bo))
                (entity/update-entity (:id bo) assoc :carried-by (:id ana))
                fall)]
    (is (empty? (:entities w)) "nobody left, no bodies, no food, no bed, no flower")
    (is (= 2 (count (filter #(= :pawn-died (:type %)) (:events w)))))
    (is (= :collapsed-rocks (tile/tile-at (:grid w) 4 4)))
    (is (= :thick (roof/roof-at (:roof-grid w) 4 4)) "the mountain is still there")
    (is (= (:grid w) (:grid (fall w))) "and rests on what fell")))

(deftest what-fell-can-be-dug-out
  (let [w  (-> (under-roof :thick (entity/make-pawn "Ana" [2 2]))
               (assoc :storyteller {:def :none})
               fall
               (command/mark-mine [4 4] [4 4] true))
        w' (nth (iterate simulation/tick (assoc w :roof-grid (roof/make-roof-grid 9 9))) 2000)]
    (is (= #{[4 4]} (:mine-cells w)))
    (is (= :rough-stone (tile/tile-at (:grid w') 4 4)))
    (is (empty? (entity/items w')) "nothing in it is of use")))

(deftest system-throttles-to-the-30-tick-cadence
  (testing "an unsupported roof caves in only on a div-30 tick (cheap otherwise)"
    (let [w (-> (assoc (world (tile/make-grid 20 1))
                       :roof-grid (-> (roof/make-roof-grid 20 1) (roof/set-roof 15 0 :thin)))
                (entity/add-entity (entity/make-building [0 0])))]
      (is (= :thin (roof/roof-at (:roof-grid (roof-collapse/roof-collapse-system (assoc w :clock 31) nil)) 15 0))
          "off cadence: untouched")
      (is (nil? (roof/roof-at (:roof-grid (roof-collapse/roof-collapse-system (assoc w :clock 30) nil)) 15 0))
          "on a div-30 tick: caves in"))))

(deftest mining-too-wide-under-a-mountain-brings-it-down
  (testing "mine a wide gap in a roofed rock row: the middle, too far from rock, fills up again"
    (let [rock (reduce (fn [g x] (tile/set-tile g x 0 :stone)) (tile/make-grid 20 1) (range 20))
          w0   (world rock)                                   ; every cell rock + thick roof
          ;; mine [3..16] to gravel: rock holders survive only at 0-2 and 17-19
          mined (reduce (fn [g x] (tile/set-tile g x 0 :gravel)) rock (range 3 17))
          w     (fall (assoc w0 :grid mined :clock 30))]
      (is (= :collapsed-rocks (tile/tile-at (:grid w) 10 0)))
      (is (= :gravel (tile/tile-at (:grid w) 3 0)) "beside surviving rock it still stands")
      (is (= #{:thick} (set (map #(roof/roof-at (:roof-grid w) % 0) (range 20))))))))

(deftest a-supported-roof-never-collapses
  (testing "the collapse system is a no-op when every roof tile is supported"
    (let [w (-> (assoc (world (tile/make-grid 5 5))
                       :roof-grid (-> (roof/make-roof-grid 5 5) (roof/set-roof 1 0 :thin)))
                (entity/add-entity (entity/make-building [0 0])))   ; wall beside [1 0]
          w' (roof-collapse/roof-collapse-system (assoc w :clock 30) nil)]
      (is (= :thin (roof/roof-at (:roof-grid w') 1 0)) "supported roof stays put")
      (is (empty? (log/of-type w' :roof/collapse))))))
