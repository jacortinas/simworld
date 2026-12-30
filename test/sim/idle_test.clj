(ns sim.idle-test
  "What a colonist does between jobs: goes straight on to the next one if there is one, and
   otherwise strolls about the colony. All by running the simulation."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.calendar    :as calendar]
   [sim.entity      :as entity]
   [sim.job         :as job]
   [breakdowns.breakdowns :as breakdowns]
   [sim.pathgrid    :as pathgrid]
   [sim.simulation  :as simulation]
   [sim.tile        :as tile]
   [sim.world       :as world]))

(defn- morning [w] (assoc w :clock (* 8 calendar/ticks-per-hour)))

(defn- history
  "The worlds of the next `n` ticks."
  [w n]
  (take n (rest (iterate simulation/tick w))))

(defn- person [w] (first (entity/pawns w)))

(defn- cell-distance [[ax ay] [bx by]] (Math/hypot (- ax bx) (- ay by)))

(deftest one-job-follows-another-without-a-pause
  (let [w     (morning (world/initial-world {:width 30 :height 9}))
        w     (reduce entity/add-entity w
                      (cons (entity/make-pawn "P" [2 4])
                            (for [x [6 10 14 18]] (assoc (entity/make-tree [x 4]) :chop? true))))
        felling (take-while #(some :chop? (entity/trees %)) (history w 3000))]
    (is (< 100 (count felling) 3000) "all four come down")
    (is (every? #(= :chop (:type (:job (person %)))) felling))))

(deftest after-finding-no-way-they-stand-a-while
  (testing "with work to do elsewhere: whatever sent them on a hopeless errand could send
            them on another every tick"
    (let [w   (-> (morning (world/initial-world {:width 20 :height 9}))
                  (entity/add-entity (entity/make-pawn "P" [2 4]))
                  (entity/add-entity (assoc (entity/make-tree [6 4]) :chop? true))
                  (update :grid tile/set-tile 15 4 :wall))
          w   (job/assign w (:id (person w)) (job/go-to [15 4]) job/forced-by-player)
          ws  (history w 400)
          idle (->> ws
                    (drop-while #(:job (person %)))
                    (take-while #(nil? (:job (person %))))
                    count)]
      (is (= 125 idle)))))

(deftest a-step-begun-is-finished-whatever-happens
  (testing "somebody who breaks down in the middle of a step does not jump to the end of it"
    (let [w    (entity/add-entity (morning (world/initial-world {:width 20 :height 9}))
                                  (entity/make-pawn "P" [2 4]))
          w    (job/assign w (:id (person w)) (job/go-to [15 4]) job/forced-by-player)
          w    (first (filter #(= 3.0 (:elapsed (:move (person %)))) (history w 50)))
          step (:move (person w))
          ws   (history (breakdowns/start-break w (person w) (breakdowns/pick-break nil)) 4)]
      (is (= (map #(assoc step :elapsed %) [4.0 5.0 6.0 7.0]) (map #(:move (person %)) ws))))))

(deftest with-nothing-to-do-they-stroll-about-the-colony
  (let [fire  [20 20]
        w     (morning (world/initial-world {:width 60 :height 60}))
        w     (update w :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :water)) g
                                              (for [x (range 22 26) y (range 18 26)] [x y]))))
        w     (reduce entity/add-entity w
                      (concat [(entity/make-built :campfire fire)]
                              (for [x (range 15 19) y (range 16 24)] (entity/make-tree [x y]))
                              (for [i (range 5)] (entity/make-pawn (str i) [(+ 18 i) 27]))
                              ;; the last is having a breakdown, and strolls from where they are
                              [(assoc (entity/make-pawn "sad" [30 30])
                                      :mental-state {:id :sad-wander :rare-left 1000})]))
        ws    (history w 6000)
        idle? #(and (nil? (:job %)) (nil? (:move %)))
        spots (for [w (drop 600 ws), p (entity/pawns w) :when (idle? p)] [w p])
        waits (for [id (map :id (entity/pawns w))
                    run (->> ws
                             (map #(idle? (entity/entity % id)))
                             (partition-by identity)
                             butlast)
                    :when (first run)]
                (count run))]
    (is (every? (fn [[_ p]] (or (:mental-state p) (<= (cell-distance fire (:pos p)) 7))) spots)
        "never far from the fire")
    (is (every? (fn [[w p]] (pathgrid/standable? w (:pos p))) spots) "nor stopping in a tree")
    (is (not-any? (fn [[w p]] (= :water (tile/tile-at (:grid w) (first (:pos p)) (second (:pos p))))) spots))
    (is (every? (fn [w] (let [still (map :pos (filter idle? (entity/pawns w)))]
                          (or (empty? still) (apply distinct? still))))
                (drop 600 ws))
        "nor on top of each other")
    (is (< 60 (count waits)))
    (is (<= 61 (apply min waits) (apply max waits) 101) "with two or three seconds between strolls")
    (testing "in no hurry"
      (is (every? #(<= 25.0 (:cost (:move %) 25.0)) (mapcat entity/pawns ws))))))
