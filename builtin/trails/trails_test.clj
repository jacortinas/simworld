(ns trails.trails-test
  "Grass that wears down where people walk, heals, and is good for nothing."
  (:require
   [clojure.test     :refer [deftest is testing]]
   [sim.calendar     :as calendar]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.job          :as job]
   [sim.movement     :as movement]
   [sim.pathgrid     :as pathgrid]
   [sim.simulation   :as simulation]
   [sim.systems]
   [sim.tile         :as tile]
   [trails.trails       :as trails]
   [sim.world        :as world]))

(def ^:private day (long calendar/ticks-per-day))

(defn- meadow [] (assoc (world/initial-world {:width 20 :height 10}) :clock 1000))

(defn- treads
  "`w` after somebody has begun `n` steps on to `cell`, all in one tick of the day."
  [w cell n]
  (let [w    (entity/add-entity w (assoc (entity/make-pawn "Ana" cell)
                                         :move {:from [0 0] :to cell :elapsed 0.3 :cost 10}))]
    (nth (iterate #(trails/wear-down % (movement/walkers %)) w) n)))

(defn- later [w days] (update w :clock + (long (* (double days) day))))

(deftest a-walk-wears-every-cell-once
  (let [w     (entity/add-entity (meadow) (assoc (entity/make-pawn "Ana" [2 5]) :needs {:food 1.0 :rest 1.0 :recreation 1.0}))
        id    (:id (first (entity/pawns w)))
        there (first (filter #(= [9 5] (:pos (entity/entity % id)))
                             (iterate simulation/tick (job/assign w id (assoc (job/go-to [9 5]) :priority :forced :source :player)))))]
    (is (= (set (for [x (range 3 10)] [x 5])) (set (keys (:trails there)))))
    (is (every? #(< 0.99 (double %) 1.01) (map first (vals (:trails there)))))))

(deftest it-takes-many-steps-to-show-and-gets-no-worse-than-bare
  (let [at (fn [n] (trails/worn (treads (meadow) [5 5] n) [5 5]))]
    (is (zero? (at 3)))
    (is (< 0.0 (at 12) (at 25) 1.0))
    (is (= 1.0 (at 40) (at 400)))))

(deftest grass-grows-back-and-the-trail-is-forgotten
  (let [w     (treads (meadow) [5 5] 400)
        looks (map #(trails/worn (later w %) [5 5]) [0 2 5 10 17])]
    (is (apply > looks))
    (is (zero? (double (last looks))) "gone in 17 days, however busy it was")
    (let [none (update w :entities empty)
          at   (fn [days] (:trails (trails/wear-down (assoc none :clock (* day (long days)) :kinds {}) [])))]
      (is (seq (at 10)))
      (is (empty? (at 40)) "and then nothing is kept of it"))))

(deftest only-what-can-wear-does
  (doseq [terrain (defs/ids :terrain) :when (:passable? (defs/terrain terrain))]
    (let [w (treads (update (meadow) :grid tile/set-tile 5 5 terrain) [5 5] 50)]
      (is (= (pos? (double (:wears (defs/terrain terrain) 0.0))) (contains? (:trails w) [5 5])) terrain)))
  (is (pos? (double (:wears (defs/terrain :grass))))))

(deftest only-feet-wear-it
  (let [with (fn [& kvs] (entity/add-entity (meadow) (merge (entity/make-pawn "Bo" [5 5]) (apply hash-map kvs))))
        step {:from [4 5] :to [5 5] :elapsed 0.0 :cost 10}
        worn (fn [w] (count (:trails (trails/wear-down w (movement/walkers w)))))]
    (is (= 1 (worn (with :move step))))
    (is (= 0 (worn (with)))                                   "not whoever stands")
    (is (= 0 (worn (with :move (assoc step :elapsed 1.2))))   "nor the rest of a step")
    (is (= 0 (worn (with :move step :carried-by 7)))          "nor who is carried")
    (is (= 0 (worn (with :move step :job (job/stroll [9 9])))) "nor who only strolls about")
    (is (= 1 (worn (with :move step :job (job/go-to [9 9])))))))

(deftest a-trail-is-only-to-look-at
  (testing "what is worth walking on is what the player builds"
    (let [w    (meadow)
          bare (treads w [5 5] 400)]
      (is (= 1.0 (trails/worn bare [5 5])))
      (is (identical? (:grid w) (:grid bare)) "so nothing worked out from the map is made again")
      (is (= (pathgrid/walk-cost w [4 5] [5 5]) (pathgrid/walk-cost bare [4 5] [5 5])))
      (is (= (pathgrid/plan-cost w [5 5]) (pathgrid/plan-cost bare [5 5]))))))
