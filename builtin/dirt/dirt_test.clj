(ns dirt.dirt-test
  "What boots bring into the house, where it falls, and how dirty that makes a room."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [dirt.dirt       :as dirt]
   [sim.entity     :as entity]
   [sim.inspect    :as inspect]
   [sim.movement   :as movement]
   [sim.roof       :as roof]
   [sim.systems]
   [sim.tile       :as tile]
   [sim.world      :as world]))

(def ^:private day (long calendar/ticks-per-day))

(def ^:private house
  "A house with a room of 5 by 3, [6 6] to [10 8], and a door in the south wall, at [8 9]."
  (let [cells (for [x (range 5 12) y (range 5 10)] [x y])
        room? (fn [[x y]] (and (< 5 x 11) (< 5 y 9)))
        w     (assoc (world/initial-world {:width 20 :height 20}) :clock 1000)
        w     (reduce (fn [w cell] (entity/add-entity w (entity/make-built (if (= [8 9] cell) :door :wall) cell)))
                      w (remove room? cells))]
    (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w cells)))

(defn- walk
  "`w` after somebody with `boots` this dirty has gone along `cells`, and what is on them then."
  [w boots cells]
  (let [w  (entity/add-entity w (assoc (entity/make-pawn "Ana" (first cells)) :dirt boots))
        id (:id (last (entity/pawns w)))
        w  (reduce (fn [w [from to]]
                     (let [w (entity/update-entity w id assoc :pos to :move {:from from :to to :elapsed 0.2 :cost 10})]
                       (dirt/tread-in w (movement/walkers w))))
                   w (partition 2 1 cells))
        at (:dirt (entity/entity w id))]
    [(entity/remove-entity w id) at]))

(def ^:private inside [[8 12] [8 11] [8 10] [8 9] [8 8] [8 7] [8 6]])

(deftest earth-sticks-to-boots-and-never-more-than-one-unit
  (let [far (fn [n] (second (walk house 0.0 (for [i (range (inc n))] [(rem i 2) 15]))))]
    (is (< 0.09 (far 1) 0.11))
    (is (< (far 1) (far 10) (far 60) 1.0))
    (is (< 0.99 (far 60)))))

(deftest a-floor-is-dirtiest-behind-the-door
  (let [[w boots] (walk house 1.0 inside)
        lies      (map #(dirt/units w %) inside)]
    (is (= 0.0 (first lies) (second lies)) "none out on the grass")
    (is (apply > (drop 2 lies)) "from the doorstep on, less with every step")
    (is (< 0.045 (dirt/units w [8 9]) 0.055))
    (is (< 0.75 boots 0.85))
    (testing "and it says which way it came"
      (is (= [[0 -1]] (keys (dirt/ways w [8 7])))))))

(deftest what-is-lost-from-boots-lies-on-the-floor
  (let [round (cycle [[6 7] [7 7] [8 7] [9 7] [8 7] [7 7]])
        [w boots] (walk house 1.0 (take 200 round))]
    (is (< boots 0.09))
    (is (< (abs (- 1.0 boots (reduce + (map #(dirt/units w %) (keys (:dirt w)))))) 0.001))))

(deftest a-cell-holds-five-units
  (let [[w] (walk (assoc house :dirt {[8 7] {:at 1000 :by {[1 0] 5.0}}}) 1.0 [[8 8] [8 7]])]
    (is (< 4.99 (dirt/units w [8 7]) 5.01))
    (is (= #{[1 0] [0 -1]} (set (keys (dirt/ways w [8 7])))) "the newest still shows")))

(deftest it-fades-and-is-forgotten
  (let [w    (assoc house :dirt {[8 7] {:at 0 :by {[1 0] 4.0}}} :clock 0)
        at   (fn [days] (dirt/units (assoc w :clock (* day (long days))) [8 7]))
        next (fn [days] (:dirt (dirt/tread-in (assoc w :clock (* day (long days))) [])))]
    (is (= [4.0 2.0 1.0] (map at [0 10 20])))
    (is (seq (next 47)))
    (is (empty? (next 110)))))

(deftest a-room-is-as-dirty-as-all-that-lies-in-it
  (let [with (fn [units] (assoc house :dirt {[7 7] {:at 1000 :by {[1 0] (double units)}}}))]
    (is (= -1.0 (dirt/cleanliness (with 3) [10 8])) "RimWorld's -5 a unit, over its 15 cells")
    (is (= ["Clean" "Slightly dirty" "Dirty" "Very dirty"] (map #(dirt/describe (with %) [10 8]) [0 1 3 5])))
    (is (nil? (dirt/describe (with 3) [8 12])) "nobody asks that of a meadow")
    (is (some #{"  Dirty"} (inspect/describe-tile (with 3) [10 8])))
    (is (not-any? #{"  Dirty" "  Clean"} (inspect/describe-tile (with 3) [8 12])))))

(deftest a-paved-floor-does-not-stick-to-boots
  (doseq [terrain (defs/ids :terrain) :when (:passable? (defs/terrain terrain))]
    (let [w (update house :grid #(reduce (fn [g x] (tile/set-tile g x 15 terrain)) % (range 5)))]
      (is (= (boolean (:dirties? (defs/terrain terrain))) (< 0.05 (double (second (walk w 0.0 [[0 15] [1 15]]))))) terrain))))
