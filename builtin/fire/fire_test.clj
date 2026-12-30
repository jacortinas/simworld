(ns fire.fire-test
  "Fire: the rule by a table, and what comes of it in rooms, in the cold and on open land. Time
   passes for the elements alone here, see sim.burning-ground; with people in it, see
   fire.burning-test and fire.firefighting-test."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.burning-ground :refer [after cells hour light mean plot room stack tick with-steady-weather]]
   [sim.elements       :as elements]
   [sim.entity         :as entity]
   [sim.events         :as events]
   [fire.fire           :as fire]
   [sim.roof           :as roof]
   [sim.simulation     :as simulation]
   [sim.weather        :as weather]))

(use-fixtures :once with-steady-weather)

(deftest the-rule
  (doseq [[size catches degrees wet then]
          [[1.0  1.0    7  0.0  1.058]     ; an ordinary night
           [1.0  1.0   10  0.0  1.0825]    ; RimWorld's rate, from 10 up
           [1.0  1.0  800  0.0  1.0825]    ; and no more in a furnace
           [1.0  1.3   20  0.0  1.107]     ; grass
           [1.0  1.0    0  0.0  1.0]       ; holds its own at freezing
           [1.0  1.0  -10  0.0  0.9175]    ; shrinks as fast as it would grow
           [1.0  1.0  -19  0.0  0.843]     ; and faster, the colder it is
           [1.0  1.0 -273  0.0  0.0]       ; no lower limit
           [0.15 1.0  -10  0.0  0.0]       ; too small to go on
           [1.75 1.0   20  0.0  1.75]      ; no larger than that
           [1.0  1.0   20  1.0  0.7825]    ; soaked
           [1.0  1.0   20  0.275 1.0]      ; as wet as it can just stand
           [1.75 0.0   20  0.0  0.0]]]     ; nothing left to burn
    (is (< (Math/abs (- (double then) (fire/grown size catches degrees wet))) 0.001)
        (str [size catches degrees wet]))))

(deftest what-a-spark-and-the-heat-light
  (is (= 1.0 (fire/spark-catches 1.0 20 0)))
  (is (= 0.5 (fire/spark-catches 1.0 0 0)))
  (is (= 0.0 (fire/spark-catches 1.0 -10 0) (fire/spark-catches 1.0 20 1) (fire/spark-catches 0.0 20 0)))
  (is (= 0.0 (fire/heat-lights {:catches 1.0} 240)))
  (is (= 0.063 (fire/heat-lights {:catches 1.0} 1000)))
  (is (= 0.0 (fire/heat-lights {} 1000)))
  (is (pos? (fire/heat-lights {:catches 1.0 :lights-at 100} 200))))

(def ^:private seeds (range 1 9))
(def ^:private apart "Out of reach of any spark from the corner." [[15 9] [15 12] [15 15] [12 15]])

(defn- in-a-room
  "`n` stacks burn in the corner of a stone room, and four stand apart. For each seed the highest
   mean there was, and how many of the four the heat has lit."
  [n & door]
  (let [corner (take n [[9 9] [10 9] [9 10] [10 10] [11 9]])]
    (pmap (fn [seed]
            (let [w     (apply room (plot 25 :gravel 14 seed) [9 9] 7 :wall door)
                  w     (apply light (apply stack w :wood (concat corner apart)) 0.1 corner)
                  hours (vec (take 10 (iterate #(after % 1) w)))]
              {:mean (reduce max (map #(mean % (cells [9 9] 7)) hours))
               :lit  (count (filter #(empty? (entity/items-at (peek hours) %)) apart))}))
          seeds)))

(deftest a-burning-room-lights-what-is-in-it
  (let [[one two three five] (pmap in-a-room [1 2 3 5])
        open  (in-a-room 3 :open? true)
        lit   #(reduce + (map :lit %))
        first-mean #(:mean (first (sort-by :mean %)))]
    (is (< 120 (first-mean one) 170))
    (is (< 240 (first-mean two) 310))
    (is (< 370 (first-mean three) 460))
    (is (< 600 (first-mean five)))
    (is (zero? (lit one)) "one stack burns down by itself")
    (is (< (lit two) (lit three) (lit five)) "the more burns, the more goes with it")
    (is (< 20 (lit five)) "most of 32")
    (testing "an open door cools it"
      (is (< (first-mean open) (- (first-mean three) 30)))
      (is (< (lit open) (lit three))))))

(deftest walls-light-too
  (let [corner [[9 9] [10 9] [9 10] [10 10] [11 9]]
        gone   (fn [wall] (let [w (-> (apply stack (room (plot 25 :gravel 14) [9 9] 7 wall) :wood corner) (light 0.1 [10 10]))]
                            (- (count (entity/buildings w)) (count (entity/buildings (after w 12))))))]
    (is (<= (gone :wall) 1) "only the door of a stone room")
    (is (< 15 (gone :wood-wall)))))

(deftest the-cold-kills-a-fire
  (doseq [[outside lives dies] [[14 [0.1 0.5 1.0 1.75] []]
                                [-5 [0.5 1.0 1.75] [0.1]]
                                [-15 [1.0 1.75] [0.1 0.5]]
                                [-24 [1.75] [0.1 0.5 1.0]]]
          [sizes lives?] [[lives true] [dies false]]
          size sizes]
    (is (= lives? (pos? (fire/size (-> (plot 25 :gravel outside) (stack :wood [12 12]) (light size [12 12]) (after 2)) [12 12])))
        (str size " at " outside))))

(defn- wildfire
  "Six hours after three cells have burnt well."
  [outside seed]
  (-> (plot 81 :grass outside seed) (light 1.0 [40 40] [41 40] [40 41]) (after 6)))

(deftest a-grass-fire
  (let [burnt #(count (:burnt %))
        mild  (pmap #(wildfire 14 %) seeds)]
    (is (< 60 (/ (reduce + (map burnt mild)) (count seeds)) 260))
    (testing "in a hard frost lightning lights nothing for long, and what burns well already does not get far"
      (let [bolt  #(events/handle (plot 41 :grass -19 %) (events/event :struck {:at [20 20]}))
            fires #(count (:fires (after % 3)))
            cold  (pmap #(wildfire -19 %) seeds)]
        (is (every? zero? (pmap (comp fires bolt) seeds)))
        (is (< (* 4 (reduce + (map burnt cold))) (reduce + (map burnt mild))))))
    (testing "leaves some of the ground green, and burnt ground does not burn again"
      (let [w    (first (filter #(< 50 (burnt %)) mild))
            cell (first (keys (:burnt w)))]
        (is (not (fire/burns? w cell)))
        (is (< 0.9 (fire/blackness w cell) 1.01))
        (is (= (:fires w) (:fires (elements/pour (assoc w :heat nil) [cell] {:flame 1.0}))))
        (testing "until it is green again"
          (let [later (-> (assoc w :fires {} :heat nil) (update :clock + (* 7 30000)))]
            (is (fire/burns? later cell))
            (is (empty? (:burnt (nth (iterate tick later) hour))))))))
    (testing "the same seed, the same fire"
      (is (= (select-keys (first mild) [:fires :burnt :heat]) (select-keys (wildfire 14 1) [:fires :burnt :heat]))))
    (testing "it goes with the wind"
      (let [w (with-redefs [weather/wind (constantly [6.0 0.0])] (after (light (plot 81 :grass 14 1) 1.0 [40 40] [41 40] [40 41]) 6))]
        (is (< 42 (/ (reduce + (map first (keys (:burnt w)))) (double (burnt w)))))))))

(deftest a-spark-flies-two-cells-and-never-three
  (let [strip (fn [bare] (-> (reduce (fn [w x] (reduce #(stack %1 :wood [x %2]) w (range 5 16))) (plot 21 :gravel 14)
                                     (concat (range 1 4) (range (+ 4 bare) (+ 7 bare))))
                             (light 1.0 [2 8] [3 10] [3 12])
                             (after 3)))
        over? (fn [bare] (boolean (some (fn [[x _]] (<= (+ 4 bare) x)) (keys (:fires (strip bare))))))]
    (is (over? 0))
    (is (over? 1))
    (is (not (over? 2)) "not even with a whole wall of wood on fire")))

(deftest nothing-burns-on-water-under-a-roof-or-in-stone
  (is (not-any? #(fire/burns? (plot 11 :water 14) %) (cells [0 0] 11)))
  (is (not-any? #(fire/burns? (plot 11 :gravel 14) %) (cells [0 0] 11)))
  (is (not-any? #(fire/burns? (room (plot 11 :grass 14) [3 3] 5 :wall :door? false) %) (cells [3 3] 5)))
  (testing "a campfire and a torch keep to themselves, a tree does not"
    (let [on (fn [e] (fire/burns? (entity/add-entity (plot 11 :gravel 14) e) [5 5]))]
      (is (not (on (entity/make-built :campfire [5 5]))))
      (is (not (on (entity/make-built :torch [5 5]))))
      (is (on (entity/make-tree [5 5])))
      (is (on (entity/make-built :bed [5 5])))
      (is (not (on (entity/make-item :stone [5 5])))))))

(deftest lightning-and-a-fallen-torch
  (let [grass (plot 21 :grass 14)]
    (is (< 3 (count (:fires (events/handle grass (events/event :struck {:at [10 10]})))) 14))
    (is (= {} (:fires (events/handle (plot 21 :gravel 14) (events/event :struck {:at [10 10]}))))))
  (let [fell (map #(count (:fires (events/handle (plot 21 :grass 14 %) (events/event :torch-fell {:at [10 10]})))) (range 200))]
    (is (every? #{0 1} fell))
    (is (< 30 (reduce + fell) 70) "one in four"))
  (testing "at the edge of the map too, and nothing burns beyond it"
    (doseq [at [[0 0] [5 0] [0 5] [20 20]], seed (range 1 40)
            :let [w (plot 21 (if (even? seed) :grass :gravel) 14 seed)]]
      (is (every? (fn [[x y]] (and (<= 0 x 20) (<= 0 y 20)))
                  (keys (:fires (events/handle w (events/event :torch-fell {:at at}))))))))
  (is (= [[0 0]] (keys (:fires (elements/pour (stack (plot 9 :gravel 14) :wood [0 0]) [[-1 0] [0 0] [0 9]] {:warmth 5 :wet 1 :flame 1.0}))))))

(deftest a-roof-falls-when-what-held-it-has-burnt
  (let [w   (-> (plot 31 :gravel 14)
                (assoc :storyteller nil)
                (room [9 9] 7 :wood-wall)
                (as-> w (apply stack w :wood (cells [10 10] 3)))
                (light 1.0 [10 10] [11 11]))
        w   (nth (iterate simulation/tick w) (* 14 hour))]
    (is (< (count (entity/buildings w)) 12))
    (is (some #(not (roof/roofed? w (first %) (second %))) (cells [9 9] 7)))))
