(ns sim.rest-test
  "Sleep end to end: going to bed, what a bed is worth, running out of rest, waking."
  (:require
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.mental     :as mental]
   [sim.mood       :as mood]
   [sim.research   :as research]
   [sim.rest       :as rest]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- run-until
  "Tick until `(pred world)`, or nil after `limit` ticks."
  [w limit pred]
  (first (filter pred (take limit (iterate simulation/tick w)))))

(def ^:private noon (* 12 calendar/ticks-per-hour))
(def ^:private evening (* 21 calendar/ticks-per-hour))

(defn- colony
  "One colonist with `rest-level`, at tick `clock`, and a bed per position in `beds`."
  [rest-level clock & beds]
  (as-> (world/initial-world {:width 12 :height 12}) w
    (assoc w :clock clock)
    (entity/add-entity w (assoc-in (entity/make-pawn "Mira" [2 2]) [:needs :rest] rest-level))
    (reduce #(entity/add-entity %1 (entity/make-built :bed %2)) w beds)))

(defn- mira [w] (first (entity/pawns w)))
(defn- memories [w] (set (map :def (:thoughts (mira w)))))

(deftest tired-by-day-and-sooner-after-dark
  (is (rest/tired? (colony 0.29 noon) (mira (colony 0.29 noon))))
  (is (not (rest/tired? (colony 0.5 noon) (mira (colony 0.5 noon)))))
  (is (rest/tired? (colony 0.5 evening) (mira (colony 0.5 evening))))
  (is (not (rest/tired? (colony 0.9 evening) (mira (colony 0.9 evening))))))

(deftest a-tired-colonist-sleeps-in-a-bed
  (let [w (run (colony 0.5 evening [6 6]) 600)
        p (mira w)]
    (is (rest/asleep? p))
    (is (= [6 6] (:pos p)) "on the bed, head at the headboard")
    (testing "wakes rested, in the morning, with a good memory"
      (let [up (run-until w 20000 #(not (rest/asleep? (mira %))))]
        (is (some? up))
        (is (= 1.0 (rest/level (mira up))))
        (is (contains? (memories up) :slept-in-bed))
        (is (<= 3 (calendar/hour up) 8) (calendar/label up))))))

(deftest a-bed-sleeps-one
  (let [w  (-> (colony 0.5 evening [6 6])
               (entity/add-entity (assoc-in (entity/make-pawn "Bo" [3 2]) [:needs :rest] 0.5)))
        in (fn [w] (count (filter rest/asleep? (entity/pawns w))))]
    (is (= 1 (in (run w 600))))
    (is (= 2 (in (run (entity/add-entity w (entity/make-built :bed [8 6])) 600))))))

(deftest an-unfinished-bed-is-not-a-bed
  (let [w (entity/add-entity (colony 0.5 evening) (entity/make-blueprint :bed [6 6]))]
    (is (not (rest/asleep? (mira (run w 600)))))))

(deftest with-no-bed-they-work-until-they-drop
  (testing "tired is not enough to lie down on the ground"
    (is (not (rest/asleep? (mira (run (colony 0.2 evening) 600))))))
  (testing "nothing left is"
    (let [w (run (colony 0.001 noon) 200)]
      (is (rest/asleep? (mira w)))
      (is (nil? (get-in (mira w) [:job :bed-id])))
      (testing "and the ground gives less rest, and a bad memory"
        (let [up (run-until w 40000 #(not (rest/asleep? (mira %))))]
          (is (some? up))
          (is (<= 0.6 (rest/level (mira up)) 0.61))
          (is (contains? (memories up) :slept-on-ground))))))
  (testing "running out puts down whatever was in hand"
    (let [w  (colony 0.0 noon)
          id (:id (mira w))
          w  (entity/add-entity w (entity/make-item :wood [2 2]))
          it (:id (first (entity/items w)))
          w  (-> w
                 (entity/update-entity it assoc :pos nil :carried-by id)
                 (entity/update-entity id assoc :carrying it
                                       :job {:type :haul :state :in-progress :item-id it
                                             :destination [9 9] :phase :go-to-dest}))
          w' (run w 126)]
      (is (nil? (:carrying (mira w'))))
      (is (some? (:pos (entity/entity w' it))))
      (is (rest/asleep? (mira w'))))))

(deftest hunger-wakes-a-sleeper-who-can-do-something-about-it
  (let [hungry (fn [w] (entity/update-entity w (:id (mira w)) assoc-in [:needs :food] 0.35))
        w      (hungry (colony 0.5 evening [6 6]))
        fed    (entity/add-entity w (entity/make-item :food [1 1]))]
    (is (rest/asleep? (mira (run w 6000))) "nothing to eat: better asleep")
    (is (some? (run-until fed 6000 #(empty? (entity/items %)))) "got up and ate")
    (testing "and goes back to bed"
      (is (rest/asleep? (mira (run fed 6000)))))))

(deftest hungry-and-spent-is-not-a-trap
  (testing "somebody with no rest and no food in them sleeps first, long enough to
            reach the food in one go instead of dropping again on the way"
    (let [w (-> (world/initial-world {:width 60 :height 5})
                (assoc :clock noon)
                (entity/add-entity (assoc-in (entity/make-pawn "Mira" [2 2]) [:needs :rest] 0.0))
                (entity/add-entity (entity/make-item :food [57 2])))
          w (entity/update-entity w (:id (mira w)) assoc-in [:needs :food] 0.0)]
      (let [fed (run-until w 12000 #(empty? (entity/items %)))]
        (is (some? fed))
        (is (= 1 (research/deed-count fed :exhausted)))))))

(deftest taking-the-bed-apart-wakes-the-sleeper
  (let [w   (run (colony 0.5 evening [6 6]) 600)
        bed (:id (first (entity/buildings w)))
        w'  (run (entity/remove-entity w bed) 3)]
    (is (rest/asleep? (mira w)))
    (is (not (rest/asleep? (mira w'))))))

(deftest nobody-breaks-down-in-their-sleep
  (let [w (-> (run (colony 0.5 evening [6 6]) 600))
        w (entity/update-entity w (:id (mira w)) assoc :traits #{:pessimist}
                                :thoughts (vec (repeat 5 {:def :colonist-died :age 0})))]
    (is (<= (mood/mood w (mira w)) mental/break-threshold) "miserable enough to break")
    (is (nil? (:mental-state (mira (run w 5000)))))))

(deftest tiredness-shows-in-the-mood
  (let [ids (fn [r] (set (map :id (mood/active-thoughts nil {:needs {:rest r}}))))]
    (is (= #{} (ids 0.5)))
    (is (= #{:tired} (ids 0.2)))
    (is (= #{:exhausted} (ids 0.05)))))

(deftest a-colony-with-beds-sleeps-at-night
  (testing "three days in, the colonist is asleep at 23:00 and up at noon"
    (let [w     (reduce #(entity/add-entity %1 (entity/make-item :food [%2 11]))
                        (colony 1.0 0 [6 6]) (range 12))
          w     (reduce #(entity/add-entity %1 (entity/make-item :food [%2 10])) w (range 12))
          at    (fn [d h] (+ (* d calendar/ticks-per-day) (* h calendar/ticks-per-hour)))
          night (run w (at 2 23))
          noon  (run night (- (at 3 12) (at 2 23)))]
      (is (rest/asleep? (mira night)) (calendar/label night))
      (is (not (rest/asleep? (mira noon))) (calendar/label noon)))))
