(ns sim.firefighting-test
  "People against fire: who goes, how they put it out, and what the player hears of it."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.alerts         :as alerts]
   [sim.burning-ground :refer [cells hour light plot room stack with-steady-weather]]
   [sim.elements       :as elements]
   [sim.entity         :as entity]
   [sim.fire           :as fire]
   [sim.firefighting   :as firefighting]
   [sim.job            :as job]
   [sim.letters        :as letters]
   [sim.simulation     :as simulation]
   [sim.zone           :as zone]))

(use-fixtures :once with-steady-weather)

(defn- with-people [w & cells]
  (reduce (fn [w [nm cell]] (entity/add-entity w (entity/make-pawn nm cell)))
          w (map vector ["Ana" "Ben" "Cleo" "Dev" "Edda" "Finn"] cells)))

(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- person [w nm] (first (filter #(= nm (:name %)) (entity/pawns w))))
(defn- job-of [w nm] (:type (:job (person w nm))))
(defn- letters-of [w def] (filter #(= def (:def %)) (letters/letters w)))

(defn- store
  "A store of ours in the middle of a bare plot: some stacks in a zone."
  []
  (-> (plot 41 :gravel 14)
      (zone/add-stockpile [18 18] [22 22])
      (stack :wood [18 18] [22 22])))

(deftest somebody-beats-it-out
  (let [w (-> (store) (with-people [10 18]) (light 0.5 [18 18]))]
    (is (= :fight-fire (job-of (ticks w 1) "Ana")))
    (is (empty? (:fires (ticks w 600))))
    (is (= 2 (count (entity/items (ticks w 600)))))
    (is (empty? (:health (person (ticks w 600) "Ana"))) "and nobody is hurt")))

(deftest one-to-a-fire
  (let [w (-> (store) (with-people [10 18] [10 19] [10 20]) (light 0.5 [18 18] [22 22]) (ticks 1))]
    (is (= 2 (count (filter #(= :fight-fire (:type (:job %))) (entity/pawns w)))))
    (is (= #{[18 18] [22 22]} (set (keep (comp :cell :job) (entity/pawns w)))))))

(deftest it-calls-people-from-what-they-do
  (testing "from sleep"
    (let [w (-> (store) (with-people [10 18]) (light 0.5 [18 18]))
          w (entity/update-entity w (:id (person w "Ana")) assoc :job (job/sleep nil))]
      (is (some #(= :fight-fire (job-of % "Ana")) (take 130 (iterate simulation/tick w))))))
  (testing "but not from an order"
    (let [w (-> (store) (with-people [2 2]) (light 0.5 [18 18]))
          w (job/assign w (:id (person w "Ana")) (assoc (job/go-to [2 38]) :priority :forced :source :player))]
      (is (= :go-to (job-of (ticks w 130) "Ana")))))
  (testing "and not whoever has been told not to"
    (let [w (-> (store) (with-people [10 18]) (light 0.5 [18 18]))
          w (entity/update-entity w (:id (person w "Ana")) assoc :work-priorities {:fire 0})]
      (is (not-any? #(= :fight-fire (job-of % "Ana")) (take 200 (iterate simulation/tick w)))))))

(deftest only-what-is-near-ours
  (let [w (-> (plot 61 :grass 14) (zone/add-stockpile [5 5] [8 8]))]
    (is (= [[18 6]] (firefighting/to-fight (light w 0.5 [18 6] [40 40]))))
    (is (empty? (firefighting/to-fight (light w 0.5 [19 6]))))
    (is (empty? (firefighting/to-fight w)))))

(deftest who-is-down-and-burning-is-put-out
  (let [w  (-> (plot 41 :gravel 14) (with-people [10 10] [20 10]))
        legs (for [leg [:left-leg :right-leg]] {:def :cut :part leg :severity 29.0 :age 0 :tended? true})
        w  (entity/update-entity w (:id (person w "Ana")) assoc :health (vec legs) :burning 0.3)
        w' (ticks w 500)]
    (is (= :fight-fire (job-of (ticks w 1) "Ben")))
    (is (some? (person w' "Ana")))
    (is (nil? (:burning (person w' "Ana"))))))

(deftest nobody-fights-from-burning-air
  (let [w (-> (plot 41 :gravel 14) (room [15 15] 5 :wall) (stack :wood [17 17]) (light 1.0 [17 17])
              (elements/pour (cells [15 15] 5) {:warmth 400}) (with-people [10 10]))]
    (is (not-any? #(= :fight-fire (job-of % "Ana")) (take 60 (iterate simulation/tick w))))))

(deftest a-store-that-has-burnt-for-a-while
  (testing "is saved by three, more often than not"
    (let [won? (fn [seed]
                 (let [w (-> (plot 41 :gravel 14 seed)
                             (zone/add-stockpile [16 16] [24 24])
                             (as-> w (apply stack w :wood (for [x (range 16 25 2) y (range 16 25 2)] [x y])))
                             (light 0.1 [16 16]))
                       w (nth (iterate sim.burning-ground/tick w) (* 2 hour))
                       w (ticks (with-people w [5 5] [5 7] [5 9]) (* 5 hour))]
                   (and (empty? (:fires w)) (< 12 (count (entity/items w))) (= 3 (count (entity/pawns w))))))]
      (is (< 2 (count (filter true? (pmap won? (range 1 6)))))))))

(deftest what-the-player-hears
  (let [w     (-> (store) (with-people [10 18]) (light 0.5 [18 18])
                  (assoc :sparked {:at [18 18] :tick 0 :says "Lightning has struck there."}))
        start (first (drop-while #(empty? (letters-of % :fire)) (take 100 (iterate simulation/tick w))))
        words (letters/body (first (letters-of start :fire)))]
    (testing "a letter that stops the game, once, with what is so"
      (is (letters/halts? w start))
      (is (str/starts-with? words "Wood is on fire. Lightning has struck there. Nearest to it: Ana, ") words)
      (is (= 1 (count (letters-of (ticks w 900) :fire)))))
    (testing "an alert for as long as it burns"
      (is (= ["Fire" "1 tile"] ((juxt :label :value) (first (filter #(= :fire (:id %)) (alerts/alerts start))))))
      (is (not-any? #(= :fire (:id %)) (alerts/alerts (ticks w 900)))))
    (testing "nothing more if it took nothing"
      (is (empty? (letters-of (ticks w (* 2 hour)) :fire-over))))
    (testing "and what it took, if it did"
      (let [w    (-> (plot 41 :gravel 14) (zone/add-stockpile [18 18] [22 22]) (entity/add-entity (assoc (entity/make-item :wood [18 18] 40) :damage 140.0))
                     (light 1.0 [18 18]) (ticks (* 2 hour)))
            body (letters/body (first (letters-of w :fire-over)))]
        (is (str/includes? body "It took 40 wood.") body)
        (is (str/includes? body "Everybody got out alive."))
        (is (nil? (:blaze w)))))))

(deftest a-fire-far-from-ours-is-no-news
  (is (empty? (letters/letters (ticks (-> (store) (with-people [10 18]) (stack :wood [2 38]) (light 1.0 [2 38])) 200)))))
