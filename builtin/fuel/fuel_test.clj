(ns fuel.fuel-test
  "Fires that burn wood: how long, what is gone once it is used up, and who brings more."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.alerts      :as alerts]
   [sim.calendar    :as calendar]
   [sim.entity      :as entity]
   [fuel.fuel        :as fuel]
   [sim.heat        :as heat]
   [sim.inspect     :as inspect]
   [sim.light       :as light]
   [sim.log         :as log]
   [sim.simulation  :as simulation]
   [sim.world       :as world]))

(def ^:private day (long calendar/ticks-per-day))

(defn- camp [& entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 20 :height 20}) :storyteller {:def :nobody})
          (cons (entity/make-built :campfire [10 10]) entities)))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- fire [w] (first (filter #(= :campfire (:def %)) (entity/buildings w))))
(defn- lasting "`w` with a fire that burns `ticks` more." [w ticks]
  (entity/update-entity w (:id (fire w)) assoc :burns-until (+ (long (:clock w)) (long ticks))))
(defn- ana [] (assoc (entity/make-pawn "Ana" [5 5]) :needs {:food 1.0 :rest 1.0 :recreation 1.0}))
(defn- wood [w] (reduce + (map #(:count % 1) (filter #(= :wood (:material %)) (entity/items w)))))
(defn- alert [w] (first (filter #(= :fire-low (:id %)) (alerts/alerts w))))

(deftest it-burns-ten-a-day-and-holds-two-days
  (let [w (camp)]
    (is (= 20.0 (fuel/units-left w (fire w))) "a new one has all it holds")
    (let [w (run w 200)]
      (is (< 19.9 (fuel/units-left w (fire w)) 20.0))
      (is (= 10 (fuel/room (assoc w :clock (+ day 200)) (fire w))) "half of it is gone in a day"))
    (is (= 0 (fuel/ticks-left (assoc (run w 200) :clock (* 3 day)) (fire (run w 200)))))))

(deftest with-no-wood-it-goes-out
  (let [w (run (lasting (camp) 300) 100)
        o (run w 400)]
    (is (light/light-of (fire w)))
    (is (= [[10 10]] (map :at (heat/sources w))))
    (is (:out? (fire o)))
    (is (nil? (light/light-of (fire o))) "no light")
    (is (empty? (heat/sources o)) "no warmth")
    (is (= [:campfire :campfire-out] (map (comp :graphic fire) [w o])) "and it looks it")
    (is (some #{"  Out: it needs wood"} (inspect/describe-tile o [10 10])))
    (is (some #{"  Burns for 2 days"} (inspect/describe-tile (camp) [10 10])))))

(deftest whoever-hauls-keeps-it-burning
  (testing "in time, and with no more than goes in"
    (let [w (run (lasting (camp (ana) (entity/make-item :wood [3 3] 60)) 12000) 1500)]
      (is (< 18 (fuel/units-left w (fire w)) 20))
      (is (= 1 (count (log/of-type w :job/refuelled))))
      (is (<= 42 (wood w) 45))))
  (testing "not while there is enough in it"
    (is (empty? (log/of-type (run (lasting (camp (ana) (entity/make-item :wood [3 3] 60)) 20000) 1000) :job/refuelled))))
  (testing "one that is out is lit again"
    (let [w (run (lasting (camp) 0) 200)]
      (is (:out? (fire w)))
      (let [w (run (-> w (entity/add-entity (ana)) (entity/add-entity (entity/make-item :wood [3 3] 60))) 900)]
        (is (not (:out? (fire w))))
        (is (= :campfire (:graphic (fire w))))
        (is (light/light-of (fire w)))
        (is (some #(= [10 10] (:at %)) (heat/sources w))))))
  (testing "one is enough for one fire, and nobody feeds one that is to go"
    (let [w (lasting (camp (ana) (assoc (ana) :name "Bo" :pos [6 5]) (entity/make-item :wood [3 3] 60) (entity/make-item :wood [4 3] 60)) 5000)]
      (is (= 1 (count (filter #(= :refuel (get-in % [:job :type])) (entity/pawns (run w 5))))))
      (is (empty? (filter #(= :refuel (get-in % [:job :type]))
                          (entity/pawns (run (entity/update-entity w (:id (fire w)) assoc :deconstruct? true) 5))))))))

(deftest the-player-hears-of-the-last-one
  (let [label (fn [ticks] (:label (alert (lasting (camp) ticks))))]
    (is (nil? (label (* 7 1250))))
    (is (= "The fire lasts 5 hours" (label (+ 10 (* 5 1250)))))
    (is (= "The fire is out" (:label (alert (run (lasting (camp) 0) 200)))))
    (is (nil? (alert (lasting (camp (entity/make-built :campfire [3 3])) 100))) "another still burns")
    (is (nil? (alert (world/initial-world {:width 5 :height 5}))) "nobody has to have one")))
