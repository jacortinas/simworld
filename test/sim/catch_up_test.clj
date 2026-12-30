(ns sim.catch-up-test
  "A map that nobody was on for a while, once somebody comes back: it is as if the time had passed there
   too, roughly. sim.maps/awake asks the point :catch-up."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.calendar    :as calendar]
   [sim.entity      :as entity]
   [sim.field       :as field]
   [sim.flora       :as flora]
   [fuel.fuel        :as fuel]
   [sim.heat        :as heat]
   [sim.maps        :as maps]
   [sim.plug        :as plug]
   [sim.record      :as record]
   [sim.simulation  :as simulation]
   [snow.snow        :as snow]
   [sim.systems]
   [sim.tile        :as tile]
   [traffic.traffic     :as traffic]
   [sim.weather     :as weather]
   [fire.wet         :as wet]
   [sim.world       :as world]))

(def ^:private day calendar/ticks-per-day)
(def ^:private side 40)

(defn- land
  "Nothing but grass, at noon of the second day, with `things` on it, and no storm to set it alight."
  [& things]
  (-> (reduce entity/add-entity (world/initial-world {:width side :height side}) things)
      (assoc :clock (calendar/tick-of 1 12) :storyteller {:def :none})
      (weather/put-on :clear {:lasts (* 200 day)})))

(defn- after
  "`world` `days` later, with nobody there all that time."
  [world days]
  (let [now (+ (:clock world) (long (* days day)))]
    (maps/awake (assoc world :still-since (inc (:clock world)) :clock now) now)))

(defn- played [world ticks] (nth (iterate simulation/tick world) ticks))
(defn- growth [world cell] (:growth (flora/plant-at world cell)))
(defn- at-snap [world hard] (assoc world :active-incidents [{:def :cold-snap :since (:clock world) :until (+ (:clock world) (* 3 day)) :hard hard}]))

(deftest a-moment-away-changes-nothing
  (let [w (land (entity/make-tree [5 5] 0.3) (entity/make-item :berries [7 7] 9))]
    (is (= (dissoc (assoc w :stock []) :entities) (dissoc (after w 0) :entities)))
    (is (= w (maps/awake w 99999999)) "nor does a map that did not stand still")))

(deftest plants-have-grown
  (let [w     (land (entity/make-tree [5 5] 0.3) (entity/make-flora :rice-plant [9 9] 0.1) (entity/make-tree [20 20] 1.0))
        w'    (after w 3)
        real  (played w (* 3 day))]
    (is (< (abs (- (growth real [5 5]) (growth w' [5 5]))) 0.01) "as much as if we had been there")
    (is (< (abs (- (growth real [9 9]) (growth w' [9 9]))) 0.06))
    (is (= 1.0 (growth w' [20 20])))
    (testing "but not under a roof"
      (is (= 0.3 (growth (after (assoc-in w [:roof-grid :cells (tile/idx side 5 5)] :thin) 3) [5 5]))))))

(deftest a-felled-wood-is-back
  (let [trees #(count (entity/trees %))
        [few many full] (map #(trees (after (land) %)) [3 12 120])]
    (is (< 0 few many full))
    (is (some flora/mature? (entity/trees (after (land) 120))))
    (is (< (abs (- many (trees (played (land) (* 12 day))))) (* 0.25 many)) "about as many as if we had been there")))

(deftest a-cold-snap-takes-the-field-whether-we-are-there-or-not
  (let [w  (at-snap (land (entity/make-flora :rice-plant [9 9] 0.1) (entity/make-tree [5 5] 0.3)) 1.0)
        w' (after w 5)]
    (is (nil? (flora/plant-at w' [9 9])))
    (is (empty? (:letters w')))
    (is (empty? (:active-incidents w')))
    (is (< 0.3 (growth w' [5 5]) (growth (after (dissoc w :active-incidents) 5) [5 5])) "the others only lost the time")))

(deftest what-ran-out-is-over
  (let [w (record/begin (at-snap (land) 1.0) {:kind :cold-snap})]
    (is (some? (record/now w [:cold-snap])))
    (is (nil? (record/now (after w 5) [:cold-snap])))
    (testing "and what did not goes on"
      (is (= (:active-incidents w) (:active-incidents (after w 1))))
      (is (some? (record/now (after w 1) [:cold-snap]))))))

(deftest food-has-spoiled
  (let [w (land (entity/make-item :food [3 3] 5))
        w (first (entity/spawn w (assoc (entity/make-item :berries [7 7] 9) :spoils-at (+ (:clock w) (* 4 day)))))
        kinds #(set (map :def (entity/items %)))]
    (is (= #{:food :berries} (kinds (after w 3))))
    (is (= #{:food} (kinds (after w 5))))))

(deftest the-weather-is-another-one
  (let [w  (weather/put-on (land) :rain {:lasts 9000})]
    (is (= (:weather w) (:weather (after w 0.1))) "not while it still rains")
    (let [{:keys [kind last since] :as now} (:weather (after w 6))]
      (is (= kind last) "it has long set in")
      (is (= (:clock (after w 6)) since))
      (is (pos? (:lasts now))))))

(deftest as-warm-as-dry-and-as-green-as-outside
  (let [cells #(field/field side side (int-array (* side side) (int %)))
        w     (assoc (land) :heat (cells 90000) :snow (cells 800) :wet (cells 16000))]
    (is (< 0.0 (snow/depth w [4 4])))
    (is (= 90.0 (heat/degrees (after w 0.05) [4 4])) "for an hour it keeps")
    (is (< (abs (- (weather/degrees (after w 4)) (heat/degrees (after w 4) [4 4]))) 0.001))
    (is (= [nil nil] ((juxt :snow :wet) (after w 4))))
    (is (< 0.0 (snow/depth (after w 0.1) [4 4]) 0.8))
    (testing "in a hard frost snow lies as it lay"
      (is (= 0.8 (snow/depth (after (at-snap w 1.0) 1.5) [4 4]))))))

(deftest fires-have-burnt-down
  (let [w    (played (land (entity/make-built :campfire [8 8])) 200)
        fire #(first (fuel/fires %))]
    (is (pos? (fuel/ticks-left w (fire w))))
    (is (not (:out? (fire (after w 0.5)))))
    (is (:out? (fire (after w 6))))))

(deftest nobody-remembers-where-we-walked
  (let [w  (assoc (land) :clock (- (* 3 day) 500))
        w  (reduce (fn [w i] (-> w (update :clock inc) (traffic/count-steps [{:pos [(mod i 30) 12] :job nil}]))) w (range 300))
        at #(traffic/steps (after w %) [5 12])
        empty-days (fn [n] (nth (iterate #(traffic/count-steps (update % :clock inc) nil) w) (* n day)))]
    (is (< 9 (at 0)))
    (is (> (at 0) (at 2) (at 5) 0.0))
    (is (= (:traffic (after w 5)) (:traffic (empty-days 5))) "to the last step as if we had been there and had sat still")
    (is (= 0.0 (at 90)))))

(deftest what-is-made-up-for-in-a-tick-ends-with-the-tick-before-it
  (let [seen (atom [])]
    (try
      (plug/add! :catch-up {:id ::looks :run (fn [w missed] (swap! seen conj [(:clock w) missed]) w)})
      ;; stood still since tick 100, and tick 150 is the first it lives through again
      (is (= 150 (:clock (maps/awake (assoc (world/initial-world {:width 12 :height 12}) :clock 150 :still-since 100) 149))))
      (is (= [[149 50]] @seen) "100 to 149")
      (finally (plug/remove! :catch-up ::looks)))))
