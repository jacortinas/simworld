(ns lightning.lightning-test
  "Where and how often lightning strikes, and the storm that only does that."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.letters     :as letters]
   [lightning.lightning   :as lightning]
   [sim.roof        :as roof]
   [sim.tile        :as tile]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day 30000)

(defn- roofed
  "`world` with a roof over all that lies left of `right`."
  [world right]
  (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) world (for [x (range right) y (range 120)] [x y])))

(defn- place
  "160 by 120, the left third under a roof, the right third a lake."
  [seed]
  (-> (world/initial-world {:width 160 :height 120 :seed seed})
      (update :grid #(reduce (fn [g [x y]] (tile/set-tile g x y :deep-water)) % (for [x (range 110 160) y (range 120)] [x y])))
      (roofed 50)))

(defn- under [world kind & [over]]
  (assoc world :weather (cond-> {:kind kind :last kind :since 0 :lasts 900000} over (assoc :over over))))

(defn- strikes
  "The cells struck in `ticks` ticks of `world`."
  [world ticks]
  (keep (fn [t] (:at (first (:events (lightning/lightning-system (assoc world :clock t) nil))))) (range ticks)))

(deftest a-storm-strikes-open-ground-fifty-times-a-day
  (let [cells (mapcat #(strikes (under (place %) :rainy-storm) day) (range 4))]
    (is (< 40 (/ (count cells) 4.0) 60))
    (is (every? (fn [[x _]] (<= 50 x 109)) cells) "neither on roofs nor into the lake")
    (is (= (strikes (under (place 1) :dry-storm) day) (strikes (under (place 1) :dry-storm) day)))
    (is (empty? (strikes (under (place 1) :rain) day)))))

(deftest a-flashstorm-stays-over-one-place
  (let [w     (events/handle (assoc (place 3) :clock 600) (events/event :incident {:incident :flashstorm}))
        {:keys [kind lasts over]} (:weather w)
        [x y] (:at over)
        cells (strikes (assoc-in w [:weather :since] -9999) day)]
    (is (= :flashstorm kind))
    (is (<= 2250 lasts 3000))
    (is (<= 45 (:radius over) 60))
    (is (= [[(:at over)]] (map :targets (letters/letters w))))
    (is (< 85 (count cells) 130) "one every 280 ticks")
    (is (every? (fn [[cx cy]] (<= (Math/hypot (- cx x) (- cy y)) (:radius over))) cells))
    (is (zero? (weather/falling (assoc w :clock 2000))))
    (testing "to its very end, while something else is setting in"
      (let [far  (fn [w from] (keep (fn [t] (:at (first (:events (lightning/lightning-system (assoc w :clock t) nil))))) (range from (+ from 2000))))
            over {:at [80 60] :radius 20}
            in?  (fn [[cx cy]] (<= (Math/hypot (- cx 80) (- cy 60)) 20))
            w    (weather/put-on (under (place 3) :flashstorm over) :clear nil)
            all  (mapcat #(far (assoc w :ground-seed %) 0) (range 20))]
        (is (< 40 (count all)))
        (is (every? in? all))
        (let [both (mapcat #(far (assoc (weather/put-on (under (place 3) :rainy-storm) :flashstorm {:over over}) :ground-seed %) 0) (range 20))]
          (is (some (complement in?) both) "and an old storm all over the map is not drawn in"))))))

(deftest a-strike-is-kept-for-as-long-as-it-can-be-seen
  (let [at (fn [w tick cell] (events/handle (assoc w :clock tick) (events/event :struck {:at cell})))
        w  (-> (place 1) (at 10 [60 60]) (at 30 [70 70]))]
    (is (= [{:at [60 60] :tick 10} {:at [70 70] :tick 30}] (:lightning w)) "whoever announced it")
    (is (= [[70 70] [80 80]] (map :at (:lightning (at w 45 [80 80])))))))

(deftest a-map-without-open-ground-is-safe
  (let [w (under (roofed (place 1) 160) :dry-storm)]
    (is (empty? (strikes w 3000)))))
