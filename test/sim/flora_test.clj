(ns sim.flora-test
  "Plants grow by day in the open, faster in better soil, and the land fills itself with
   what grows wild: as much as belongs on it, and only where a plant can stand."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.calendar   :as calendar]
   [sim.entity     :as entity]
   [sim.flora      :as flora]
   [sim.roof       :as roof]
   [sim.simulation :as simulation]
   [sim.tile       :as tile]
   [sim.world      :as world]))

(def ^:private day (long calendar/ticks-per-day))

;; ---------------------------------------------------------------------------
;; Growing
;; ---------------------------------------------------------------------------

(defn- days-to-grow
  "Days until `plant` is full grown in `terrain`, or :never within `limit` days."
  [plant terrain limit & [change]]
  (let [[w p] (entity/spawn (cond-> (world/initial-world {:width 3 :height 3})
                              true   (update :grid tile/set-tile 1 1 terrain)
                              change change)
                            plant)]
    (loop [w w, clock 0]
      (let [p (entity/entity w (:id p))]
        (cond
          (flora/mature? p)      (/ clock (double day))
          (> clock (* limit day)) :never
          :else (recur (flora/grow-system (assoc w :clock clock) [p]) (+ clock 125)))))))

(deftest an-oak-takes-a-month-and-a-half
  (let [oak (entity/make-tree [1 1] flora/sprout-growth)]
    (is (< 45 (days-to-grow oak :grass 60) 48))
    (is (< 53 (days-to-grow oak :gravel 60) 56) "slower on poor soil")
    (is (= :never (days-to-grow oak :grass 60 #(roof/set-roof-in % 1 1 :thin))) "not under a roof"))
  (is (< 3 (days-to-grow (entity/make-flora :sunflower [1 1] flora/sprout-growth) :gravel 10) 5)
      "a flower is up in days, on any soil"))

(deftest a-picked-bush-is-ripe-again-in-four-days
  (let [ripe-after (fn [growth terrain]
                     (let [[w p] (entity/spawn (update (world/initial-world {:width 3 :height 3}) :grid tile/set-tile 1 1 terrain)
                                               (entity/make-flora :berry-bush [1 1] growth))]
                       (loop [w w, clock 0]
                         (let [p (entity/entity w (:id p))]
                           (if (or (flora/ripe? p) (> clock (* 20 day)))
                             (/ clock (double day))
                             (recur (flora/grow-system (assoc w :clock clock) [p]) (+ clock 125)))))))]
    (is (< 3.4 (ripe-after 0.3 :grass) 3.5) "2.1 days of growing, in days that are 0.55 of it")
    (is (< (ripe-after 0.3 :grass) (ripe-after 0.3 :gravel) 5.5) "slower on poor soil"))
  (testing "ten and a half from seed to full grown, which is 6 of growing"
    (is (< 10.4 (days-to-grow (entity/make-flora :berry-bush [1 1] 0.001) :grass 20) 10.5))))

(deftest plants-rest-at-night
  (let [[w t]   (entity/spawn (world/initial-world {:width 3 :height 3}) (entity/make-tree [1 1] 0.5))
        grown   (fn [day-fraction]
                  (let [clock (long (* day (mod (- day-fraction 0.25) 1.0)))]   ; the clock starts at 6:00
                    (:growth (entity/entity (flora/grow-system (assoc w :clock clock) [t]) (:id t)))))]
    (is (< 0.5 (grown 0.26)))
    (is (< 0.5 (grown 0.79)))
    (is (= 0.5 (grown 0.82) (grown 0.0) (grown 0.24)))))

;; ---------------------------------------------------------------------------
;; What comes up
;; ---------------------------------------------------------------------------

(def ^:private rolls (map #(/ % 10000.0) (range 10000)))

(defn- chance
  "How often `id` comes up on an empty cell of `terrain`."
  [kinds id terrain crowd near?]
  (/ (count (filter #(= id (flora/wild-plant kinds terrain (constantly crowd) (constantly near?) %)) rolls))
     (double (count rolls))))

(deftest every-wild-plant-gets-its-share
  (let [kinds [[:bush {:fertility-min 0.8 :wild {:share 0.2}}]
               [:herb {:wild {:share 0.1 :cluster-radius 5 :cluster-weight 20}}]]]
    (is (< 0.12 (chance kinds :bush :grass 1.0 false) 0.14) "a fifth of the 65 plants to 100 cells")
    (is (zero? (chance kinds :bush :gravel 0.0 false)) "too poor for it")
    (is (pos? (chance kinds :herb :gravel 0.0 false)))
    (is (zero? (+ (chance kinds :bush :water 0.0 true) (chance kinds :herb :rough-stone 0.0 true))))
    (is (< (* 10 (chance kinds :herb :grass 1.0 false)) (chance kinds :herb :grass 1.0 true))
        "it grows in clumps")
    (is (> (chance kinds :bush :grass 0.0 false) (chance kinds :bush :grass 1.0 false)
           (chance kinds :bush :grass 1.5 false))
        "the scarcer, the likelier")))

(deftest a-bare-field-grows-over-by-itself
  (let [size  40
        w0    (-> (world/initial-world {:width size :height size :seed 5})
                  (as-> w (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w
                                  (for [x (range 10) y (range 10)] [x y])))
                  (update :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :rough-stone)) g
                                                (for [x (range 30 40) y (range 10)] [x y]))))
                  (entity/add-entity (entity/make-built :bed [20 20])))
        after (fn [days] (reduce (fn [w hour] (flora/refill-system (assoc w :clock (* hour calendar/ticks-per-hour)) nil))
                                 w0 (range (* 24 days))))
        trees (fn [w] (map :pos (filter #(= :tree (:def %)) (entity/trees w))))
        w     (after 60)]
    (is (empty? (trees w0)) "with not one tree to seed it")
    (is (< (count (trees (after 2))) 30) "not at once")
    (is (< 70 (count (trees w)) 125) "about the 90 that belong on 1400 cells of soil")
    (is (apply distinct? (map :pos (entity/trees w))))
    (is (not-any? (fn [[x y]] (or (roof/roofed? w x y)
                                  (= :rough-stone (tile/tile-at (:grid w) x y))
                                  (contains? (set (entity/footprint (first (entity/buildings w)))) [x y])))
                  (map :pos (entity/trees w)))
        "never indoors, on bare rock or in a bed")
    (is (every? #(= flora/sprout-growth (:growth %)) (entity/trees w)))
    (is (= (trees w) (trees (after 60))) "the same seed, the same wood")))

(deftest the-clock-drives-both
  (let [w (nth (iterate simulation/tick
                        (entity/add-entity (assoc (world/initial-world {:width 30 :height 30 :seed 3})
                                                  :storyteller {:def :none})
                                           (entity/make-tree [15 15] 0.5)))
               (* 12 calendar/ticks-per-hour))]
    (is (< 0.5 (:growth (first (entity/trees w)))) "the sapling grew")
    (is (< 1 (count (entity/trees w))) "and it is not alone any more")))
