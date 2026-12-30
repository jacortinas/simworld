(ns snow.snow-test
  "Snow that lies: where it gathers, how it goes, and what it is like to walk in."
  (:require
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.heat       :as heat]
   [sim.inspect    :as inspect]
   [sim.movement   :as movement]
   [sim.roof       :as roof]
   [sim.save       :as save]
   [snow.snow       :as snow]
   [sim.tile       :as tile]
   [sim.weather    :as weather]
   [sim.world      :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day 30000)

(defn- field-of
  "Grass, 30 by 20: a pond at the left, a roof over [20 5] to [24 9], and one wall at [27 10]."
  []
  (let [w (world/initial-world {:width 30 :height 20})
        w (update w :grid #(reduce (fn [g [x y]] (tile/set-tile g x y :water)) % (for [x (range 3) y (range 4)] [x y])))
        w (entity/add-entity w (entity/make-built :wall [27 10]))]
    (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (for [x (range 20 25) y (range 5 10)] [x y]))))

(defn- under [world kind] (assoc world :weather {:kind kind :last kind :since -9999 :lasts 900000}))

(defn- after
  "`world` after `ticks` ticks in which there is only snow, and it is `degrees` everywhere."
  [world degrees ticks]
  (with-redefs [weather/degrees (fn ^double [_] (double degrees))]
    (reduce (fn [w t] (snow/snow-system (assoc w :clock (+ (long (:clock world)) (long t))) nil))
            (assoc world :heat nil)
            (range 1 (inc (long ticks))))))

(defn- depths [world cells] (map #(snow/depth world %) cells))
(def ^:private open (for [x (range 6 18) y (range 20)] [x y]))
(defn- mean [xs] (/ (double (reduce + xs)) (count xs)))

(deftest it-gathers-under-the-open-sky
  (let [w (after (under (field-of) :heavy-snow) -10 (quot day 2))]
    (is (< 0.65 (mean (depths w open)) 0.85) "18 looks of 0.046 times 1.2, three quarters of it on average")
    (is (< (apply min (depths w open)) (- (apply max (depths w open)) 0.1)) "and it lies in drifts")
    (is (every? zero? (depths w [[22 7] [20 5] [1 1] [27 10]])) "not under a roof, on water or in a wall")
    (is (= (:snow w) (:snow (after (under (field-of) :heavy-snow) -10 (quot day 2)))) "the same every time")
    (is (> (mean (depths w open)) (mean (depths (after (under (field-of) :light-snow) -10 (quot day 2)) open))))))

(deftest it-melts-by-how-warm-it-is
  (let [w     (under (after (under (field-of) :heavy-snow) -10 day) :clear)
        left  (fn [degrees days] (mean (depths (after w degrees (* (double days) (long day))) open)))
        first (mean (depths w open))]
    (is (< 0.9 first))
    (is (= first (left -5 1)) "it stays in the frost")
    (is (< 0.0 (left 5 1) (- first 0.4)) "at 5 degrees half of it goes in a day")
    (is (zero? (left 15 0.5)) "at 15 none is left after half of one")
    (testing "and then nothing is kept of it"
      (is (nil? (:snow (after w 15 day))))
      (is (nil? (:snow (after (under (field-of) :rain) 5 1000))) "rain leaves none"))))

(deftest it-goes-first-round-a-fire
  (let [w     (-> (after (under (field-of) :heavy-snow) -10 (quot day 2))
                  (under :clear)
                  (entity/add-entity (entity/make-built :campfire [12 10])))
        later (with-redefs [weather/degrees (fn ^double [_] -3.0)]
                (reduce (fn [w t] (-> (assoc w :clock t) (heat/heat-system nil) (snow/snow-system nil)))
                        w (range 1 day)))]
    (is (= [0.0 0.0] (depths later [[12 10] [12 11]])))
    (is (< 0.0 (snow/depth later [12 12]) (snow/depth w [12 12])) "it thaws from the inside")
    (is (= (snow/depth w [6 1]) (snow/depth later [6 1])) "and out in the frost it stays")))

(deftest deep-snow-is-slow-to-walk-in
  (let [w     (under (after (under (field-of) :heavy-snow) -10 day) :clear)
        ana   (entity/make-pawn "Ana" [10 10])
        cost  #(movement/step-cost % ana [10 10] [11 10])
        lines #(set (inspect/describe-tile % [11 10]))]
    (is (< 4.99 (- (cost w) (cost (assoc w :snow nil))) 5.01) "6 ticks in place of the 1 that grass takes")
    (is (= 0.0 (movement/footing (assoc w :snow nil) [11 10])))
    (is (contains? (lines w) "  Deep snow"))
    (is (contains? (lines w) "Grass 52%") "and the note says how fast one is on it")
    (testing "where people walk it is pressed down"
      (let [trodden (nth (iterate #(snow/tread % [{:pos [11 10]}]) w) 30)]
        (is (> 0.45 (snow/depth trodden [11 10])))
        (is (= (snow/depth w [12 10]) (snow/depth trodden [12 10])))
        (is (< (cost trodden) (cost w)))))
    (is (identical? w (snow/tread w [{:pos [22 7]}])) "a step where none lies changes nothing")))

(deftest it-is-kept
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-snow-test")]
    (let [w (after (under (field-of) :heavy-snow) -10 3000)]
      (save/save! w "white")
      (is (some? (:snow w)))
      (is (= (:snow w) (:snow (save/load! "white")))))))
