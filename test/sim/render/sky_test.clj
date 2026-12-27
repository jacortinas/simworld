(ns sim.render.sky-test
  "What the weather looks like, in numbers: the light, what comes down, and a bolt."
  (:require
   [clojure.test         :refer [deftest is testing use-fixtures]]
   [sim.defs             :as defs]
   [sim.field            :as field]
   [sim.render.daynight  :as daynight]
   [sim.render.layers.snow :as snow-layer]
   [sim.render.sky       :as sky]
   [sim.weather          :as weather]
   [sim.world            :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private noon 7500)
(def ^:private midnight 22500)

(defn- under [kind clock]
  (assoc (world/initial-world {:width 20 :height 16 :seed 3})
         :clock clock :weather {:kind kind :last kind :since -9000 :lasts 90000}))

(defn- dark [world] (nth (sky/tint world) 3))

(deftest bad-weather-takes-light-and-a-strike-brings-it-back
  (is (= (daynight/tint-at 0.5) (sky/tint (under :clear noon))) "a clear day is as it always was")
  (is (= (daynight/tint-at 0.0) (sky/tint (under :clear midnight))))
  (is (< (dark (under :clear noon)) (dark (under :rain noon)) (dark (under :rainy-storm noon)) (dark (under :clear midnight))))
  (is (< (dark (under :clear midnight)) (dark (under :rain midnight)) 0.75) "and one can still see at night")
  (let [struck #(assoc (under :rainy-storm midnight) :lightning [{:at [5 5] :tick (- midnight %)}])]
    (is (< (dark (struck 0)) 0.3))
    (is (= (dark (under :rainy-storm midnight)) (dark (struck 60))))
    (is (empty? (sky/strikes (struck 60))))
    (is (empty? (sky/strikes (struck -5))) "nor before it has struck")))

(def ^:private view {:pixels 40.0 :size [32.0 20.0]})

(deftest what-comes-down-is-drawn-by-its-own-numbers
  (is (empty? (sky/coming-down (under :fog noon) view 0)))
  (let [[rain :as all] (sky/coming-down (under :rain noon) view 1000)
        [snow]         (sky/coming-down (under :heavy-snow noon) view 1000)]
    (is (= 1 (count all)))
    (is (< 0 (:drops rain) (:drops snow)))
    (is (< (abs (:slope rain)) 2.0) "down it goes, more than aside")
    (testing "and at one speed, however long the game has lasted"
      (doseq [ms [1000 (* 1000 3600 400)]
              :let [at   #(first (sky/coming-down (under :rain noon) view (+ ms %)))
                    gone (fn [ms] (first (:gone (at ms))))
                    unit (:unit (at 0))]]
        (is (< 0.255 (/ (mod (- (gone 16) (gone 0)) (second (:box (at 0)))) (Math/sqrt unit)) 0.257)))))
  (testing "from afar there are not more of them on the screen, but larger ones"
    (let [seen (fn [pixels] (first (sky/coming-down (under :rain noon) {:pixels pixels :size [(/ 1280.0 pixels) (/ 800.0 pixels)]} 0)))]
      (is (= 1.0 (:unit (seen 128.0))))
      (is (< (:unit (seen 32.0)) (:unit (seen 3.2))))
      (is (< (:drops (seen 3.2)) (* 30 (:drops (seen 128.0)))) "of 1600 times the ground")))
  (testing "nor does one jump when the camera comes a little closer"
    (let [seen #(first (sky/coming-down (under :rain noon) {:pixels % :size [32.0 20.0]} 3600000))]
      (is (= (seen 32.0) (seen 31.9)))))
  (testing "and the box they fall in is larger than the screen, by steps"
    (let [[w h] (sky/box [40.0 11.0] 2.0)]
      (is (and (<= 44.0 w) (<= 15.0 h)))
      (is (= [w h] (sky/box [39.0 10.9] 2.0)))))
  (testing "something nobody has said the look of is seen as well"
    (try
      (defs/add-content! "defs/ash.edn")
      (let [[ash] (sky/coming-down (under :pretend/ashfall noon) view 1000)]
        (is (every? some? ((juxt :rgb :strength :size :drops :gone) ash))))
      (finally (defs/remove-content! "defs/ash.edn")))))

(deftest a-bolt-ends-where-it-struck
  (let [lines (sky/bolt [7 9] 100)
        [trunk branches] (split-at 12 lines)]
    (is (= [7.5 9.5] (drop 2 (last trunk))))
    (is (every? (fn [[a b]] (= (drop 2 a) (take 2 b))) (partition 2 1 trunk)) "in one piece")
    (is (<= (count lines) sky/most-lines))
    (is (every? (fn [[_ y0 _ y1]] (< y0 y1)) branches))
    (is (let [[x0 y0 x1 y1] (sky/lit-up lines)] (every? (fn [[a b c d]] (and (< x0 a x1) (< x0 c x1) (< y0 b y1) (< y0 d y1))) lines)))
    (is (= lines (sky/bolt [7 9] 100)))
    (is (not= lines (sky/bolt [7 9] 101)))))

(deftest snow-is-handed-over-in-bytes
  (is (nil? (snow-layer/depths (under :clear noon))))
  (is (= [0 127 -1] (take 3 (snow-layer/depths (assoc (under :clear noon) :snow (field/field 20 16 (int-array (concat [0 500 1000] (repeat 317 0))))))))))
