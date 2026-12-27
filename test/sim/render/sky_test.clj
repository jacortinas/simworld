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

(deftest what-comes-down-is-drawn-by-its-own-numbers
  (is (empty? (sky/coming-down (under :fog noon) 0)))
  (let [[rain :as all] (sky/coming-down (under :rain noon) 1000)
        [snow]         (sky/coming-down (under :heavy-snow noon) 1000)]
    (is (= 1 (count all)))
    (is (< (:amount rain) (:amount snow)))
    (doseq [{[dx dy] :along} [rain snow]]
      (is (pos? dy) "down it goes")
      (is (< 0.999 (Math/hypot dx dy) 1.001)))
    (testing "and at one speed, however long the game has lasted"
      (doseq [ms [1000 (* 1000 3600 400)]
              :let [gone #(:gone (first (sky/coming-down (under :rain noon) (+ ms %))))]]
        (is (< 0.17 (mod (- (gone 16) (gone 0)) sky/period) 0.18)))))
  (testing "something nobody has said the look of is seen as well"
    (defs/add-content! "defs/ash.edn")
    (let [[ash] (sky/coming-down (under :pretend/ashfall noon) 1000)]
      (is (every? some? ((juxt :rgb :strength :size :apart :gone) ash))))))

(deftest a-bolt-ends-where-it-struck
  (let [lines (sky/bolt [7 9] 100)
        [trunk branches] (split-at 12 lines)]
    (is (= [7.5 9.5] (drop 2 (last trunk))))
    (is (every? (fn [[a b]] (= (drop 2 a) (take 2 b))) (partition 2 1 trunk)) "in one piece")
    (is (<= (count lines) sky/most-lines))
    (is (every? (fn [[_ y0 _ y1]] (< y0 y1)) branches))
    (is (= lines (sky/bolt [7 9] 100)))
    (is (not= lines (sky/bolt [7 9] 101)))))

(deftest snow-is-handed-over-in-bytes
  (is (nil? (snow-layer/depths (under :clear noon))))
  (is (= [0 127 -1] (take 3 (snow-layer/depths (assoc (under :clear noon) :snow (field/field 20 16 (int-array (concat [0 500 1000] (repeat 317 0))))))))))
