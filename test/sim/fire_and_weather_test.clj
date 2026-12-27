(ns sim.fire-and-weather-test
  "Fire and the weather meet, and neither knows the other: rain and snow are wet, the wind takes the
   sparks along, lightning is flame, and a great fire has a say in what weather comes next."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.burning-ground :refer [after cells light mean plot room stack with-steady-weather]]
   [sim.elements       :as elements]
   [sim.events         :as events]
   [sim.field          :as field]
   [sim.fire           :as fire]
   [sim.weather        :as weather]
   [sim.wet            :as wet]))

(use-fixtures :once with-steady-weather)

(defn- in
  "`world` in the midst of weather of one `kind`."
  [world kind]
  (assoc world :weather {:kind kind :last kind :since -90000 :lasts 9000000}))

(defn- fires [w] (count (:fires w)))

(defn- meadow
  "A meadow on which three cells have burnt for `hours`."
  [seed hours]
  (-> (plot 61 :grass 14 seed) (light 1.0 [30 30] [31 30] [30 31]) (after hours)))

(def ^:private wildfire (delay (first (filter #(< 10 (fires %)) (pmap #(meadow % 2) (range 1 13))))))

(deftest rain-puts-out-what-has-no-roof
  (is (< (fires @wildfire) (fires (after @wildfire 1.5))) "left alone it grows")
  (is (zero? (fires (after (in @wildfire :rain) 3))))
  (let [store (-> (plot 25 :gravel 14)
                  (room [9 9] 7 :wall)
                  (stack :wood [9 9] [10 9] [3 3])
                  (light 1.0 [9 9] [10 9] [3 3])
                  (in :rain)
                  (after 2.5))]
    (is (= #{[9 9] [10 9]} (set (keys (:fires store)))) "but not under a roof")
    (is (< 100 (mean store (cells [9 9] 7))))))

(deftest what-lies-under-snow-is-wet
  (let [store (stack (plot 15 :gravel 2) :wood [7 7])
        snowy (fn [deep] (assoc store :snow (field/field 15 15 (int-array 225 (int (* 1000 deep))))))
        lit   #(fires (elements/pour (assoc % :clock 7) [[7 7]] {:flame 0.3}))]
    (is (= 0.5 (wet/share (snowy 0.5) [7 7])))
    (is (= 1.0 (wet/share (elements/pour (snowy 0.5) [[7 7]] {:wet 1000}) [7 7])) "the wetter of the two counts")
    (is (= 1 (some #{1} (map #(fires (elements/pour (assoc store :clock %) [[7 7]] {:flame 0.3})) (range 20)))))
    (is (zero? (lit (snowy 1.0))) "no spark lights it")
    (is (zero? (fires (after (light (snowy 1.0) 0.8 [7 7]) 1))) "and a fire there goes out")))

(deftest lightning-sets-the-grass-alight
  (let [struck #(events/apply-events % [(events/event :struck {:at [30 30]})])
        lit    (first (filter #(< 1 (fires %)) (map #(struck (plot 61 :grass 14 %)) (range 1 20))))]
    (is (some? lit))
    (testing "a thunderstorm puts out its own"
      (is (zero? (fires (after (in lit :rainy-storm) 2)))))
    (is (< 1 (fires (after (in lit :dry-storm) 2))) "a dry one does not")))

(deftest the-wind-takes-it-along
  (let [along (fn [seed]
                (let [w       (in (plot 61 :grass 14 seed) :dry-storm)
                      [wx wy] (weather/wind w)
                      burnt   (keys (:burnt (after (light w 1.0 [30 30] [31 30] [30 31]) 5)))]
                  (reduce + (map (fn [[x y]] (+ (* wx (- x 30)) (* wy (- y 30)))) burnt))))]
    (is (pos? (reduce + (pmap along (range 1 9)))))))

(deftest a-great-fire-brings-rain
  (let [w     (assoc (plot 61 :grass 14) :clock 300000)
        w     (in w :clear)
        great (apply light w 1.0 (cells [10 10] 9))
        rain  #(get (weather/odds %) :rain)]
    (is (< (fire/danger (light w 1.0 [5 5])) 90 (fire/danger great)))
    (is (= (rain w) (rain (light w 1.0 [5 5]))) "a small one does not")
    (is (= (* 15.0 (rain w)) (rain great)))
    (is (= (:fog (weather/odds w)) (:fog (weather/odds great))))))
