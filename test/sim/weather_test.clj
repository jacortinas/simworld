(ns sim.weather-test
  "What the weather is, how one kind turns into the next, and that a kind nobody has heard of is
   only an entry in EDN. How warm it is on ordinary days and in a cold snap is in
   farming.farming-test, where it matters most."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs     :as defs]
   [sim.events   :as events]
   [sim.plug     :as plug]
   [sim.save     :as save]
   [sim.weather  :as weather]
   [sim.world    :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day 30000)
(def ^:private look 100)

(defn- place [seed] (world/initial-world {:width 4 :height 4 :seed seed}))

(defn- days
  "`world` at every look of `n` days in which there is nothing but weather, `now` making it what it is
   at each of them."
  ([world n] (days world n identity))
  ([world n now]
   (reductions (fn [w tick] (weather/weather-system (now (assoc w :clock (+ (long (:clock world)) (* (long tick) (long look))))) nil))
               world
               (range 1 (inc (quot (* (long n) (long day)) (long look)))))))

(defn- in-snap
  "`world` in the middle of a long cold snap."
  [world]
  (assoc world :active-incidents [{:def :cold-snap :since -90000 :until 90000000}]))

(defn- turned-to
  "`world` with `kind` having come all the way."
  [world kind]
  (update (weather/put-on world kind nil) :clock + 5000))

(defn- spells
  "Every weather there was in `worlds`, one after another."
  [worlds]
  (map (comp :weather first) (partition-by (comp :since :weather) worlds)))

(defn- near? [a b] (< (abs (- (double a) (double b))) 1e-6))

(defn- called [world] (:label (weather/shown world)))

(defmacro ^:private with-ash [& body]
  `(try (defs/add-content! "defs/ash.edn") ~@body (finally (defs/remove-content! "defs/ash.edn"))))

;; --- one after another ---------------------------------------------------------

(deftest the-same-seed-has-the-same-weather
  (let [story #(mapv :weather (days (place %) 40))]
    (is (= (story 3) (story 3)))
    (is (not= (story 3) (story 4)))))

(deftest it-starts-out-clear-and-harmless
  (doseq [seed (range 30)]
    (let [worlds (days (place seed) 8)]
      (is (= :clear (:kind (:weather (first worlds)))))
      (is (not-any? #(:strikes (defs/entry :weather (:kind %))) (spells (butlast worlds))) "no storm in the first eight days"))))

(deftest it-rains-and-storms-as-often-as-in-a-temperate-forest
  (let [seeds  (range 24)
        runs   (map #(rest (days (place %) 200)) seeds)
        tally  (fn [f] (/ (double (reduce + (map f runs))) (count seeds)))
        wet    (tally (fn [ws] (/ (count (filter #(< 0.5 (weather/falling %)) ws)) (double (count ws)))))
        storms (tally (fn [ws] (count (filter #(:strikes (defs/entry :weather (:kind %))) (spells ws)))))]
    ;; 24 parts of weight: 4 of them wet, 2 stormy, and a draw every 1.4 days
    (is (< 0.12 wet 0.18) (str "it rains a seventh of the time: " wet))
    (is (< 9.0 storms 14.0) (str "a dozen storms in 200 days: " storms))
    (is (every? #(zero? (weather/snowing %)) (apply concat runs)) "and it never snows while it is mild")))

(deftest what-comes-again-is-only-the-usual
  (doseq [[a b] (partition 2 1 (spells (days (place 5) 200)))]
    (is (or (= :clear (:kind b)) (not= (:kind a) (:kind b))))
    (is (= (:kind a) (:last b)))))

(deftest it-snows-in-frost-and-only-then
  (let [runs (map #(rest (days (in-snap (assoc (place %) :clock 300000)) 3)) (range 40))]
    (is (< 0.75 (/ (count (filter (fn [ws] (some #(< 0.5 (weather/snowing %)) ws)) runs)) 40.0)) "most cold snaps bring snow")
    (is (every? #(zero? (weather/falling %)) (apply concat (map #(drop 100 %) runs))) "and never rain, but for what was falling"))
  (testing "snow does not outlast the frost for long"
    (let [w     (turned-to (in-snap (place 1)) :heavy-snow)
          thaw  (days (dissoc (assoc-in w [:weather :lasts] 60000) :active-incidents) 1)]
      (is (= 60000 (:lasts (:weather (first thaw)))))
      (is (some #(not= :heavy-snow (:kind (:weather %))) (take 151 thaw)) "a quarter of its time, 15000 ticks"))))

(deftest one-kind-turns-into-the-next
  (let [w  (assoc-in (place 1) [:weather :kind] :clear)
        w  (weather/put-on (assoc w :clock 1000) :rainy-storm nil)
        at (fn [ticks] (assoc w :clock (+ 1000 (long ticks))))]
    (is (= [0.0 0.5 1.0 1.0] (map #(weather/falling (at %)) [0 1000 2000 9000])))
    (is (near? 0.9 (weather/blend (at 1000) #(:pace % 1.0))))
    (is (= ["Clear" "Thunderstorm"] (map #(called (at %)) [900 1100])))
    (testing "and snow is not water"
      (let [s (turned-to (place 1) :heavy-snow)]
        (is (= [0.0 1.2] [(weather/falling s) (weather/snowing s)]))))))

(deftest what-had-hardly-begun-is-soon-forgotten
  (let [w (weather/put-on (assoc (place 1) :clock 1000) :rain nil)
        w (weather/put-on (assoc w :clock 1200) :flashstorm nil)]
    (is (= :clear (:last (:weather w))))
    (is (every? #(zero? (weather/falling (assoc w :clock %))) (range 1200 4000 50)) "and it does not pour all at once")))

(deftest a-world-without-weather-is-calm
  (let [bare {:clock 7}]
    (is (= [0.0 0.0 "Clear"] [(weather/falling bare) (weather/snowing bare) (called bare)]))
    (is (every? double? (weather/wind bare)))))

;; --- who has a say ---------------------------------------------------------------

(deftest anybody-can-have-a-say-in-what-comes
  (let [w     (assoc (place 2) :clock 300000)
        dry   (weather/odds w)
        falls (fn [id] (contains? (:falls (defs/entry :weather id)) :water))]
    (is (= {:clear 18.0 :fog 1.0 :rain 2.0 :foggy-rain 1.0 :dry-storm 1.0 :rainy-storm 1.0} dry))
    (try
      (plug/add! :weather-odds {:id :pretend/smoke :factor (fn [_ kind] (if (falls kind) 15 1))})
      (is (= 60.0 (reduce + (map val (filter (comp falls key) (weather/odds w))))))
      (let [first-rain (fn [seed] (count (take-while #(zero? (weather/falling %)) (days (assoc (place seed) :clock 300000) 10))))
            mean       (/ (reduce + (map first-rain (range 40))) 40.0)]
        (is (< (* mean (long look)) day) "with that much in favor of rain it does not take its time"))
      (finally (plug/remove! :weather-odds :pretend/smoke)))))

(deftest anybody-can-call-a-storm
  (let [w (events/handle (assoc (place 1) :clock 100) {:type :weather :kind :flashstorm :lasts 900 :over {:at [2 2] :radius 1}})]
    (is (= {:kind :flashstorm :last :clear :since 100 :lasts 900 :over {:at [2 2] :radius 1}} (:weather w)))
    (is (= #{:clear :fog} (set (keys (weather/odds w)))) "and dry weather comes after it")
    (is (= "Flashstorm" (called (assoc w :clock 400))) "it is there in no time")
    (is (contains? #{:clear :fog} (:kind (:weather (last (days w 1))))) "and passes"))
  (testing "and a kind that says :within finds a place for itself"
    (let [{:keys [at radius]} (:over (:weather (events/handle (place 1) (events/event :weather {:kind :flashstorm}))))]
      (is (= 2 (count at)))
      (is (<= 45 radius 60))))
  (is (= (place 1) (events/handle (place 1) {:type :weather :kind :no-such-weather}))))

;; --- a kind nobody has heard of ----------------------------------------------------

(deftest ash-is-only-an-entry
  (with-ash
    (let [worlds (days (place 1) 10)
          ash    #(weather/falls % :pretend/ash)]
      (is (< 0.69 (apply max (map ash worlds)) 0.71) "it comes, and falls")
      (is (some #(= "Ashfall" (called %)) worlds))
      (is (some zero? (map ash (drop-while #(zero? (ash %)) worlds))) "and it goes")
      (is (every? #(= [0.0 0.0] [(weather/falling %) (weather/snowing %)]) worlds) "it is neither rain nor snow"))))

;; --- the wind ----------------------------------------------------------------------

(defn- strength [[dx dy]] (Math/hypot dx dy))

(deftest the-wind-turns-slowly-and-is-strong-in-storms
  (let [w     (assoc (place 1) :clock 0)
        winds (fn [w] (mapv #(weather/wind (assoc w :clock (* 100 (long %)))) (range 3000)))
        calm  (winds w)
        storm (winds (assoc w :weather {:kind :dry-storm :last :dry-storm :since 0 :lasts 1}))
        turn  (fn [[ax ay :as a] [bx by :as b]]
                (Math/acos (max -1.0 (min 1.0 (/ (+ (* ax bx) (* ay by)) (* (strength a) (strength b)))))))]
    (is (< 0.8 (/ (reduce + (map strength calm)) 3000) 1.4) "a breath of air, a cell a second")
    (is (>= (apply min (map strength storm)) 2.499))
    (is (< (apply max (map turn calm (rest calm))) 0.1) "no more than six degrees in three seconds")
    (is (< 3.0 (apply max (map #(turn (first calm) %) calm))) "but in ten days it has come from everywhere")))

(deftest it-is-kept
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-weather-test")]
    (let [w (turned-to (place 1) :rain)]
      (save/save! w "wet")
      (is (= (:weather w) (:weather (save/load! "wet"))))
      (save/save! (dissoc w :weather) "old")
      (is (= "Clear" (called (save/load! "old")))))))
