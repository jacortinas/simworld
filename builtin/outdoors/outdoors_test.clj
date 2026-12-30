(ns outdoors.outdoors-test
  "What rain does to people, and what they do about it."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.mood        :as mood]
   [sim.roof        :as roof]
   [sim.simulation  :as simulation]
   [sim.stats       :as stats]
   [sim.think       :as think]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private noon 7500)

(defn- meadow
  "24 by 16, with a roof on four posts over the cells from [2 2] to [6 6], and Ana on `cell`."
  [cell]
  (let [w (reduce (fn [w post] (entity/add-entity w (entity/make-built :wall post)))
                  (assoc (world/initial-world {:width 24 :height 16}) :clock noon)
                  [[2 2] [6 2] [2 6] [6 6]])]
    (entity/add-entity (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (for [x (range 2 7) y (range 2 7)] [x y]))
                       (assoc (entity/make-pawn "Ana" cell) :needs {:food 1.0 :rest 1.0}))))

(defn- under
  "`world` with nothing but `kind` for days, all of it there already."
  [world kind]
  (assoc world :weather {:kind kind :last kind :since 0 :lasts 900000}))

(defn- ana [world] (first (entity/colonists world)))
(defn- ticks [world n] (nth (iterate simulation/tick world) n))
(defn- speed [world] (stats/stat-now world (ana world) :move-speed))

(deftest bad-weather-is-slow-to-walk-in-but-not-under-a-roof
  (let [out (meadow [12 8]) in (meadow [4 4])
        share (fn [w kind] (/ (double (Math/round (* 100 (/ (speed (under w kind)) (speed (under w :clear)))))) 100))]
    (is (= [0.9 0.8 0.8 1.0 1.0] (map #(share out %) [:rain :rainy-storm :heavy-snow :light-snow :fog])))
    (is (= [1.0 1.0] (map #(share in %) [:rain :rainy-storm])))))

(deftest whoever-was-out-in-the-rain-is-soaked-for-a-while
  (let [soaked? (fn [w] (boolean (some #(= :soaked (:def %)) (:thoughts (ana w)))))
        stands  (fn [w] (entity/update-entity w (:id (ana w)) assoc :idle-until 999999))
        after   (fn [cell kind] (ticks (stands (under (meadow cell) kind)) 130))]
    (is (soaked? (after [12 8] :rain)))
    (is (not (soaked? (after [12 8] :heavy-snow))) "snow is dry")
    (is (not (soaked? (after [4 4] :rain))) "and a roof keeps it off")
    (let [w (after [12 8] :rain)]
      (is (= -0.03 (:offset (first (mood/memory-thoughts (ana w))))))
      (is (= 1 (count (:thoughts (ana (ticks w 400))))) "once, however long it rains")
      (is (not (soaked? (ticks (under w :clear) 3300))) "a tenth of a day later they are dry"))))

(deftest who-has-nothing-to-do-keeps-out-of-the-rain
  (let [goal    (fn [w] (:target (think/deliberate w (ana w))))
        goals   (fn [w] (keep #(goal (assoc w :clock (+ noon (long %)))) (range 60)))
        roofed? (fn [w [x y]] (roof/roofed? w x y))
        near    (meadow [8 8])]
    (is (< 40 (count (goals (under near :rain)))))
    (is (every? #(roofed? near %) (goals (under near :rain))))
    (is (some #(not (roofed? near %)) (goals (under near :clear))))
    (testing "without a roof they stroll about in it"
      (let [bare (reduce (fn [w [x y]] (roof/set-roof-in w x y nil)) near (for [x (range 2 7) y (range 2 7)] [x y]))]
        (is (seq (goals (under bare :rain))))))))

(deftest ash-slows-people-too
  (try
    (defs/add-content! "defs/ash.edn")
    (let [w (meadow [12 8])]
      (is (= 0.5 (/ (speed (under w :pretend/ashfall)) (speed (under w :clear))))))
    (finally (defs/remove-content! "defs/ash.edn"))))
