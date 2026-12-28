(ns sim.rhythm-test
  "The clocks of the storytellers, by numbers alone."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs     :as defs]
   [sim.rhythm   :as rhythm]))

(def ^:private day 30000)

(defn- beats
  "[[tick beat] ...] of `clock` in so many days, looked at every `step` ticks. There is never any danger
   but what it brings itself."
  [clock seed days & [step]]
  (let [step (or step 600)]
    (loop [tick 0, last-danger 0, out []]
      (if (< (* days day) tick)
        out
        (let [beat (rhythm/due clock {:tick tick :step step :quiet (- tick last-danger) :seed seed})]
          (recur (+ tick step)
                 (if (= :danger (:of beat)) tick last-danger)
                 (cond-> out beat (conj [tick beat]))))))))

(deftest once-is-once
  (is (= [[132000 {:of :calm :times 1.0}]] (beats {:kind :once :of :calm :at 132000} 1 60)))
  (is (= [132000] (map first (beats {:kind :once :at 131999} 1 60))) "at the first look after it"))

(deftest dice-fall-as-often-as-they-should-however-often-one-looks
  (let [clock {:kind :mean-time :from day :mtb (* 3 day)}
        mean  (fn [step] (/ (count (mapcat #(beats clock % 61 step) (range 60))) 60.0))]
    (is (< 18 (mean 600) 22))
    (is (< 18 (mean 1500) 22))
    (is (every? #(<= day (first %)) (mapcat #(beats clock % 20) (range 30))))))

(deftest after-a-long-quiet-a-danger-is-certain
  (let [clock {:kind :mean-time :from 0 :mtb (* 900 day) :drought (* 13 day)}]
    (is (every? #(= [13 26 39 52] (map (comp (fn [t] (quot t day)) first) (filter (comp #{:danger} :of second) %)))
                (map #(beats clock % 60) (range 5))))))

(deftest a-cycle-builds-up-to-a-peak-and-rests
  (let [clock {:kind :cycle :of :danger :from (* 11 day) :on (* 5 day) :off (* 6 day) :count [1 3] :apart 45000}]
    (doseq [seed (range 40)
            :let [rounds (vals (group-by #(quot (- (first %) (* 11 day)) (* 11 day)) (beats clock seed 120)))]]
      (is (every? #(<= 1 (count %) 3) rounds))
      (is (every? #(<= (* 11 day) (first (first %))) rounds))
      (doseq [round rounds]
        (is (every? #(< (mod (- (first %) (* 11 day)) (* 11 day)) (+ (* 5 day) 600)) round) "nothing in the time of rest")
        (is (every? #(<= 44400 %) (map - (map first (rest round)) (map first round))) "nor too close to each other"))
      (is (every? #(= :great (:rather (second (last %)))) (butlast rounds)) "the last is the worst")
      (is (every? #(= :lesser (:rather (second %))) (mapcat butlast rounds))))
    (is (= #{1 2 3} (into #{} (mapcat (fn [seed] (map count (vals (group-by #(quot (- (first %) (* 11 day)) (* 11 day)) (beats clock seed 120))))) (range 5)))))))

(deftest a-clock-gives-its-dangers-a-size
  (let [sizes (map (comp :times second) (mapcat #(beats {:kind :mean-time :mtb 6000 :size [0.5 1.5]} % 10) (range 20)))]
    (is (every? #(<= 0.5 % 1.5) sizes))
    (is (< 0.95 (/ (reduce + sizes) (count sizes)) 1.05))
    (is (< (apply min sizes) 0.55 1.45 (apply max sizes)))))

(deftest the-same-seed-is-the-same-clock-and-an-unknown-kind-stands-still
  (doseq [clock (mapcat :clocks (vals (defs/all :storyteller)))]
    (is (contains? (methods rhythm/beat) (:kind clock)))
    (is (= (beats clock 7 60) (beats clock 7 60))))
  (is (empty? (beats {:kind :sundial} 1 60))))
