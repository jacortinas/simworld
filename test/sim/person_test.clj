(ns sim.person-test
  "Whose is what of a person: every key they have belongs to somebody, and nobody else writes it."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.entity     :as entity]
   [sim.person     :as person]
   [sim.plug       :as plug]
   [sim.rough-day  :as rough-day]
   [sim.simulation :as simulation]
   [sim.who-writes :as who-writes]))

(defn- play
  "What a rough day of so many `ticks` leaves behind, calling (see world) after each."
  [seed ticks see]
  (loop [world (rough-day/camp seed), n 0]
    (when (< n (long ticks))
      (let [world (simulation/tick (rough-day/befall world seed))]
        (see world)
        (recur world (inc n))))))

(deftest on-a-rough-day-everybody-writes-only-what-is-theirs
  (rough-day/fresh-content!)
  (let [had (volatile! #{})]
    (is (= {} (who-writes/wrong-writers
               (fn [] (play 2 4600 (fn [w] (vswap! had into (mapcat keys) (entity/pawns w)))))))
        "each is [key, what was running, its namespace]: it writes what sim.person says is somebody else's")
    (testing "and there is nothing of a person that is nobody's"
      (is (every? @had [:drafted :burning :mental-state :health :travel :social :carrying]) "the day had all kinds of things in it")
      (is (empty? (remove person/known? @had)) "put it at the point :person"))))

(deftest a-wrong-writer-is-found
  (let [write (fn [k f] (fn [w _] (reduce #(entity/update-entity %1 (:id %2) update k f) w (entity/colonists w))))
        found (fn [k f]
                (try
                  (plug/add! :tick/normal {:id ::meddler :order 106 :run (write k f)})
                  (into #{} (map (fn [[k by _]] [k by])) (keys (who-writes/wrong-writers #(play 2 3 identity))))
                  (finally (plug/remove! :tick/normal ::meddler))))]
    (is (= #{[:thoughts [:tick/normal ::meddler]]} (found :thoughts #(conj (vec %) {:def :sad :age 0}))))
    (is (= #{[:social [:tick/normal ::meddler]]} (found :social #(assoc % :about {}))))
    (is (= #{[:nobodys [:tick/normal ::meddler]]} (found :nobodys (constantly true))) "a key that nobody has put down")
    (testing "one that goes by the function is none"
      (is (= #{} (found :needs (fn [needs] (:needs (person/refresh {:needs needs} :food 0.1)))))))
    (testing "and nothing is left behind"
      (is (= #{} (found :thoughts identity)))
      (is (nil? (plug/entry :tick/normal ::meddler))))))

(deftest every-function-that-is-named-is-there
  (is (seq (person/functions)))
  (doseq [f (person/functions)] (is (fn? @(requiring-resolve f)) (str f))))

(deftest a-need-is-never-more-than-full
  (is (= {:needs {:food 1.0}} (person/refresh {:needs {:food 0.7}} :food 0.9)))
  (is (= 0.5 (get-in (person/refresh {:needs {:food 0.25}} :food 0.25) [:needs :food]))))
