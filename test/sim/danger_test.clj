(ns sim.danger-test
  "How bad a danger is follows from its size: at the ordinary size it is as it always was, and each
   level of difficulty makes it worse than the one before."
  (:require
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing]]
   [sim.curve        :as curve]
   [sim.danger       :as danger]
   [sim.defs         :as defs]
   [sim.events       :as events]
   [sim.letters      :as letters]
   [lightning.lightning    :as lightning]
   [sim.storyteller]
   [sim.terms        :as terms]
   [sim.weather      :as weather]
   [sim.world        :as world]))

(defn- colony [level]
  (assoc (world/initial-world {:width 80 :height 80 :seed 5}) :clock 600 :storyteller {:def :nobody} :terms {:difficulty level}))

(defn- under [level id & [times]]
  (events/handle (colony level) (events/event :incident (cond-> {:incident id} times (assoc :times times)))))

(defn- lingering [level id & [times]]
  (let [{:keys [since until hard]} (first (:active-incidents (under level id times)))]
    {:hard hard :lasts (- until since)}))

(def ^:private levels (map :id (terms/levels)))

(deftest every-curve-of-a-danger-rises-and-is-one-at-the-ordinary-size
  (doseq [[id {:keys [by-size danger]}] (defs/all :incident)
          [what points] by-size]
    (is danger (str id " has a size, so it is a danger"))
    (is (= 1.0 (curve/at points 1)) (str id what))
    (is (apply < (map first points)) (str id what))
    (is (apply < (map second points)) (str id what))))

(deftest only-a-danger-has-a-size
  (is (= 2.2 (danger/size (colony :cruel) :cold-snap 1.0)))
  (is (= 1.1 (danger/size (colony :cruel) :cold-snap 0.5)))
  (is (= 1.0 (danger/size (colony :cruel) :resource-drop 0.5)))
  (is (= 1.0 (danger/size (colony :cruel) :nothing-known 0.5))))

(deftest the-ordinary-level-is-as-it-always-was
  (doseq [id [:cold-snap :heat-wave]
          :let [{:keys [hard lasts]} (lingering :fair id)]]
    (is (= 1.0 hard))
    (is (<= 45000 lasts 105000)))
  (let [w (update (under :fair :cold-snap) :clock + 20000)]
    (is (= (weather/degrees w) (weather/degrees (update-in w [:active-incidents 0] dissoc :hard))))))

(deftest each-level-is-worse-than-the-one-before
  (doseq [id [:cold-snap :heat-wave]
          :let [all (map #(lingering % id) levels)]]
    (is (apply < (map :hard all)))
    (is (apply < (map :lasts all))))
  (let [storms (map #(:weather (under % :flashstorm)) levels)]
    (is (apply < (map :lasts storms)))
    (is (apply < (map :hard storms)))))

(deftest what-is-under-way-keeps-the-size-it-began-with
  (let [w      (update (under :fair :cold-snap) :clock + 20000)
        change #(assoc % :terms {:difficulty :cruel})]
    (is (= (weather/degrees w) (weather/degrees (change w))))
    (is (= (:active-incidents w) (:active-incidents (change w))))))

(deftest lightning-strikes-as-often-as-the-storm-is-hard
  (let [strikes (fn [hard]
                  (let [w (weather/put-on (colony :fair) :rainy-storm {:hard hard :lasts 900000})]
                    (count (mapcat (fn [t] (:events (lightning/lightning-system (assoc w :clock t :events []) nil))) (range 5000 65000)))))]
    (is (< 1.7 (/ (strikes 2.0) (double (strikes nil))) 2.3)))
  (testing "to its end, while the next weather is setting in"
    (let [w (-> (colony :fair) (weather/put-on :flashstorm {:hard 2.0}) (update :clock + 1000) (weather/put-on :clear nil))]
      (is (= [2.0 nil] (map :hard (weather/parts w)))))))

(deftest the-letter-says-how-bad-it-will-be-and-no-more
  (let [letter #(first (letters/letters (under % :cold-snap)))]
    (is (= :cold-snap (:def (letter :fair))))
    (is (str/includes? (letters/body (letter :fair)) "down to -3°F"))
    (is (str/includes? (letters/body (letter :cruel)) "down to -22°F"))
    (is (= :cold-spell (:def (letter :gentle))) "which kills nobody")
    (is (str/includes? (letters/body (letter :gentle)) "down to 28°F"))
    (is (str/includes? (letters/body (first (letters/letters (under :fair :heat-wave)))) "up to 100°F")))
  (testing "and leaves no blank"
    (is (every? #(not (re-find #"\{" (letters/body (first (letters/letters (under % :cold-snap)))))) levels))))
