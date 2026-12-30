(ns breakdowns.told-test
  "What the player is told of who breaks down, and who may soon."
  (:require
   [breakdowns.breakdowns :as breakdowns]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.alerts   :as alerts]
   [sim.defs     :as defs]
   [sim.detail   :as detail]
   [sim.doing    :as doing]
   [sim.entity   :as entity]
   [sim.people   :as people]
   [sim.world    :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private broken {:mental-state {:id :sad-wander :age 0}})

(defn- colony
  "People with nothing else to be told of, one for each of `extra`: P0, P1..."
  [& extra]
  (reduce entity/add-entity
          (entity/add-entity (world/initial-world {:width 10 :height 10}) {:kind :item :def :food :count 40 :pos [1 1]})
          (map-indexed (fn [i m] (merge {:kind :pawn :name (str "P" i) :needs {:food 1.0 :rest 1.0 :recreation 1.0}} m)) extra)))

(defn- told [world] (remove #(= :advice (:severity %)) (alerts/alerts world)))

(deftest a-breakdown-is-told-by-its-name
  (let [[a & more] (told (colony broken))]
    (is (empty? more))
    (is (= [:mental-break :warn "P0: sad wandering" ["P0 broke down"]] ((juxt :id :severity :label :shorter) a))))
  (is (= ["2 have broken down"] (map :label (told (colony broken broken))))))

(deftest a-low-mood-warns-before-the-breakdown
  (let [risk (fn [& moods] (mapv (juxt :severity :label :pawn-id) (told (apply colony (map #(hash-map :mood %) moods)))))]
    (is (= [] (risk 0.35 0.6)))
    (is (= [:warn "P1 is unhappy"] (take 2 (first (risk 0.6 0.3)))))
    (is (= [[:critical "2 are close to breaking"]] (map #(take 2 %) (risk 0.3 0.1 0.1))) "the worse alert speaks for both")
    (is (= [[:critical "P0 is about to break"]] (map #(take 2 %) (risk 0.01))))
    (testing "not once they are breaking down"
      (is (= [:mental-break] (map :id (told (colony (assoc broken :mood 0.01)))))))))

(deftest it-is-what-is-wrong-with-them
  (let [says (fn [extra] (let [w (colony extra)] (:says (alerts/trouble w (first (entity/pawns w))))))]
    (is (= ["has broken down" "may break down" "is down"] (map says [broken {:mood 0.3} (assoc broken :blood 0.1)])))))

(deftest the-bar-of-their-mood-says-from-where-on-it-is-serious
  (let [w    (colony {:mood 0.9} {:mood 0.3} {:mood 0.01} (assoc broken :mood 0.9))
        mood (first (filter #(= :mood (:id %)) (people/bars (first (entity/pawns w)))))]
    (is (= [nil :warn :bad :warn] (map #(people/tone w % :mood) (entity/pawns w))))
    (is (= 0.35 ((:mark mood) (first (entity/pawns w)))))))

(deftest the-mood-tab-has-the-breakdown-on-top-and-the-line-at-the-end
  (let [rows (fn [m] (detail/rows nil (merge {:kind :pawn :needs {:food 0.2 :rest 0.8 :recreation 0.5}} m) :mood))]
    (is (= {:type :note :s "May break down below 35"} (last (rows {}))))
    (is (= {:type :header :s "Sad wandering" :tone :warn} (first (rows broken))))
    (is (= (rest (rows broken)) (rows {})))))

(deftest what-they-do-is-its-name
  (let [w (colony broken)]
    (is (= (breakdowns/break-label broken) (doing/says w (first (entity/pawns w)))))))
