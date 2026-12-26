(ns sim.together-test
  "Where one system meets another. Systems do not know each other, and their own tests cannot
   ask what happens when both have to do with the same person: that is asked here."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.events         :as events]
   [sim.simulation     :as simulation]
   [sim.social.brawl   :as brawl]
   [sim.systems]
   [sim.think          :as think]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- ours [name pos & kvs]
  (apply assoc (entity/make-pawn name pos) :needs {:food 1.0 :rest 1.0 :recreation 1.0} kvs))

(defn- camp [& pawns]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 40 :seed 5}) :clock 5000 :storyteller {:def :nobody})
          pawns))

(defn- named [w name] (first (filter #(= name (:name %)) (entity/pawns w))))

(defn- brawling [w a b] (brawl/start w (named w a) (named w b) "Because."))

(deftest nobody-lies-down-to-wait-for-a-doctor-who-is-brawling
  (let [w      (camp (ours "Ana" [10 10]) (ours "Bo" [14 10])
                     (ours "Cy" [20 20] :health [{:def :cut :part :torso :severity 6.0 :age 0 :tended? false}]))
        waits? (fn [w] (true? (:patient? (think/deliberate w (named w "Cy")))))]
    (is (waits? w))
    (is (not (waits? (brawling w "Ana" "Bo"))))))

(deftest whoever-brawls-has-no-ear-for-a-tale
  (let [w     (entity/spawn (camp (ours "Ana" [20 22]) (ours "Bo" [22 22]) (ours "Cy" [18 20])) (entity/make-built :campfire [20 20]))
        w     (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :idle-until 999999)) (first w) (entity/colonists (first w)))
        w     (simulation/tick (events/enqueue w (events/event :incident {:incident :visitors})))
        there (first (filter #(= :staying (:stage (some-> (first (get-in % [:travelers :parties])) val)))
                             (take 8000 (iterate simulation/tick w))))
        id    (key (first (get-in there [:travelers :parties])))
        ;; an hour has gone by, and they are at it whenever somebody might begin to tell
        w     (-> there
                  (assoc-in [:travelers :parties id :since] (- (:clock there) 1300))
                  (brawling "Ana" "Bo"))
        heard (fn [w] (set (for [p (entity/colonists w), t (:thoughts p) :when (= :tale-at-the-fire (:def t))] (:name p))))
        told  (first (filter #(get-in % [:travelers :parties id :told?]) (take 200 (iterate simulation/tick w))))]
    (is (some? there))
    (is (seq (brawl/brawls told)) "they still are")
    (is (= #{"Cy"} (heard told)))
    (testing "and Cy can say what it was about"
      (is (= [:tale] (map :kind (filter #(= :tale (:kind %)) (:log (:social (named (simulation/tick told) "Cy"))))))))))
