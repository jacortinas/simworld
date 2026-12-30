(ns sim.announced-test
  "What the core announces (the list in sim.events): that it is, once, and what is said."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.dying]
   [sim.eating      :as eating]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.plug        :as plug]
   [sim.simulation  :as simulation]
   [sim.tick-delta  :as td]
   [sim.world       :as world]))

;; --- what a job announces ----------------------------------------------------------

(defn- colony [& things]
  (reduce entity/add-entity (world/initial-world {:width 12 :height 12}) things))

(defn- told
  "The events in the queue once `pawn` 1 has done `job`, and the world then."
  [world job]
  (loop [w (entity/update-entity world 1 assoc :job job), n 0]
    (let [pawn (entity/entity w 1)]
      (if (or (job/done? (:job pawn)) (= n 2000))
        [(:events w) w]
        (recur (td/apply-delta w (job/advance-delta w pawn)) (inc n))))))

(def ^:private ana (assoc (entity/make-pawn "Ana" [4 5]) :needs {:food 0.1}))

(deftest what-somebody-built-and-took-down
  (let [[events _] (told (colony ana (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5})) (job/construct 2 [4 5]))]
    (is (= [{:type :built :pawn 1 :thing :wall :id 2}] events)))
  (let [grave (assoc (entity/make-built :bed [5 5]) :deconstruct? true :lies-here {:name "Bo"})
        [[event & more] w] (told (colony ana grave) (job/deconstruct 2 [4 5]))]
    (is (nil? (entity/entity w 2)))
    (is (nil? more))
    (is (= [:taken-down 1] ((juxt :type :pawn) event)))
    (is (= (assoc grave :id 2) (:thing event)) "as it was, with whatever was kept in it")))

(deftest what-somebody-got-from-a-plant
  (let [chop (assoc (job/chop 2 [4 5]) :phase :chop)
        fell (fn [plant] (first (told (colony ana (assoc plant :chop? true)) chop)))]
    (is (= [{:type :harvested :pawn 1 :gives {:wood 46} :of :oak}] (map #(assoc % :of :oak) (fell (entity/make-tree [5 5] 1.0)))))
    (is (= [{:type :harvested :pawn 1 :gives {:berries 10} :of :berry-bush}] (fell (entity/make-flora :berry-bush [5 5] 1.0))))
    (is (empty? (fell (entity/make-tree [5 5] 0.1))) "a sapling gives nothing, and nothing is told")))

(deftest what-somebody-ate
  (let [meal (entity/make-item :food [4 5])
        [[event & more] _] (told (colony ana meal) (eating/eat 2))]
    (is (nil? more))
    (is (= [:ate 1 [4 5]] ((juxt :type :pawn :at) event)))
    (is (= [:food 1] ((juxt :def #(:count % 1)) (:food event))) "it is gone, so this is what it was"))
  (testing "whoever is fed is who ate"
    (let [[events _] (told (colony ana (entity/make-item :food [4 5]) (assoc (entity/make-pawn "Bo" [5 5]) :needs {:food 0.1} :blood 0.2))
                           (eating/feed 3 2 [4 5]))]
      (is (= [[:ate 3 [5 5]]] (map (juxt :type :pawn :at) events))))))

;; --- who bleeds to death ------------------------------------------------------------

(def ^:private deep {:def :cut :part :torso :severity 28.0 :age 0 :tended? false})

(defn- person [name pos & {:as more}]
  (merge (entity/make-pawn name pos) {:needs {:food 1.0 :rest 1.0}} more))

(def ^:private heard (atom []))

(defn- hearing
  "What is told of the dying while `f` runs."
  [f]
  (reset! heard [])
  (plug/add! :event {:id ::ear :on :dying :hear (fn [w e] (swap! heard conj e) w)})
  (try (f) @heard (finally (plug/remove! :event ::ear))))

(defn- ticks [world n] (nth (iterate simulation/tick world) n))
(def ^:private rare 125)

(deftest who-bleeds-to-death-with-nobody-to-help-is-told-of-once
  (let [ana   (person "Ana" [4 4] :health [deep])
        alone (colony ana)
        [{:keys [pawn of until]} & more] (hearing #(ticks alone (* 8 rare)))]
    (is (= [1 :bled] [pawn of]))
    (is (nil? more) "once, however long it lasts")
    (is (health/bleeding-out? (entity/entity (ticks alone (* 8 rare)) 1)))
    (testing "and the guess is a fair one"
      (let [died (loop [w alone] (if (entity/entity w 1) (recur (simulation/tick w)) (:clock w)))]
        (is (< 0.8 (/ (double died) (long until)) 1.2) [died until])))
    (testing "somebody may be there who cannot help"
      (doseq [[why bo] {"no doctor" {:work-priorities {:doctor 0}}
                        "asleep"    {:job (job/sleep nil) :needs {:food 1.0 :rest 0.1 :recreation 1.0}}
                        "down"      {:blood 0.2}
                        "broken"    {:mental-state {:id :sad-wander :age 0}}}]
        (is (= [1] (map :pawn (hearing #(ticks (colony ana (person "Bo" [9 9] bo)) (inc rare))))) why)))
    (testing "but nobody is told while there is help"
      (is (empty? (hearing #(ticks (colony ana (person "Bo" [9 9])) (inc rare)))))
      (is (empty? (hearing #(ticks (colony ana (person "Bo" [9 9] :drafted {:since 0})) (inc rare)))) "who is drafted can be sent"))
    (testing "nor of whoever is not awake to hear it"
      (is (empty? (hearing #(ticks (colony (assoc ana :blood 0.35)) (inc rare))))))
    (testing "nor of a scratch"
      (is (empty? (hearing #(ticks (colony (person "Ana" [4 4] :health [(assoc deep :severity 1.0)])) (inc rare))))))))

(deftest whoever-was-saved-can-come-to-it-again
  (let [w      (ticks (colony (person "Ana" [4 4] :health [deep])) (inc rare))
        wound  #(entity/update-entity %1 1 assoc :health %2)
        saved  (ticks (wound w [(assoc deep :tended? true :tend-quality 0.5)]) rare)]
    (is (:told-dying (entity/entity w 1)))
    (is (not (contains? (entity/entity saved 1) :told-dying)))
    (is (= [1] (map :pawn (hearing #(ticks (wound saved [deep]) (inc rare))))))))
