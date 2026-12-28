(ns sim.record.written-test
  "Who writes what: each kind of fact out of the game itself, with its people and what it came
   from."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.events         :as events]
   [sim.job            :as job]
   [sim.record         :as record]
   [sim.research       :as research]
   [sim.schedule       :as schedule]
   [sim.simulation     :as simulation]
   [sim.trigger        :as trigger]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- worlds, and what was written in them --------------------------------------------------

(defn- camp
  "A meadow with these things and people on it, whose ids are 1, 2, 3... Nobody tells a story there."
  [& entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 20 :seed 3}) :clock 1000 :storyteller {:def :nobody})
          entities))

(defn- pawn [name x & {:as more}]
  (merge (dissoc (entity/make-pawn name [x 5]) :traits) {:age 30 :needs {:food 1.0 :rest 1.0 :recreation 1.0}} more))

(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- hear [w type extras] (events/handle w (events/event type extras)))

(defn- written
  "The facts of `kind` in `w`, without what is the same for all."
  [w kind]
  (into [] (comp (filter #(= kind (:kind %))) (map #(dissoc % :id :kind :at :last)))
        (vals (:facts (:record w)))))

;; --- what happens once, or often -----------------------------------------------------------

(deftest whoever-begins-and-whoever-joins
  (let [w (ticks (camp (pawn "Ana" 5) (pawn "Bo" 6) (pawn "Cy" 30 :faction :kilners :mind :traveler)) 2)]
    (is (= [{:who 1} {:who 2}] (written w :founded)))
    (is (= [{:who 2}] (written (hear w :joined {:pawn 2}) :joined))))
  (is (= [] (written (ticks (assoc (camp (pawn "Ana" 5)) :clock 90000) 2) :founded)) "in an older game nobody can say"))

(deftest whoever-helps
  (let [w (camp (pawn "Ana" 5) (pawn "Bo" 6))]
    (is (= [{:who 1 :to 2 :times 2}] (written (-> w (hear :tended {:pawn 1 :patient 2}) (hear :tended {:pawn 1 :patient 2})) :tended)))
    (is (= [{:who 1 :to 2}] (written (hear w :rescued {:pawn 1 :patient 2}) :carried)))
    (is (= [] (written (hear w :tended {:pawn 1 :patient 1}) :tended)) "to dress one's own wounds is nothing to tell")))

(deftest whoever-opens-something
  (let [crate (assoc (entity/make-built :old-crate [8 5]) :holds {:goods {:wood 5}} :open? true)
        w     (ticks (camp (pawn "Ana" 5) crate) 1000)]
    (is (= [{:who 1 :thing :old-crate}] (written w :opened)))))

(deftest whoever-feeds-the-fire
  (let [low (assoc (entity/make-built :campfire [12 5]) :burns-until 2000)
        w   (ticks (camp (pawn "Ana" 5) low (entity/make-item :wood [8 5] 30)) 1000)]
    (is (= [{:who 1}] (written w :fed-fire)))))

(deftest whoever-drops-where-they-stand
  (let [w     (camp (pawn "Ana" 5 :needs {:food 1.0 :rest 0.0 :recreation 1.0} :spent-since -90000))
        looks (for [clock (range 40000) :when (schedule/due? clock (:rare schedule/bands) 1)]
                (simulation/collapse-system (assoc w :clock clock) nil))]
    (is (= #{[] [{:who 1}]} (set (map #(written % :fell-asleep) looks))) "some time or other")
    (is (every? #(= (seq (written % :fell-asleep)) (when (= :sleep (:type (:job (entity/entity % 1)))) [{:who 1}])) looks))))

(deftest whoever-worked-it-out
  (let [start (-> (camp (pawn "Ana" 5) (pawn "Bo" 9) (entity/make-built :research-bench [7 5]))
                  (research/choose :stonework))
        w     (ticks start 500)
        by    (get-in w [:research :by :stonework])]
    (is (= 1 (count by)) "one seat, one of them")
    (is (= (research/points w :stonework) (reduce + (vals by))) "every point is somebody's")
    (testing "the fact names whoever did most, and what each did is forgotten"
      (let [w (research/finish (assoc-in w [:research :by :stonework] {1 20.0 2 30.5}) :stonework)]
        (is (= [{:who 2 :node :stonework}] (written w :learned)))
        (is (= {} (get-in w [:research :by])))))
    (testing "and nobody if whoever that was is no more, or was never known"
      (is (= [] (written (research/finish (assoc-in w [:research :by :stonework] {1 20.0 9 30.5}) :stonework) :learned)))
      (is (= [] (written (research/finish start :stonework) :learned))))))

(deftest whoever-comes-upon-something
  (let [area (fn [script] {:script script :place [5 4 3 3] :area [4 3 5 5] :targets []})
        come (fn [script] (written (trigger/trigger-system (assoc (camp (pawn "Ana" 5)) :clock 0 :triggers [(area script)]) nil) :found))]
    (is (= [{:who 1 :what "an old storehouse"}] (come :storehouse-found)))
    (is (= [{:who 1 :what "a cave"}] (come :cave-found)))
    (is (= [] (come :cave-end)))))

(deftest what-comes-from-elsewhere
  (let [w (hear (camp (pawn "Ana" 5)) :incident {:incident :resource-drop})]
    (is (= 1 (count (written w :pods))))
    (is (= #{:thing :count :cell} (set (keys (first (written w :pods)))))))
  (let [w (hear (camp (pawn "Ana" 5)) :incident {:incident :travelers-pass})]
    (is (= [{:people (:faction (first (remove entity/ours? (entity/pawns w)))) :party 1}] (written w :guests)))))
