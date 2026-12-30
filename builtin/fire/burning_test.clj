(ns fire.burning-test
  "People and fire: how they catch it, what it does to them, and that they keep out of it."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.burning-ground :refer [cells light plot room stack with-steady-weather]]
   [sim.elements       :as elements]
   [sim.entity         :as entity]
   [fire.fire           :as fire]
   [sim.health         :as health]
   [sim.job            :as job]
   [sim.movement       :as movement]
   [sim.pathfinding    :as pathfinding]
   [sim.pathgrid       :as pathgrid]
   [sim.save           :as save]
   [sim.simulation     :as simulation]
   [sim.think          :as think]))

(use-fixtures :once with-steady-weather)

(defn- with-ana [w cell & {:as more}]
  (entity/add-entity w (merge (entity/make-pawn "Ana" cell) more)))

(defn- ana [w] (first (entity/pawns w)))
(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- burns [w] (count (filter #(= :burn (:def %)) (:health (ana w)))))

(defn- hot
  "`w` with air of so many degrees on `cells`."
  [w degrees cells]
  (elements/pour w cells {:warmth (- degrees 14)}))

(deftest who-is-on-fire-drops-everything-and-rolls-it-out
  (let [w  (-> (plot 21 :gravel 14)
               (with-ana [10 10])
               (stack :wood [10 11])
               (as-> w (job/assign w (:id (ana w)) (job/haul (:id (first (entity/items w))) [2 2])))
               (ticks 60))
        id (:id (ana w))
        w  (elements/pour w [(:pos (ana w))] {:flame 0.5})]
    (is (some? (:burning (ana w))))
    (is (nil? (:carrying (ana w))))
    (is (= :roll-about (:type (:job (ana (ticks w 2))))))
    (is (= "Ana" (:name (entity/entity w id))))
    (let [later (ticks w 90)]
      (is (nil? (:burning (ana later))))
      (is (<= 1 (burns later) 2) "it leaves a burn or two")
      (is (every? #(<= 1.0 (:severity %) 3.0) (:health (ana later)))))))

(deftest a-fire-reaches-who-is-in-it
  (let [asleep (-> (plot 21 :gravel 14) (stack :wood [10 10]) (light 1.0 [10 10])
                   (with-ana [10 10] :needs {:food 1.0 :rest 0.1} :job (job/sleep nil)))]
    (is (some #(:burning (ana %)) (take 80 (iterate simulation/tick asleep))))
    (let [later (ticks asleep 400)]
      (is (nil? (:burning (ana later))))
      (is (zero? (fire/size later (:pos (ana later)))) "and they get out of it")))
  (testing "a small one does not"
    (let [w (-> (plot 21 :gravel 14) (stack :wood [10 10]) (light 0.1 [10 10]) (with-ana [10 10]))]
      (is (not-any? #(:burning (ana %)) (take 80 (iterate simulation/tick w)))))))

(deftest who-is-down-burns-until-it-kills-them
  (let [w    (-> (plot 21 :gravel 14) (stack :wood [10 10]) (light 1.0 [10 10])
                 (with-ana [10 10] :health [{:def :cut :part :left-leg :severity 29.0 :age 0 :tended? true}
                                            {:def :cut :part :right-leg :severity 29.0 :age 0 :tended? true}]))
        ends (first (drop-while ana (take 6000 (iterate simulation/tick w))))]
    (is (health/downed? (ana w)))
    (is (some? ends))
    (is (some #(= :colonist-burnt (:def %)) (:letters (simulation/tick ends))))))

(deftest air-that-burns
  (let [box  (cells [9 9] 3)
        at   (fn [degrees] (hot (room (plot 21 :gravel 14) [9 9] 3 :wall :door? false) degrees box))
        hurt (fn [degrees] (burns (first (filter #(= 211 (:clock %)) (iterate #(-> % simulation/tick (assoc :heat (:heat (at degrees))))
                                                                             (with-ana (at degrees) [10 10]))))))]
    (is (zero? (hurt 170)))
    (is (pos? (hurt 300)))))

(deftest they-get-out-by-themselves
  (testing "out of a room that is an oven, and through a fire if they must"
    (let [w   (-> (plot 25 :gravel 14)
                  (room [9 9] 5 :wall)
                  (stack :wood [11 9] [10 9] [12 9])
                  (hot 400 (cells [9 9] 5))
                  (light 1.0 [11 9] [10 9] [12 9])
                  (with-ana [11 12]))
          out (ticks w 700)]
      (is (= :get-out (:type (:job (ana (ticks w 20))))))
      (is (not-any? #{(:pos (ana out))} (cells [9 9] 5))))))

(deftest nor-does-anybody-stand-about-in-burning-air
  (let [w (-> (room (plot 25 :gravel 14) [9 9] 7 :wall) (hot 600 (cells [9 9] 7))
              (with-ana [12 10] :idle-until 2000))]
    (is (= :get-out (:type (:job (ana (ticks w 20))))))))

(deftest what-burns-is-chosen-by-nobody
  (let [berries (fn [w cell] (entity/add-entity w (entity/make-item :berries cell 40)))
        w       (-> (plot 61 :gravel 14) (berries [22 10]) (berries [50 10]) (light 1.0 [22 10])
                    (with-ana [10 10] :needs {:food 0.11 :rest 1.0}))
        later   (ticks w 60)]
    (is (= [50 10] (:pos (entity/entity later (:item-id (:job (ana later)))))) "they set out for the other food at once"))
  (is (nil? (pathfinding/find-path (light (plot 21 :gravel 14) 1.0 [10 10]) [2 2] [10 10])))
  (is (some? (pathfinding/find-path (light (plot 21 :gravel 14) 1.0 [10 10]) [2 2] [10 10] 15 true)) "but they may be sent"))

(deftest a-death-has-its-true-cause
  (let [dies  (fn [wounds blow amount]
                (let [w  (with-ana (plot 9 :gravel 14) [4 4] :health wounds)
                      id (:id (ana w))]
                  (some (fn [w] (when-not (entity/entity w id) (map :cause (filter #(= :pawn-died (:type %)) (:events w)))))
                        (rest (reductions (fn [w seed] (health/apply-damage w id {:kind blow :amount amount} seed)) w (range 60))))))
        wound (fn [def part severity] {:def def :part part :severity severity :age 0 :tended? true})]
    (is (= [:burn] (dies [(wound :missing :left-leg 30.0)] :burn 9)) "with a leg gone as well")
    (is (= [nil] (dies [(wound :burn :torso 9.0)] :cut 9)) "an old burn is not to blame for a cut")))

(deftest nobody-walks-into-a-fire
  (let [wall-of-fire (for [x (range 0 21) :when (not= x 18)] [x 10])
        w     (-> (apply stack (plot 21 :gravel 14) :wood wall-of-fire) (as-> w (apply light w 1.0 wall-of-fire)))
        shut  (light (stack w :wood [18 10]) 1.0 [18 10])
        crosses (fn [path] (filter #(pos? (fire/size shut %)) path))]
    (testing "a route goes round it"
      (is (empty? (filter #(pos? (fire/size w %)) (pathfinding/find-path w [5 5] [5 15]))))
      (is (some #{[18 10]} (pathfinding/find-path w [5 5] [5 15]))))
    (testing "and there is none if there is no way round, but on an order"
      (is (nil? (pathfinding/find-path shut [5 5] [5 15])))
      (let [w  (with-ana shut [5 5])
            to (assoc (ana w) :job (job/go-to [5 15]))]
        (is (nil? (movement/plan w to [5 15])))
        (is (= 1 (count (crosses (movement/plan w (assoc-in to [:job :priority] :forced) [5 15])))))))
    (testing "one that starts on their way makes them turn"
      (let [w   (-> (plot 21 :gravel 14) (with-ana [2 10]))
            w   (ticks (job/assign w (:id (ana w)) (job/go-to [18 10])) 40)
            lit (-> (apply stack w :wood (for [y (range 6 15)] [12 y])) (as-> w (apply light w 1.0 (for [y (range 6 15)] [12 y]))))
            way (map (comp :pos ana) (take 700 (iterate simulation/tick lit)))]
        (is (not-any? (set (for [y (range 6 15)] [12 y])) way))
        (is (some #{[18 10]} way))))
    (testing "with nothing on fire nothing is any different"
      (is (nil? (pathgrid/shunned (plot 21 :gravel 14)))))))

(deftest nobody-mends-what-burns
  (let [w    (-> (plot 21 :gravel 14) (entity/add-entity (assoc (entity/make-built :wood-wall [10 10]) :damage 50.0)) (with-ana [5 5]))
        type #(:type (think/deliberate % (ana %)))]
    (is (= :repair (type w)))
    (is (not= :repair (type (light w 0.5 [10 10]))))))

(deftest it-is-saved
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-burning-test")]
    (let [w (with-ana (plot 11 :gravel 14) [5 5] :burning 0.5)]
      (save/save! w "burning")
      (is (= 0.5 (:burning (ana (save/load! "burning"))))))))
