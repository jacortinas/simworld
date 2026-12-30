(ns draft.draft-test
  "Drafted: they stand where they are put, do as they are told and nothing else, until it ends."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.actions        :as actions]
   [sim.alerts         :as alerts]
   [sim.burning-ground :refer [plot room]]
   [sim.command        :as command]
   [sim.defs           :as defs]
   [sim.doing          :as doing]
   [sim.elements       :as elements]
   [sim.entity         :as entity]
   [fire.fire           :as fire]
   [sim.job            :as job]
   [sim.letters        :as letters]
   [breakdowns.breakdowns :as breakdowns]
   [sim.save           :as save]
   [sim.simulation     :as simulation]
   [social.brawl   :as brawl]
   [sim.systems]
   [sim.think          :as think]
   [sim.ui-state       :as ui]
   [sim.ui.colony      :as colony]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (colony/with-atoms t)))

(defn- camp [& pawns]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 40 :seed 5}) :clock 5000 :storyteller {:def :nobody})
          pawns))

(defn- who [nm pos & kvs]
  (apply assoc (entity/make-pawn nm pos) :needs {:food 1.0 :rest 1.0} kvs))

(defn- named [w nm] (first (filter #(= nm (:name %)) (entity/pawns w))))
(defn- ana [w] (named w "Ana"))
(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- press [w & nms] (actions/act w :draft (mapv #(:id (named w %)) nms)))
(defn- drafted [& kvs] (press (camp (apply who "Ana" [10 10] kvs)) "Ana"))
(defn- standing? [w] (= :stand (:type (:job (ana w)))))

(defn- order! [w cell]
  (reset! world/world w)
  (ui/set-mode! :select)
  (ui/select! (:id (ana w)))
  (command/right-click! (first cell) (second cell))
  @world/world)

(deftest they-stay-where-they-are
  (let [w (ticks (drafted) 2000)]
    (is (= [10 10] (:pos (ana w))))
    (is (standing? w))
    (is (= "Drafted" (doing/says w (ana w))))
    (is (not (alerts/idle? w (ana w)))))
  (testing "with work, food and a bed at hand"
    (let [w (-> (drafted :needs {:food 0.1 :rest 0.1})
                (entity/add-entity (entity/make-item :food [12 10] 5))
                (entity/add-entity (entity/make-built :bed [14 10]))
                (entity/add-entity (assoc (entity/make-tree [11 12]) :chop? true)))]
      (is (= [10 10] (:pos (ana (ticks w 500)))))
      (is (= [:eat nil] (map #(#{:eat} (:type (think/deliberate % (ana %)))) [(actions/act w :draft [(:id (ana w))]) w]))
          "whoever is let go sees to that at once"))))

(deftest they-go-where-they-are-sent-and-stay-there
  (let [w (order! (drafted) [16 12])]
    (is (= [16 12] (:target (:job (ana w)))))
    (let [w (ticks w 1000)]
      (is (= [16 12] (:pos (ana w))))
      (is (standing? w)))))

(deftest a-press-more-and-they-are-let-go
  (let [w (press (drafted) "Ana")]
    (is (nil? (:drafted (ana w))))
    (is (nil? (:job (ana w)))))
  (testing "of two, one drafted: both are, and the one goes on standing"
    (let [w (press (camp (who "Ana" [10 10]) (who "Bo" [12 10])) "Ana")
          w (press (ticks w 20) "Ana" "Bo")]
      (is (every? :drafted (entity/colonists w)))
      (is (standing? w))
      (is (= 5000 (:since (:drafted (ana w))))))))

(deftest a-sleeper-gets-up
  (let [w (ticks (camp (who "Ana" [10 10] :needs {:food 1.0 :rest 0.2} :job (job/sleep nil))) 200)]
    (is (= :sleep (:type (:job (ana w)))))
    (is (standing? (ticks (press w "Ana") 2)))))

(deftest what-is-carried-is-put-down
  (let [w (camp (who "Ana" [10 10]))
        w (entity/add-entity w (entity/make-item :wood [11 10] 20))
        w (job/assign w (:id (ana w)) (job/haul (:id (first (entity/items w))) [20 20]))
        w (first (filter #(:carrying (ana %)) (iterate simulation/tick w)))
        w (press w "Ana")]
    (is (nil? (:carrying (ana w))))
    (is (some? (:pos (first (entity/items w)))))))

(deftest burning-air-is-no-place-to-stand
  (testing "they get out of it by themselves, and stand again"
    (let [w     (-> (plot 25 :gravel 14)
                    (room [9 9] 5 :wall)
                    (elements/pour (for [y (range 9 14) x (range 9 14)] [x y]) {:warmth 300})
                    (entity/add-entity (who "Ana" [11 13])))
          w     (assoc (ticks (press w "Ana") 1) :storyteller {:def :nobody})
          later (ticks w 600)]
      (is (= :get-out (:type (:job (ana (first (drop-while #(= :stand (:type (:job (ana %)))) (take 100 (iterate simulation/tick w)))))))))
      (is (let [[x y] (:pos (ana later))] (not (and (<= 8 x 14) (<= 8 y 14)))) "out of the house")
      (is (:drafted (ana later)))
      (is (standing? later))))
  (testing "who is on fire rolls about, and is still drafted"
    (let [w (elements/pour (press (entity/add-entity (plot 21 :gravel 14) (who "Ana" [10 10])) "Ana") [[10 10]] {:flame 0.5})]
      (is (= :roll-about (:type (:job (ana (ticks w 2))))))
      (is (nil? (:burning (ana (ticks w 200)))))
      (is (standing? (ticks w 200)))))
  (testing "nobody drafted fights a fire"
    (let [w (-> (drafted) (entity/add-entity (entity/make-built :wood-wall [13 10])) (assoc-in [:fires [13 10]] 0.3))]
      (is (not-any? #(= :fight-fire (:type (:job (ana %)))) (take 400 (iterate simulation/tick w)))))))

(deftest it-ends
  (let [over? (fn [w] (nil? (:drafted (ana (ticks w 20)))))]
    (is (not (over? (drafted))))
    (testing "when they fall, or break down, or come to blows"
      (is (over? (entity/update-entity (drafted) (:id (ana (drafted))) assoc :blood 0.2)))
      (let [w (drafted)] (is (over? (breakdowns/start-break w (ana w) (first breakdowns/breaks)))))
      (let [w (press (camp (who "Ana" [10 10]) (who "Bo" [11 10])) "Ana")]
        (is (over? (brawl/start w (ana w) (named w "Bo") "Because.")))))
    (testing "at no food or rest at all, and the player hears of it"
      (doseq [need [:food :rest]]
        (let [w (ticks (entity/update-entity (drafted) (:id (ana (drafted))) assoc-in [:needs need] 0.0) 20)]
          (is (nil? (:drafted (ana w))))
          (is (= [:left-post] (map :def (letters/letters w))))
          (is (str/includes? (letters/body (first (letters/letters w))) "Ana"))
          (is (:cannot (first (filter #(= :draft (:id %)) (actions/row w [(:id (ana w))])))) "and they cannot be drafted right away"))))
    (testing "after so long without an order"
      (let [w (ticks (drafted) 4900)]
        (is (:drafted (ana w)))
        (is (nil? (:drafted (ana (ticks w 200)))))
        (let [w (ticks (order! w [12 10]) 1000)]
          (is (:drafted (ana w)) "an order, and it starts over")
          (is (nil? (:drafted (ana (ticks w 5000))))))))))

(deftest whoever-is-in-no-state-to-cannot-be-drafted
  (let [w (camp (who "Ana" [10 10] :mental-state {:id :sad-wander :age 0}))]
    (is (identical? w (press w "Ana")))))

(deftest it-is-saved
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-draft-test")]
    (let [w (ticks (order! (drafted) [16 12]) 30)]
      (save/save! w "drafted")
      (let [w' (save/load! "drafted")]
        (is (= (ana w) (ana w')))
        (is (= (:entities (ticks w 1000)) (:entities (ticks w' 1000))))))))

(deftest the-alert-says-that-they-do-not-lie-down
  (let [cut   {:def :cut :part :left-leg :severity 6.0 :age 0 :tended? false}
        says  (fn [w] (:says (first (filter #(#{:needs-tending :bleeding} (:id %)) (alerts/alerts w)))))
        w     (camp (who "Ana" [10 10] :health [cut]) (who "Ben" [12 10] :health [cut]) (who "Cy" [14 10]))
        about "drafted](drafted)"]
    (is (some? (says w)))
    (is (not (str/includes? (says w) about)))
    (is (not (str/includes? (says (press w "Cy")) about)) "Cy has no wound")
    (is (str/ends-with? (says (press w "Ana")) "Ana is [drafted](drafted) and does not lie down for a doctor."))
    (is (str/ends-with? (says (press w "Ana" "Ben")) "2 of them are [drafted](drafted) and do not lie down for a doctor."))))
