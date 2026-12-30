(ns sim.rescue-test
  "Looking after somebody who cannot walk: they are carried to a bed, treated there and
   fed until they are back on their feet. Also the meal itself, which eating and feeding
   share: one helping out of a stack, eaten over the time a meal takes."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.alerts      :as alerts]
   [sim.calendar    :as calendar]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.log         :as log]
   [sim.movement    :as movement]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.simulation  :as simulation]
   [sim.think       :as think]
   [sim.world       :as world]))

(def ^:private no-legs
  "Bandaged, so in no danger, but it will be days before these carry anybody."
  (vec (for [leg [:left-leg :right-leg]]
         {:def :cut :part leg :severity 29.0 :age 0 :tended? true :tend-quality 0.5})))

(def ^:private open-wound {:def :cut :part :torso :severity 8.0 :age 0 :tended? false})

(defn- ward
  "One colonist per map in `people`, three cells apart in the morning, with twenty meals in
   one stack, and a bed per position in `beds`."
  [people & beds]
  (as-> (world/initial-world {:width 20 :height 14 :seed 7}) w
    (assoc w :clock (calendar/tick-of 0 8) :storyteller {:def :nobody})   ; no visitors
    (reduce (fn [w [i fields]]
              (entity/add-entity w (merge (entity/make-pawn (str "P" i) [(* 3 (inc i)) 4]) fields)))
            w (map-indexed vector people))
    (entity/add-entity w (entity/make-item :food [15 12] 20))
    (reduce #(entity/add-entity %1 (entity/make-built :bed %2)) w beds)))

(defn- person [w i] (nth (vec (entity/pawns w)) i))
(defn- food [p] (get-in p [:needs :food]))
(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- hours [w n] (ticks w (long (* n calendar/ticks-per-hour))))

(defn- until
  "[world ticks] once `(done? world)`, or nil after `most` ticks."
  [w done? most]
  (->> (iterate simulation/tick w)
       (map-indexed vector)
       (take most)
       (some (fn [[n w]] (when (done? w) [w n])))))

(defn- decide [w i] (think/deliberate w (person w i)))

;; ---------------------------------------------------------------------------
;; Rescue.
;; ---------------------------------------------------------------------------

(deftest the-downed-are-carried-to-a-bed
  (let [w       (ward [{:health no-legs} {}] [10 8])
        id      (:id (person w 0))
        [w1 _]  (until w #(:carried-by (person % 0)) 2000)
        [w2 _]  (until w1 #(rest/bed-of (person % 0)) 2000)]
    (is (= (:id (person w1 1)) (:carried-by (person w1 0))))
    (is (= id (:carrying (person w1 1))))
    (testing "and end up in it, with nobody holding them"
      (is (= [10 8] (:pos (person w2 0))))
      (is (nil? (:carried-by (person w2 0))))
      (is (nil? (:carrying (person w2 1))))
      (is (= 1 (count (log/of-type w2 :job/rescued)))))
    (testing "where they stay, and nobody carries them off again"
      (let [w3 (hours w2 3)]
        (is (= [10 8] (:pos (person w3 0))))
        (is (= 1 (count (log/of-type w3 :job/rescued))))))))

(deftest somebody-carried-goes-where-their-carrier-goes
  (let [w     (ward [{:health no-legs} {}] [15 8])
        [w _] (until w #(:carried-by (person % 0)) 2000)
        trip  (take-while #(:carried-by (person % 0)) (iterate simulation/tick w))]
    (is (< 50 (count trip)))
    (is (every? (fn [[before now]] (= (:pos (person now 0)) (:pos (person before 1))))
                (partition 2 1 trip))
        "one tick behind them, all the way")))

(deftest whoever-fell-in-the-middle-of-a-step-is-lifted-when-it-is-over
  (let [w     (ward [{:health no-legs} {}] [15 8])
        [w _] (until w #(= [4 4] (:pos (person % 1))) 2000)
        w     (entity/update-entity w (:id (person w 0)) assoc :move {:from [3 5] :to [3 4] :elapsed 0.0 :cost 60.0})
        [w n] (until w #(:carried-by (person % 0)) 2000)]
    (is (<= 59 n 62) "whoever came for them waited, no longer than that")
    (is (nil? (:move (person w 0))))))

(deftest carrying-somebody-is-slow
  (let [w     (ward [{:health no-legs} {}] [15 8])
        [w _] (until w #(:move (person % 1)) 2000)
        ticks (fn [carrying] (movement/step-cost w (assoc (person w 1) :carrying carrying) [3 8] [4 8]))
        about (fn [expected x] (< (Math/abs (- (double expected) (double x))) 0.01))]
    (is (about 7.52 (ticks nil)))
    (is (about 11.87 (ticks (:id (person w 0)))) "60% of the speed")
    (is (about 7.52 (ticks (:id (first (entity/items w))))) "an armful is nothing")))

(deftest a-bed-comes-before-the-bandage-but-only-if-there-is-one
  (let [hurt {:health (conj no-legs open-wound)}]
    (is (= :rescue (:type (decide (ward [hurt {}] [10 8]) 1))))
    (is (= :tend (:type (decide (ward [hurt {}]) 1))) "no bed: treated where they fell")
    (testing "a bed somebody else has is no bed"
      (let [w (ward [hurt {} {}] [10 8])
            w (entity/update-entity w (:id (person w 2)) assoc
                                    :pos [10 8] :job (assoc (job/sleep (:id (first (entity/buildings w))))
                                                            :phase :asleep))]
        (is (= :tend (:type (decide w 1))))))
    (testing "somebody in a bed already is treated in it"
      (let [w (ward [hurt {}] [3 4] [10 8])
            w (entity/update-entity w (:id (person w 0)) assoc
                                    :job (job/be-downed (:id (first (entity/buildings w)))))]
        (is (= :tend (:type (decide w 1))))))))

(deftest a-rescue-claims-the-patient-and-the-bed
  (let [w  (ward [{:health no-legs} {} {}] [10 8])
        w' (job/assign w (:id (person w 1)) (decide w 1))]
    (is (= #{(:id (person w 0)) (:id (first (entity/buildings w)))}
           (set (reservation/reserved-targets (:job (person w' 1))))))
    (is (not= :rescue (:type (decide w' 2))))))

(deftest nobody-is-left-in-mid-air
  (let [w      (ward [{:health no-legs} {}] [15 8])
        [w _]  (until w #(:carried-by (person % 0)) 2000)
        w      (ticks w 40)
        a      (:id (person w 0))
        b      (:id (person w 1))
        after  (fn [w] (ticks w 2))
        on-the-ground? (fn [w]
                         (let [p (entity/entity w a)]
                           (and (nil? (:carried-by p)) (vector? (:pos p)) (nil? (rest/bed-of p)))))]
    (testing "the carrier collapses"
      (let [w (after (entity/update-entity w b assoc :blood 0.1))]
        (is (on-the-ground? w))
        (is (nil? (:carrying (entity/entity w b))))))
    (testing "the carrier dies"
      (is (on-the-ground? (after (health/kill w (entity/entity w b))))))
    (testing "the bed is taken apart"
      (let [w (after (entity/remove-entity w (:id (first (entity/buildings w)))))]
        (is (on-the-ground? w))
        (is (nil? (:carrying (entity/entity w b))))))
    (testing "the carrier is ordered elsewhere"
      (let [w (after (job/assign w b (job/go-to [1 12]) job/forced-by-player))]
        (is (on-the-ground? w))
        (is (nil? (:carrying (entity/entity w b))))
        (is (some? (until w #(rest/bed-of (person % 0)) 4000)) "and somebody comes back for them")))
    (testing "the patient can walk again"
      (let [w (after (entity/update-entity w a dissoc :health))]
        (is (nil? (:carried-by (entity/entity w a))))
        (is (nil? (:carrying (entity/entity w b))))))
    (testing "the patient dies"
      (let [w (after (health/kill w (entity/entity w a)))]
        (is (nil? (:carrying (entity/entity w b))))
        (is (some #(= :corpse (:def %)) (entity/items w)))))))

(deftest falling-in-bed-keeps-the-bed
  (testing "somebody whose wounds knock them out in their sleep stays where they are"
    (let [w   (ward [{} {}] [3 4])
          bed (:id (first (entity/buildings w)))
          w   (entity/update-entity w (:id (person w 0)) assoc
                                    :job (assoc (job/sleep bed) :phase :asleep :state :in-progress)
                                    :blood 0.3)
          w   (simulation/tick w)]
      (is (= :downed (:type (:job (person w 0)))))
      (is (= bed (rest/bed-of (person w 0))))
      (is (= (:id (person w 0)) (reservation/claimant w bed))))))

(deftest the-downed-sleep-in-a-bed-but-not-on-the-ground
  (let [rest-after (fn [& beds]
                     (-> (apply ward [{:health no-legs :needs {:food 1.0 :rest 0.3}} {}] beds)
                         (hours 4) (person 0) (get-in [:needs :rest])))]
    (is (> (rest-after [10 8]) 0.4))
    (is (< (rest-after) 0.3)))
  (testing "until they have no rest left at all"
    (let [w     (ward [{:health no-legs :needs {:food 1.0 :rest 0.0}}])
          [w _] (until w #(rest/asleep? (person % 0)) 30000)]
      (is w)
      (is (= :downed (:type (:job (person w 0)))))
      (is (< 0.1 (get-in (person (hours w 3) 0) [:needs :rest]))))))

;; ---------------------------------------------------------------------------
;; Feeding.
;; ---------------------------------------------------------------------------

(defn- in-bed
  "`w` with colonist 0 bedridden in its first bed, as hungry as `level`."
  [w level]
  (let [bed (first (entity/buildings w))]
    (entity/update-entity w (:id (person w 0)) assoc
                          :pos (:pos bed) :needs {:food level :rest 1.0}
                          :job (assoc (if (health/downed? (person w 0))
                                        (job/be-downed (:id bed))
                                        (assoc (job/lie-up (:id bed)) :phase :asleep))
                                      :state :in-progress))))

(deftest the-bedridden-are-fed
  (doseq [[who health] {"cannot walk" no-legs
                        "should not"  [(assoc open-wound :tended? true :tend-quality 0.5)]}]
    (testing who
      (let [w     (in-bed (ward [{:health health} {}] [10 8]) 0.2)
            [w n] (until w #(> (food (person % 0)) 0.9) 4000)]
        (is w "somebody brought them a meal")
        (is (< 375 n) "which took a while to eat")
        (is (= [10 8] (:pos (person w 0))) "they never got up")
        (is (= 19 (:count (first (entity/items w)))) "one meal out of the stack")
        (is (not-any? #{:ate-without-table} (map :def (:thoughts (person w 0)))) "nor missed a table")
        (is (= (:id (person w 1)) (:fed-by (last (log/of-type w :job/eat)))))))))

(deftest nobody-is-fed-who-can-see-to-it-themselves
  (is (not= :feed (:type (decide (in-bed (ward [{:health no-legs} {}] [10 8]) 0.5) 1))) "not hungry")
  (is (not= :feed (:type (decide (ward [{:needs {:food 0.2 :rest 1.0}} {}] [10 8]) 1))) "not hurt")
  (let [w (in-bed (ward [{:health no-legs} {:work-priorities {:doctor 0}}] [10 8]) 0.2)]
    (is (not= :feed (:type (decide w 1))) "feeding is Doctor work")))

(deftest a-patient-gets-berries-only-when-very-hungry
  (let [w    (in-bed (ward [{:health no-legs} {}] [10 8]) 0.2)
        w    (-> (entity/remove-entity w (:id (first (entity/items w))))
                 (entity/add-entity (entity/make-item :berries [15 12] 60)))
        feed (fn [level] (:type (decide (entity/update-entity w (:id (person w 0)) assoc-in [:needs :food] level) 1)))]
    (is (not= :feed (feed 0.2)))
    (is (= :feed (feed 0.1)) "however well fed the helper is")))

(deftest raw-food-is-no-treat-in-bed-either
  (let [w     (in-bed (ward [{:health no-legs} {}] [10 8]) 0.05)
        w     (-> (entity/remove-entity w (:id (first (entity/items w))))
                  (entity/add-entity (entity/make-item :potatoes [15 12] 60)))
        [w _] (until w #(seq (log/of-type % :job/eat)) 4000)]
    (is (= [:ate-raw-food] (map :def (:thoughts (person w 0)))))
    (is (empty? (:thoughts (person w 1))) "whoever brought it has not eaten any")))

(deftest the-wounded-get-up-to-eat-only-when-nobody-comes
  (testing "alone, at the last moment, and then back to bed"
    (let [cut    [(assoc open-wound :severity 25.0 :tended? true :tend-quality 0.0)]
          w      (in-bed (ward [{:health cut}] [10 8]) 0.05)
          [w1 _] (until w #(not (health/lying? (person % 0))) 4000)
          [w2 _] (until w1 #(> (food (person % 0)) 0.8) 4000)
          [w3 _] (until w2 #(health/lying? (person % 0)) 4000)]
      (is (= 0.0 (double (food (person w1 0)))))
      (is w3))))

(deftest a-colonist-who-cannot-walk-gets-through-it
  (let [fallen {:health no-legs :needs {:food 0.2 :rest 1.0}}
        up     (fn [w] (until w #(not (health/downed? (person % 0))) (* 2 calendar/ticks-per-day)))]
    (testing "days off their feet, and they live, are fed, and walk again"
      (let [[w' _] (up (ward [fallen {}] [10 8]))]
        (is w')
        (is (= 2 (count (entity/pawns w'))))))
    (testing "where nobody does Doctor work they run out of food, and the starving do not heal"
      (is (nil? (up (ward [fallen {:work-priorities {:doctor 0}}] [10 8])))))))

(deftest somebody-down-from-hunger-is-fed-in-time
  (doseq [[hour helper] {8 {}, 22 {:needs {:food 0.8 :rest 0.3}}}]
    (testing (str "found at " hour ":00")
      (let [w      (-> (ward [{:malnutrition 0.8 :needs {:food 0.0 :rest 1.0}} helper] [10 8] [13 8])
                       (assoc :clock (calendar/tick-of 1 hour)))
            [w1 _] (until w #(pos? (food (person % 0))) 15000)
            [w2 _] (until w1 #(not (health/downed? (person % 0))) 15000)]
        (is (rest/bed-of (person w1 0)) "in a bed")
        (is (= ["P0" "P1"] (map :name (entity/pawns w2))))))))

(deftest hunger-alone-sends-nobody-to-bed
  (let [w (ward [{:malnutrition 0.7} {}] [4 8])]
    (is (not (#{:sleep :downed} (:type (decide w 0)))))))

(deftest somebody-without-legs-lives-on-in-bed
  (testing "they never walk again, and the colony looks after them without fussing"
    (let [stumps (vec (for [leg [:left-leg :right-leg]]
                        {:def :missing :part leg :severity 30.0 :age 0 :tended? false}))
          w      (-> (ward [{:health stumps} {}] [10 8] [13 8])
                     (assoc :storyteller {:def :none})
                     (entity/add-entity (entity/make-item :food [15 11] 60)))
          days   (partition 24 (take (* 6 24) (iterate #(hours % 1) (hours w 1))))]
      (doseq [day days
              :let [w (last day), p (person w 0)]]
        (is (= "P0" (:name p)) "alive")
        (is (= [10 8] (:pos p)))
        (is (= #{:missing} (set (map :def (:health p)))))
        (is (empty? (filter #{:pawn-downed :needs-tending} (map :id (alerts/alerts w)))))
        (is (< 0.7 (apply max (map #(food (person % 0)) day))) "fed every day")))))

(deftest somebody-with-one-leg-gets-up-again
  (let [stump {:def :missing :part :left-leg :severity 30.0 :age 0 :tended? true}
        w     (hours (ward [{:health [stump]} {}] [10 8]) 2)]
    (is (not (health/lying? (person w 0))))))

;; ---------------------------------------------------------------------------
;; A life at stake.
;; ---------------------------------------------------------------------------

(def ^:private bleeding-to-death {:def :cut :part :head :severity 24.0 :age 0 :tended? false})

(def ^:private waits-for-the-doctor {:health [bleeding-to-death] :job (job/lie-up nil)})

(defn- bandaged?
  "Does colonist 0, bleeding to death, have a bandage within an hour and a half?"
  [w]
  (some? (until w #(not (health/needs-tending? (person % 0))) (* 3/2 calendar/ticks-per-hour))))

(deftest a-life-at-stake-comes-before-food-and-sleep
  (let [needs {:food 0.0 :rest 0.03 :recreation 1.0}]
    (testing "starving and hardly on their feet, a doctor goes to them"
      (is (bandaged? (ward [waits-for-the-doctor {:needs needs}] [13 8]))))
    (testing "but not one who puts other work first"
      (is (not (bandaged? (ward [waits-for-the-doctor {:needs needs :work-priorities {:haul 1}}]
                                [13 8]))))))
  (testing "nor does one with no strength left drop what they are doing"
    (is (bandaged? (ward [waits-for-the-doctor {:needs {:food 1.0 :rest 0.0}}]))))
  (testing "nor do they wait to be carried to a bed first"
    (let [w (ward [{:health (conj no-legs bleeding-to-death)} {:needs {:food 0.0 :rest 0.5}}] [13 8])]
      (is (= :tend (:type (decide w 1))))))
  (testing "and nobody loses sleep over a scratch"
    (let [w (ward [{:health [(assoc open-wound :severity 3.0)]} {:needs {:food 1.0 :rest 0.2}}] [4 8] [13 8])]
      (is (every? #(rest/asleep? (person % 1))
                  (take 1000 (iterate simulation/tick (hours w 1))))))))

;; ---------------------------------------------------------------------------
;; The meal.
;; ---------------------------------------------------------------------------

(deftest a-sleeping-doctor-gets-up-for-an-order-only
  (let [w       (hours (ward [{} {:needs {:food 1.0 :rest 0.2}}] [4 8] [13 8]) 1)
        patient (:id (person w 0))
        doctor  (:id (person w 1))
        hurt    (hours (entity/update-entity w patient assoc :health [bleeding-to-death]) 2)]
    (is (rest/asleep? (person hurt 1)) "nobody wakes them")
    (is (health/lying? (person hurt 0)) "the patient lies down to wait all the same")
    (testing "sent anywhere, they see to the patient before they go back to bed"
      (let [sent (job/assign hurt doctor (job/go-to [10 4]) job/forced-by-player)]
        (is (some? (until sent #(not (health/needs-tending? (person % 0)))
                          calendar/ticks-per-hour)))))))

(deftest bleeding-to-death-alone-is-still-a-reason-to-lie-down
  (let [w (ward [{:health [bleeding-to-death]}] [4 8])]
    (is (:patient? (decide w 0)))
    (testing "a lesser wound waits for a doctor to be there"
      (is (nil? (some #(when (health/needs-tending? (person % 0)) (:patient? (:job (person % 0))))
                      (take 50 (iterate simulation/tick
                                        (ward [{:health [open-wound] :work-priorities {:bed-rest 0}}] [4 8])))))))))

(deftest nobody-waits-on-the-ground-for-a-doctor-who-will-not-come
  (let [scene   (fn [& beds]
                  (let [w (apply ward [{:health [open-wound]} {:work-priorities {:doctor 3}}] beds)]
                    (first (until w #(health/lying? (person % 0)) 600))))
        off     (fn [w] (entity/update-entity w (:id (person w 1)) assoc
                                              :work-priorities {:doctor 0} :job nil))
        waits?  #(:patient? (:job (person % 0)))]
    (is (waits? (ticks (scene) 125)) "one who is on the way is waited for")
    (is (not (waits? (ticks (off (scene)) 125))))
    (testing "in a bed the wait is bed rest, which does them good anyway"
      (is (every? waits? (take 400 (iterate simulation/tick (off (scene [4 8])))))))
    (testing "whoever is bleeding to death is better off down"
      (let [w (scene)]
        (is (waits? (ticks (entity/update-entity (off w) (:id (person w 0)) assoc
                                                 :health [bleeding-to-death])
                           125)))))))

(deftest a-meal-is-one-helping
  (let [w     (ward [{:needs {:food 0.1 :rest 1.0}}])
        [w _] (until w #(> (food (person % 0)) 0.9) 4000)]
    (is (= 19 (:count (first (entity/items w)))) "the rest of the stack is still there")
    (is (nil? (:carrying (person w 0))))))

(deftest several-people-eat-from-one-stack
  (let [w (hours (ward (repeat 5 {:needs {:food 0.1 :rest 1.0}})) 2)]
    (is (every? #(> (food %) 0.7) (entity/pawns w)))
    (is (= 15 (reduce + (map :count (entity/items w)))))))

(deftest a-meal-cut-short-is-not-lost
  (let [w      (ward [{:needs {:food 0.1 :rest 1.0}} {}])
        [w _]  (until w #(= :consume (:phase (:job (person % 0)))) 4000)
        w      (ticks (entity/update-entity w (:id (person w 0)) assoc :blood 0.1) 2)]
    (is (= 20 (reduce + (map :count (entity/items w)))))
    (is (every? :pos (entity/items w)))))

(deftest nobody-off-their-feet-breaks-down
  (let [low {:health no-legs :needs {:food 0.0 :rest 0.0 :recreation 0.0}}
        w   (in-bed (ward [low {:work-priorities {:doctor 0}}] [10 8]) 0.0)]
    (is (empty? (log/of-type (hours w 6) :mental/break-start)))
    (testing "and falling ends a breakdown"
      (let [w (entity/update-entity w (:id (person w 0)) assoc :mental-state {:id :sad-wander :age 0})]
        (is (nil? (:mental-state (person (hours w 0.2) 0))))))))
