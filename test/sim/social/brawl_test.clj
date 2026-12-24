(ns sim.social.brawl-test
  "A slight answered with fists: how it starts, that both are in it with body and soul, and that
   it ends."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.alerts         :as alerts]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.health         :as health]
   [sim.letters        :as letters]
   [sim.simulation     :as simulation]
   [sim.social.brawl   :as brawl]
   [sim.social.talk    :as talk]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- pawn [name pos & {:as more}]
  (merge (dissoc (entity/make-pawn name pos) :traits)
         {:age 30 :skills {:melee {:level 3 :xp 0.0 :passion :none}}} more))

(defn- camp [& people]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 30 :height 20 :seed 3}) :clock 1000 :storyteller {:def :nobody})
          people))

(defn- person [w i] (nth (entity/colonists w) i))
(defn- tick-until [w pred most] (first (filter pred (take most (iterate simulation/tick w)))))

(defn- brawl
  "Bo goes for Ana, a few steps away."
  [& {:keys [ana bo]}]
  (let [w (camp (merge (pawn "Ana" [5 5]) ana) (merge (pawn "Bo" [9 6]) bo) (pawn "Cy" [20 15]))]
    (brawl/start w (person w 0) (person w 1) "Ana called Bo ballast.")))

(deftest an-insult-may-be-answered-with-fists
  (let [w     (camp (pawn "Ana" [5 5]) (pawn "Bo" [7 5]))
        after (map #(talk/talk w :insult (person w 0) (person w 1) %) (range 300))
        n     (count (filter (comp seq brawl/brawls) after))]
    (is (< 4 n 40) "about one in twenty: one in 25, and more for the insult just heard")
    (testing "but never small talk"
      (is (not-any? (comp seq brawl/brawls) (map #(talk/talk w :small-talk (person w 0) (person w 1) %) (range 300)))))))

(deftest who-hits-back
  (let [chance (fn [& {:keys [ana bo]}]
                 (let [w (camp (merge (pawn "Ana" [5 5]) ana) (merge (pawn "Bo" [7 5]) bo))]
                   (brawl/chance w 0.1 (person w 0) (person w 1))))
        usual  (chance)]
    (is (< 0.09 usual 0.11))
    (is (< (* 3.9 usual) (chance :bo {:traits #{:hot-headed}})))
    (is (< (chance :ana {:age 70}) (* 0.5 usual)) "not somebody old")
    (is (zero? (chance :bo {:job {:type :sleep :phase :asleep :patient? true :awake? true}})) "nor from a sickbed")
    (is (zero? (chance :bo {:health [{:def :bruise :part :head :severity 17.0 :age 1}]})) "nor with a head like that")
    (is (zero? (brawl/chance (camp) nil (pawn "Ana" [5 5]) (pawn "Bo" [7 5]))))))

(deftest both-drop-everything
  (let [w    (camp (pawn "Ana" [5 5]) (pawn "Bo" [7 5]) (entity/make-item :wood [1 1] 5))
        wood (first (entity/items w))
        w    (-> w (entity/update-entity (:id wood) assoc :pos nil :carried-by (:id (person w 1)))
                 (entity/update-entity (:id (person w 1)) assoc :carrying (:id wood) :job {:type :haul :phase :go-to-dest}))
        w    (brawl/start w (person w 0) (person w 1) "Because.")]
    (is (:pos (first (entity/items w))) "what he carried lies on the ground")
    (is (every? nil? (map :job (entity/colonists w))))
    (testing "and do nothing else"
      (let [w' (nth (iterate simulation/tick w) 3)]
        (is (= [:brawl :brawl] (map (comp :type :job) (entity/colonists w'))))))))

(deftest they-get-to-each-other-and-bruise-each-other
  (let [w  (tick-until (brawl) #(every? (comp seq :health) (take 2 (entity/colonists %))) 2000)
        ps (take 2 (entity/colonists w))]
    (is (some? w))
    (is (every? #(= :bruise (:def %)) (mapcat :health ps)))
    (is (every? #(not (:inside (get-in (defs/body :humanlike) [:parts (:part %)]))) (mapcat :health ps)))
    (is (empty? (:health (person w 2))) "nobody else is hurt")
    (is (< 0.0 (get-in (first ps) [:skills :melee :xp])))
    (is (get-in (first ps) [:social :about (:id (second ps)) :felt :struck-me]))))

(deftest a-blow-every-other-second
  (let [w     (tick-until (brawl) #(some (comp seq :health) (entity/colonists %)) 2000)
        blows (fn [w] (map :pawn (filter #(= :blow (:type %)) (:events w))))
        id    (:id (person w 1))
        ws    (take-while (comp seq brawl/brawls) (take 400 (iterate simulation/tick w)))
        at    (keep-indexed (fn [i w] (when (some #{id} (blows w)) i)) ws)]
    (is (= #{brawl/strike-every} (set (map - (rest at) at))))))

(deftest it-ends-for-both-at-once
  (let [w  (tick-until (brawl) (comp empty? brawl/brawls) 6000)
        [a b c] (entity/colonists w)
        about (fn [p q] (some #{:cleared-the-air :still-angry} (keys (get-in p [:social :about (:id q) :felt]))))]
    (is (some? w))
    (is (about a b))
    (is (about b a))
    (is (nil? (:social c)))
    (testing "and they go back to their lives"
      (let [w' (nth (iterate simulation/tick w) 5)]
        (is (not-any? #(= :brawl (:type (:job %))) (entity/colonists w')))))))

(deftest it-lasts-a-while-but-not-for-ever
  (let [ends (for [seed (range 12)
                   :let [w (assoc (brawl) :rng-seed seed)]]
               (count (take-while (comp seq brawl/brawls) (take 6000 (iterate simulation/tick w)))))]
    (is (< (apply max ends) 6000))
    (is (< 200 (/ (reduce + ends) (count ends)) 1200))))

(deftest nobody-is-beaten-to-death
  (doseq [seed (range 30)]
    (let [w (tick-until (assoc (brawl) :rng-seed seed) (comp empty? brawl/brawls) 6000)]
      (is (= 3 (count (entity/colonists w))) (str "seed " seed)))))

(deftest a-brawl-with-somebody-who-dies-or-goes-down-is-over
  (let [w  (nth (iterate simulation/tick (brawl)) 30)
        b  (:id (person w 1))]
    (is (seq (brawl/brawls w)))
    (is (empty? (brawl/brawls (nth (iterate simulation/tick (health/kill w (person w 1))) 2))))
    (is (empty? (brawl/brawls (simulation/tick (entity/update-entity w b assoc :mental-state {:id :sad-wander :age 0})))))))

(deftest a-wall-between-them-is-walked-around-and-a-closed-room-ends-it-in-time
  (let [w (reduce #(entity/add-entity %1 (entity/make-built :wall [7 %2])) (brawl) (range 1 20))]
    (is (tick-until w #(some (comp seq :health) (entity/colonists %)) 4000)))
  (let [w (reduce #(entity/add-entity %1 (entity/make-built :wall [7 %2])) (brawl) (range 0 20))]
    (is (tick-until w (comp empty? brawl/brawls) 9000))))

(deftest two-in-one-cell-find-room
  (let [w (tick-until (brawl :bo {:pos [5 5]}) #(some (comp seq :health) (entity/colonists %)) 1000)]
    (is (some? w))
    (is (not= (:pos (person w 0)) (:pos (person w 1))))))

(deftest the-player-is-told-who-and-why
  (let [w (brawl)
        l (last (letters/letters w))]
    (is (= "Brawl: Bo and Ana" (letters/heading w l)))
    (is (str/includes? (letters/body l) "Ana called Bo ballast."))
    (is (str/includes? (letters/body l) "Bo has gone for Ana"))
    (is (some #(= "Brawl: Bo and Ana" (:label %)) (alerts/alerts w)))))

(deftest a-brawl-is-the-same-every-time
  (let [end #(map (juxt :health :social :pos) (entity/colonists (nth (iterate simulation/tick (brawl)) %)))]
    (is (= (end 500) (end 500)))))

(deftest the-strong-hit-more-and-dodge-more
  (let [level (fn [n] (pawn "Ana" [5 5] :skills {:melee {:level n}}))]
    (is (= [0.5 0.8 0.9] (mapv #(brawl/hit-chance (level %)) [0 10 20])))
    (is (= [0.0 0.3] (mapv #(brawl/dodge-chance (level %)) [5 20])))
    (is (< (brawl/hit-chance (assoc (level 10) :health [{:def :bruise :part :left-arm :severity 20.0 :age 1}])) 0.8))))
