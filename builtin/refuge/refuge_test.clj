(ns refuge.refuge-test
  "Where people go to get out of the cold or the heat, and whether a colony with a house and a fire
   lives through a cold snap, and any colony through a heat wave."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.alerts      :as alerts]
   [sim.curve       :as curve]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.heat        :as heat]
   [sim.job         :as job]
   [sim.mood        :as mood]
   [refuge.refuge      :as refuge]
   [sim.rest        :as rest]
   [sim.roof        :as roof]
   [sim.simulation  :as simulation]
   [sim.think       :as think]
   [sim.tile        :as tile]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(def ^:private rested {:food 1.0 :rest 1.0 :recreation 1.0})

(defn- meadow [] (assoc (world/initial-world {:width 30 :height 24 :seed 5}) :clock 7500 :storyteller {:def :nobody}))

(defn- house
  "`w` with a house of 5 by 5 cells inside, from [5 5] on, with a door at [7 10] and a fire at [7 7]."
  [w]
  (let [all (for [y (range 4 11) x (range 4 11)] [x y])]
    (as-> w w
      (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w all)
      (reduce (fn [w [x y :as cell]]
                (cond (= [7 10] cell)                       (entity/add-entity w (entity/make-door cell))
                      (or (#{4 10} x) (#{4 10} y))          (entity/add-entity w (entity/make-building cell))
                      :else                                 w))
              w all)
      (entity/add-entity w (entity/make-built :campfire [7 7])))))

(defn- pawn [name pos & [fields]] (merge (entity/make-pawn name pos) {:needs rested} fields))
(defn- cold [pawn x] (health/with-condition pawn :hypothermia x))
(defn- add [w & es] (reduce entity/add-entity w es))
(defn- who [w name] (first (filter #(= name (:name %)) (entity/pawns w))))
(defn- inside? [[x y]] (and (< 4 x 10) (< 4 y 10)))

(defn- at [degrees f] (with-redefs [weather/degrees (fn ^double [_] (double degrees))] (f)))
(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- heated "`w` once its house is warm, at -12 outside." [w] (nth (iterate #(assoc % :heat (heat/step %)) w) 600))

(deftest the-letter-of-a-cold-snap-stops-the-game
  (is (:pauses? (defs/letter :cold-snap)) "it kills, and there is time to do something about it"))

(deftest whoever-is-badly-cold-goes-in-until-they-are-over-it
  (at -12
      (fn []
        (let [w (heated (house (meadow)))
              a (run (add w (cold (pawn "Ana" [20 20]) 0.3)) 1)
              b (run a 600)
              c (run a 2500)]
          (is (= :shelter (:type (:job (who a "Ana")))))
          (is (inside? (:pos (who b "Ana"))))
          (is (< (health/condition (who b "Ana") :hypothermia) 0.3))
          (is (< (health/condition (who c "Ana") :hypothermia) 0.04) "and not out again before that")
          (testing "nobody goes for a little of it"
            (is (not= :shelter (:type (:job (who (run (add w (cold (pawn "Ana" [20 20]) 0.1)) 1) "Ana"))))))
          (testing "two do not stand on one cell"
            (let [w (run (add w (cold (pawn "Ana" [20 20]) 0.3) (cold (pawn "Bo" [20 21]) 0.3)) 600)]
              (is (every? inside? (map :pos (entity/pawns w))))
              (is (apply distinct? (map :pos (entity/pawns w))))))
          (testing "with nowhere to go they go on living"
            (let [w (run (add (meadow) (assoc-in (cold (pawn "Ana" [20 20]) 0.3) [:needs :food] 0.1) (entity/make-item :food [18 20] 5)) 1)]
              (is (= :eat (:type (:job (who w "Ana")))))))))))

(deftest the-very-hungry-eat-before-they-warm-up
  (at -12
      (fn []
        (let [ana    (fn [x food] (assoc-in (cold (pawn "Ana" [20 20]) x) [:needs :food] food))
              meal   (entity/make-item :food [18 20] 5)
              warm   (heated (house (meadow)))
              does   (fn [w] (:type (:job (who (run w 1) "Ana"))))
              food   (fn [w] (get-in (who w "Ana") [:needs :food]))]
          (is (= :eat (does (add warm (ana 0.3 0.1) meal))))
          (testing "and are not called away from it, however serious the cold"
            (let [w (run (add warm (ana 0.4 0.1) meal) 700)]
              (is (< 0.8 (food w)))
              (is (inside? (:pos (who (run w 600) "Ana"))) "then they go in")))
          (testing "but not for an ordinary hunger, nor with nothing to eat, nor when they would hardly come back"
            (is (= :shelter (does (add warm (ana 0.3 0.25) meal))))
            (is (= :shelter (does (add warm (ana 0.3 0.1)))))
            (is (= :shelter (does (add warm (ana 0.55 0.1) meal)))))
          (testing "whoever sits by a poor fire gets up for it"
            (let [w  (heated (add (meadow) (entity/make-built :campfire [15 12])))
                  w  (run (add w (ana 0.3 0.13) meal) 300)
                  w' (run w 2500)]
              (is (= :shelter (:type (:job (who w "Ana")))))
              (is (< 0.8 (food w')))))))))

(deftest warm-places-are-looked-for-once-and-not-on-every-tick
  (let [w (assoc (at -12 #(heated (house (meadow)))) :clock 27000
                 :active-incidents [{:def :cold-snap :since 0 :until 90000}])]
    (is (not= (weather/degrees w) (weather/degrees (update w :clock inc))))
    (is (seq (refuge/havens w)))
    (is (identical? (refuge/havens w) (refuge/havens (update w :clock inc))))))

(deftest they-are-called-away-from-what-they-do
  (at -12
      (fn []
        (let [w     (heated (house (meadow)))
              abed  (fn [pawn] (assoc pawn :job (assoc (job/sleep nil) :state :in-progress) :needs (assoc rested :rest 0.2)))
              slept (fn [x] (who (run (add w (abed (cold (pawn "Ana" [20 20]) x))) 3000) "Ana"))]
          (is (inside? (:pos (slept 0.25))) "a sleeper wakes and goes in")
          (is (rest/asleep? (slept 0.25)) "to sleep there, on the ground")
          (is (= [20 20] (:pos (who (run (add w (abed (cold (pawn "Ana" [20 20]) 0.05))) 200) "Ana"))))
          (testing "but not from what the player told them to do"
            (let [w   (add w (cold (pawn "Ana" [20 20]) 0.4))
                  w   (run (job/assign w (:id (who w "Ana")) (assoc (job/go-to [29 23]) :priority :forced :source :player)) 130)]
              (is (= :go-to (:type (:job (who w "Ana")))))))))))

(deftest nobody-lies-down-to-freeze
  (at -12
      (fn []
        (let [w     (heated (house (meadow)))
              tired #(assoc-in (pawn % [20 20]) [:needs :rest] 0.1)]
          (testing "without a bed it is the ground by the fire"
            (let [ana (who (run (add w (tired "Ana")) 1000) "Ana")]
              (is (rest/asleep? ana))
              (is (inside? (:pos ana)))))
          (testing "a bed in the open is left for one in the house"
            (let [w   (add w (tired "Ana") (entity/make-built :bed [20 18]) (entity/make-built :bed [5 5]))
                  bed (think/bed-for w (who w "Ana") (think/context w))]
              (is (= [5 5] (:pos bed)))
              (is (= [20 18] (:pos (at 14 #(think/bed-for (dissoc w :heat) (who w "Ana") (think/context (dissoc w :heat)))))) "which it is not on other days")))
          (testing "and one in the open is left for the ground in the house"
            (let [ana (who (run (add w (tired "Ana") (entity/make-built :bed [20 18])) 1000) "Ana")]
              (is (inside? (:pos ana)))))))))

(deftest with-nothing-to-do-they-stay-by-the-fire
  (at -5
      (fn []
        (let [w     (heated (house (meadow)))
              w     (run (add w (pawn "Ana" [7 12]) (pawn "Bo" [8 13])) 600)
              where (take 20 (iterate #(run % 100) w))]
          (is (every? inside? (mapcat #(map :pos (entity/pawns %)) where)))
          (is (< 2 (count (into #{} (map #(:pos (who % "Ana"))) where))) "not always on the same spot"))))
  (testing "and rain does not drive them from a fire in the open, where it is cold"
    (at -1
        (fn []
          (let [w     (add (heated (add (meadow) (entity/make-built :campfire [15 12]))) (pawn "Ana" [15 14]))
                spots (set (refuge/havens w))
                warm  (fn [kind]
                        (let [w (assoc w :weather {:kind kind :last kind :since 0 :lasts 900000})]
                          (filter spots (keep (fn [t] (:target (think/deliberate (assoc w :clock (+ 7500 (long t))) (who w "Ana")))) (range 40)))))]
            (is (< 10 (count (warm :clear))))
            (is (= (warm :clear) (warm :rain)))))))
  (testing "on a mild day they walk about as ever"
    (at 14 #(is (empty? (refuge/havens (house (meadow))))))))

(deftest the-player-is-told
  (let [alerts (fn [w] (into {} (map (juxt :id :label)) (alerts/alerts w)))
        snap   #(assoc % :active-incidents [{:def :cold-snap :since 0 :until 90000}])]
    (is (= "No warm place" (:no-warm-place (alerts (snap (add (meadow) (pawn "Ana" [20 20])))))))
    (is (nil? (:no-warm-place (alerts (add (meadow) (pawn "Ana" [20 20]))))))
    (is (nil? (:no-warm-place (alerts (snap (add (house (meadow)) (pawn "Ana" [20 20])))))))
    (at -12
        (fn []
          (let [w (add (house (meadow)) (cold (pawn "Ana" [20 20]) 0.4) (cold (pawn "Bo" [22 20]) 0.1))]
            (is (= "Ana is freezing" (:freezing (alerts w))))
            (is (nil? (:freezing (alerts (at 14 (fn [] (heated w)))))) "warm again, there is nothing to do about it"))))))

;; --- the whole of it -----------------------------------------------------------------

(def ^:private day 30000)

(defn- hours-of
  "`w`, with an `incident` of the longest kind from its first evening on, at each hour of it."
  [incident w]
  (->> (assoc w :active-incidents [{:def incident :since 7500 :until (+ 7500 105000)}])
       (iterate #(run % 1250))
       (take 88)))

(def ^:private snap-of (partial hours-of :cold-snap))

(defn- four [w] (apply add w (for [[i n] (map-indexed vector ["Ana" "Bo" "Cy" "Di"])] (pawn n [(+ 14 i) 14]))))
(defn- larder [w] (apply add w (for [i (range 6)] (entity/make-item :food [(+ 14 i) 17] 10))))
(defn- worst-of [hours & [condition]]
  (apply max 0.0 (for [w hours, p (entity/pawns w)] (health/condition p (or condition :hypothermia)))))

(deftest a-colony-with-a-house-and-a-fire-lives-through-a-cold-snap
  (let [hours (snap-of (-> (meadow) house four larder (add (entity/make-item :wood [12 12] 75))))]
    (is (= 4 (count (entity/pawns (last hours)))))
    (is (< (worst-of hours) 0.35) "nobody comes near dying of it")
    (is (every? #(not (:out? %)) (mapcat #(filter (comp #{:campfire} :def) (entity/buildings %)) hours)) "the fire never goes out")
    (is (= (map :pos (entity/pawns (last hours)))
           (map :pos (entity/pawns (last (snap-of (first hours))))))
        "and the same story is the same again")))

(defn- hours-at
  "The same with the longest snap as the difficulty `level` makes it."
  [level w]
  (let [{:keys [hard lasts]} (get-in (defs/incident :cold-snap) [:by-size])
        size  (get-in (defs/entry :difficulty level) [:sets :threats])]
    (->> (assoc w :active-incidents [{:def :cold-snap :since 7500 :hard (curve/at hard size)
                                      :until (+ 7500 (long (* 105000 (curve/at lasts size))))}])
         (iterate #(run % 1250))
         (take 114))))

(deftest the-difficulty-decides-who-lives-through-it
  (testing "at the easiest level, whoever has nothing at all"
    (let [hours (hours-at :gentle (-> (meadow) four larder))]
      (is (= 4 (count (entity/pawns (last hours)))))
      (is (< (worst-of hours) 0.3))))
  (testing "at the hardest, whoever has a house and a fire, and only they"
    (is (= 4 (count (entity/pawns (last (hours-at :cruel (-> (meadow) house four larder (add (entity/make-item :wood [12 12] 75)))))))))
    (is (empty? (entity/pawns (last (hours-at :cruel (-> (meadow) four larder))))))))

(deftest one-in-the-open-does-not
  (let [hours (snap-of (-> (meadow) four larder))]
    (is (< (count (entity/pawns (last hours))) 4))
    (is (<= 0.62 (worst-of hours)))))

(defn- rock
  "`w` with a mountain in its corner, and a hall in it with four beds and a door."
  [w]
  (let [all  (for [x (range 20) y (range 12)] [x y])
        dug? (fn [[x y]] (or (and (<= 4 x 16) (<= 2 y 8)) (and (= 7 x) (< 8 y))))]
    (as-> w w
      (update w :grid #(reduce (fn [g [x y :as cell]] (tile/set-tile g x y (if (dug? cell) :rough-stone :stone))) % all))
      (reduce (fn [w [x y]] (roof/set-roof-in w x y :thick)) w all)
      (apply add w (entity/make-door [7 9]) (map #(entity/make-built :bed %) [[4 4] [6 4] [8 4] [9 7]])))))

(deftest a-heat-wave-is-lived-through-and-best-in-the-rock
  (let [wave    #(hours-of :heat-wave (-> (meadow) % four larder))
        [open house rock :as all] (pmap (comp doall wave) [identity house rock])
        spirits (fn [hours] (let [ms (for [w hours, p (entity/pawns w)] (mood/mood w p))] (/ (reduce + ms) (count ms))))]
    (is (< 37.5 (apply max (map weather/degrees open)) 38.1) "17 more than on an ordinary afternoon")
    (is (= [4 4 4] (map #(count (entity/pawns (last %))) all)))
    (is (every? #(< (worst-of % :heatstroke) 0.2) all) "nobody even needs to lie down")
    (is (< (+ 0.05 (spirits open)) (spirits rock)) "but it wears on those without a cool place")
    (let [told (fn [hours] (some #(= :no-cool-place (:id %)) (mapcat alerts/alerts hours)))]
      (is (= [true true nil] (map told [open house rock])) "and the player is told"))))
