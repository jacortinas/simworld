(ns sim.record.death-test
  "What the letter of a death says, read as a whole: one for each way to die."
  (:require
   [clojure.string     :as str]
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.burning        :as burning]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.exposure       :as exposure]
   [sim.health         :as health]
   [sim.job            :as job]
   [sim.letters        :as letters]
   [sim.record         :as record]
   [sim.record.camp    :refer [camp everywhere hear pawn the ticks written]]
   [sim.record.words   :as words]
   [sim.roof           :as roof]
   [sim.simulation     :as simulation]
   [sim.social.brawl   :as brawl]
   [sim.social.opinion :as opinion]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- obituaries [w] (filter #(= :death (:kind (record/by-id w (:fact %)))) (letters/letters w)))

(defn- paragraphs
  "The one letter of a death in `w`, by paragraphs."
  [w]
  (let [[letter & more] (obituaries w)]
    (is (and letter (nil? more)))
    (str/split (words/said w letter) #"\n\n")))

(defn- until-told
  "`w` once there is a letter of a death."
  [w]
  (first (filter #(seq (obituaries %)) (take 3000 (iterate simulation/tick w)))))

(defn- change [w id & args] (apply entity/update-entity w id args))
(defn- begun "`w` after everybody has been written down as a founder." [w] (ticks w 2))
(defn- advice [def-id] (:advice (defs/letter def-id)))

;; --- of what everybody suffers --------------------------------------------------------------

(defn- in-the-weather
  "Ana, more than half dead of `id` in the weather that `incident` brings, until it is over with her.
   Bo is as bad, Cy sleeps, Dee is far away and Ana's friend, and there is a fire in the open."
  [incident id degrees]
  (let [w    (begun (camp (pawn "Ana Holt" 5) (pawn "Bo Reyes" 7) (pawn "Cy Pike" 9) (pawn "Dee Marsh" 30)
                          (entity/make-built :campfire [12 5])))
        ana  (entity/entity w 1)
        ill  (fn [w who x] (change w who assoc-in [:conditions id] x))
        look (fn [w] (reduce #(exposure/exposure-system (assoc %1 :clock (+ 2000 (long %2))) nil) (everywhere w degrees) (range 125)))]
    (-> (assoc-in (hear w :incident {:incident incident}) [:active-incidents 0 :since] -90000)
        (change 4 opinion/remember 1000 ana :rescued-me 9.0)
        (change 3 assoc :job (job/sleep nil))
        (ill 1 0.7) (ill 2 0.8) look
        (ill 1 0.999999) look
        (everywhere degrees)
        until-told)))

(deftest of-cold
  (let [w    (in-the-weather :cold-snap :hypothermia -20)
        fact (the w :death)]
    (is (= ["Ana Holt froze to death. It was -4°F there."
            "The nearest fire was 7 steps away, out in the open, where it warms little. Bo was close by, unable to stand. Cy was close by, asleep."
            "Cy and Dee were friends of Ana. 3 are left."
            (advice :colonist-froze)]
           (paragraphs w)))
    (testing "what stood round it is kept, for nobody can ask later"
      (is (= {:who 1 :of :hypothermia :cell [6 5] :days 1 :degrees -20 :outside -17 :left 3
              :near {2 :down 3 :asleep} :liked [3 4] :hated []
              :fire {:count 1 :steps 7 :roofed? false} :food {:count 0} :wood {:count 0}
              :because [(record/latest w :laid-low 1)]}
             (dissoc fact :id :kind :at))))
    (testing "nothing goes on any more for the dead"
      (is (= #{[:cold-snap] [:laid-low 2 :hypothermia]} (set (keys (:now (:record w)))))))
    (testing "who grieves knows for whom"
      (is (= [(:id fact)] (distinct (mapcat #(keep :from (:thoughts %)) (entity/colonists w))))))
    (testing "their life stands below it, without its end"
      (let [[letter] (obituaries w)]
        (is (= ["Their life" "Too cold to stand." "Began the colony."] (map #(or (:s %) (:label %)) (words/life-in w letter))))
        (is (= "Froze to death." (:label (first (words/life w 1)))))
        (is (nil? (words/life-in w {:def :cold-snap})))))
    (testing "the next one who dies the same way is not told how to avoid it"
      (let [w (until-told (-> (update w :letters (partial filterv (complement (set (obituaries w)))))
                              (change 2 assoc-in [:conditions :hypothermia] 1.0)))]
        (is (= [1 "Bo Reyes froze to death."] [(count (obituaries w)) (subs (first (paragraphs w)) 0 24)]))
        (is (str/ends-with? (last (paragraphs w)) "2 are left."))))))

(deftest of-heat
  (is (= ["Ana Holt died of the heat. It was 140°F there."
          "Bo was close by, unable to stand. Cy was close by, asleep."
          "Cy and Dee were friends of Ana. 3 are left."
          (advice :colonist-overheated)]
         (paragraphs (in-the-weather :heat-wave :heatstroke 60))))
  (testing "in a burning house"
    (let [house   (record/begin (assoc (everywhere (camp (pawn "Ana Holt" 5)) 700) :clock 40000) {:kind :blaze})
          house   (record/noted (change house 1 assoc :conditions {:heatstroke 0.7})
                                {:kind :hot-air :who 1 :because [(record/now house [:blaze])]})
          too-hot (fn [w] (reduce #(exposure/exposure-system (assoc %1 :clock (+ (:clock w) %2)) nil) w (range 125)))
          causes  (fn [w] (let [w (too-hot w)] (map :kind (record/causes w (:id (the w :laid-low)) 9))))]
      (is (= [:hot-air :blaze] (causes house)))
      (is (= [] (causes (update house :clock + 5000)))
          "not what burnt them long ago"))))

(deftest of-hunger
  (let [starve (fn [w x] (reduce #(health/health-system (assoc %1 :clock (+ 63000 (long %2))) nil)
                                 (change w 1 assoc :malnutrition x :needs {:food 0.0 :rest 1.0}) (range 125)))
        go     (fn [& things] (until-told (starve (starve (begun (apply camp (pawn "Ana Holt" 5) things)) 0.3) 0.99999)))]
    (is (= ["Ana Holt starved to death."
            "Ana had been weak with hunger since day 3."
            "There was food for 7 meals. The nearest was 16 steps away."
            "Nobody is left."
            (advice :colonist-starved)]
           (paragraphs (go (entity/make-item :food [20 5] 7)))))
    (is (= "There was hardly any food left. The nearest was right beside them."
           (nth (paragraphs (go (entity/make-item :berries [7 5] 3))) 2)))
    (is (= "There was no food left." (nth (paragraphs (go)) 2)))))

;; --- of wounds -------------------------------------------------------------------------------

(deftest after-a-brawl
  (let [w     (begun (camp (pawn "Ana Holt" 5) (pawn "Bo Reyes" 6)))
        w     (brawl/start w (entity/entity w 1) (entity/entity w 2) "Ana called Bo ballast.")
        w     (first (drop-while #(empty? (:health (entity/entity % 1))) (take 2000 (iterate simulation/tick w))))
        bleed (fn [pawn] (assoc pawn :blood 0.0001 :health (mapv #(assoc % :def :cut) (:health pawn))))]
    (is (= ["Ana Holt bled to death."
            "The wounds were from a brawl: Bo had attacked Ana on day 1. It had begun with this: Ana called Bo ballast."
            "Bo was close by, awake."]
           (butlast (paragraphs (until-told (change w 1 bleed))))))))

(deftest of-a-blow-nobody-knows-of
  (let [w (-> (begun (camp (pawn "Ana Holt" 5) (pawn "Bo Reyes" 30)))
              (health/apply-damage 1 {:kind :cut :amount 200.0} 3 #(= "Torso" (:label %))))]
    (is (= ["Ana Holt died of their wounds." "Nobody was close by." "One is left."] (paragraphs (until-told w))))
    (testing "a stranger's death is nothing to write down"
      (let [w (change w 2 assoc :faction :kilners)
            w (health/kill w (entity/entity w 2))]
        (is (= [] (filter #(= 2 (:who %)) (written w :death))))))))

(def ^:private room (for [x (range 10 14) y (range 3 7)] [x y]))

(defn- fall
  "`who`, Ana or Bo, takes away the last wall of a house while Ana is in it, who has already had `blows`."
  [who kind blows]
  (let [w (begun (camp (pawn "Ana Holt" 12 :idle-until 1000000) (pawn "Bo Reyes" 8) (entity/make-built :wall [10 5])))
        w (reduce (fn [w [x y]] (roof/set-roof-in w x y kind)) w room)
        w (change w 1 merge blows)]
    (until-told (-> w (change 3 assoc :deconstruct? true)
                    (job/assign who (assoc (job/deconstruct 3 (if (= 1 who) [11 5] [9 5])) :priority :forced :source :player))))))

(def ^:private hit-on-the-head
  "Whatever falls on them now lands on the head, and that is the end."
  {:health (cons {:def :bruise :part :head :severity 24.0 :age 0 :tended? true}
                 (for [part [:jaw :left-eye :right-eye]] {:def :missing :part part :severity 0.0 :age 0 :tended? true}))})

(deftest under-a-roof
  (is (= ["Ana Holt bled to death." "A roof had come down on day 1. Bo had taken away what held it up."]
         (take 2 (paragraphs (fall 2 :thin {:blood 0.001})))))
  (is (= ["Ana Holt was crushed."
          "A roof had come down on day 1. Ana had taken away what held it up."
          "Bo was close by, awake."
          "One is left."]
         (paragraphs (fall 1 :thin hit-on-the-head))))
  (is (= ["Ana Holt was crushed."
          "The mountain had come down on day 1. Bo had taken away what held it up."
          "Bo was close by, awake."
          "One is left."]
         (paragraphs (fall 2 :thick {})))))

(deftest by-fire
  (let [burn (fn [w] (until-told (-> (burning/catch-fire w (entity/entity w 1) 1.5)
                                     (change 1 assoc :health [{:def :burn :part :torso :severity 38.0 :age 0 :tended? true}]))))
        far  (assoc (begun (camp (pawn "Ana Holt" 12 :idle-until 1000000))) :fires {[12 5] 1.0})]
    (is (= ["Ana Holt burnt to death." "Ana had caught fire on day 1." "Nobody is left." (advice :colonist-burnt)]
           (paragraphs (burn far))))
    (is (= "Ana had caught fire on day 1. The fire had broken out on day 1."
           (second (paragraphs (burn (entity/add-entity far (entity/make-built :wood-wall [14 5])))))))))
