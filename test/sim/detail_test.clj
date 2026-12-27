(ns sim.detail-test
  "What the tabs of a person say, as rows."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.detail :as detail]
   [sim.systems]))

;; Rows read trait/backstory/skill defs; reload bundled defs each test so a
;; sibling ns can't leave the registry partial (mirrors sim.inspect-test).
(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- said [{:keys [items]}] (str/join (map #(or (:s %) %) items)))
(defn- line [rows label] (first (filter #(= label (:label %)) rows)))

(deftest the-first-tab-says-who-it-is-and-what-they-can-do
  (let [pawn {:kind :pawn :name "Mira Kade" :gender :female :age 43
              :backstory {:childhood :colony-kid :adulthood :cook}
              :traits #{:steadfast}
              :skills {:medicine {:level 0 :xp 0.0} :shooting {:level 6 :passion :minor :xp 0.0}
                       :mining {:level 9 :passion :major :xp 0.0}}}
        [who & skills] (detail/skill-rows nil pawn)]
    (is (= "Woman, 43. Colony Kid, then line Cook. Steadfast." (said who)))
    (is (= [["Mining" 9 2] ["Shooting" 6 1] ["Medicine" 0 0]] (map (juxt :label :value :passion) skills)) "the best first"))
  (testing "somebody of whom nothing is known has a name"
    (is (= [{:type :text :items ["Dave"]}] (detail/skill-rows nil {:kind :pawn :name "Dave"})))))

(deftest mood-says-where-it-is-heading-and-why
  (let [rows (fn [m] (detail/mood-rows nil (merge {:kind :pawn :needs {:food 0.2 :rest 0.8 :recreation 0.5}} m)))
        head #(said (first (rows {:mood %})))]
    (is (= ["Mood 40, rising to 56" "Mood 70, falling to 56" "Mood 56, steady"] (map head [0.4 0.7 0.56])))
    (is (= ["−6" :bad] ((juxt :value :tone) (line (rows {}) "Hungry"))))
    (is (= ["+30" :good] ((juxt :value :tone) (line (rows {}) "Extremely low expectations"))))
    (is (= ["−6" "+32" "+30"] (keep :value (rows {}))) "what weighs on them first, then what cheers them")
    (testing "a memory says for how long"
      (is (some #(re-find #"Costs 4 mood, for 1 day more" %)
                (:lines (:explain (line (rows {:thoughts [{:def :slept-outside :age 0}]}) "Slept outside"))))))
    (is (re-find #"below 35" (:s (last (rows {})))))
    (testing "a break is the headline"
      (is (= {:type :header :s "Sad wandering" :tone :warn} (first (rows {:mental-state {:id :sad-wander :age 0}})))))))

(deftest health-says-what-is-missing-and-what-wants-a-bandage
  (is (= "No injuries." (said (first (detail/health-rows nil {})))))
  (let [gone {:def :missing :part :left-leg :severity 30.0 :age 0 :tended? false}
        leg  (fn [& health] (line (detail/health-rows nil {:health (vec health)}) "Missing left leg"))]
    (is (= ["no bandage" :warn] ((juxt :value :tone) (leg gone))))
    (is (= ["bandaged" nil] ((juxt :value :tone) (leg (assoc gone :tended? true)))))
    (is (some? (line (detail/health-rows nil {:health [gone]}) "Pain")) "and what it does to them")))

(deftest health-says-how-far-hunger-has-gone
  (is (= {:type :bar :label "Hunger, moderate" :frac 0.43 :tone :warn}
         (line (detail/health-rows nil {:malnutrition 0.43}) "Hunger, moderate"))))

(deftest health-says-how-cold-they-are-and-what-to-do-about-it
  (let [row (line (detail/health-rows nil {:conditions {:hypothermia 0.4}}) "Hypothermia, serious")]
    (is (= [0.4 :warn] ((juxt :frac :tone) row)))
    (is (re-find #"warm" (first (:lines (:explain row)))))))

(deftest rows-goes-by-the-tab
  (let [pawn {:kind :pawn :name "X" :needs {:food 0.9}}]
    (is (= (detail/skill-rows nil pawn) (detail/rows nil pawn :skills)))
    (is (= (detail/mood-rows nil pawn) (detail/rows nil pawn :mood)))
    (is (= (detail/skill-rows nil pawn) (detail/rows nil pawn :bogus)) "the first one if there is no such tab")))

(deftest a-stranger-shows-who-they-are-but-not-how-they-feel
  (let [them {:kind :pawn :name "Odo" :gender :male :age 51 :faction :elsewhere :needs {:food 0.1}}]
    (is (not-any? #{:mood} (map :id (detail/tabs nil them))))
    (is (some #{:mood} (map :id (detail/tabs nil (dissoc them :faction)))))
    (is (= "Man, 51. Stranger." (said (first (detail/rows nil them :skills)))) "whose side they are on")
    (is (= :skills (:id (detail/tab nil them :mood))) "with Mood left open from a colonist")))
