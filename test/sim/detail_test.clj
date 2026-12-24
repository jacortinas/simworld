(ns sim.detail-test
  "The pure detail-tab content: each tab producer emits the right row vocabulary
   over a pawn. Headless (the GL pane is untested), like sim.inspect / sim.mood."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.detail :as detail]))

;; Bio/Needs read trait/backstory/skill defs; reload bundled defs each test so a
;; sibling ns can't leave the registry partial (mirrors sim.inspect-test).
(use-fixtures :each (fn [t] (defs/load!) (t)))

(deftest bio-rows-surface-identity
  (testing "a generated pawn yields name, gender/age, backstories, traits, skills"
    (let [pawn {:kind :pawn :name "Mira Kade" :gender :female :age 43
                :backstory {:childhood :colony-kid :adulthood :cook}
                :traits #{:steadfast}
                :skills {:shooting {:level 6 :passion :minor :xp 0.0}}}]
      (is (= [{:type :text   :s "Mira Kade"}
              {:type :text   :s "female, 43"}
              {:type :text   :s "Childhood: Colony Kid"}
              {:type :text   :s "Adulthood: Line Cook"}
              {:type :header :s "Traits"}
              {:type :text   :s "Steadfast"}
              {:type :header :s "Skills"}
              {:type :text   :s "Shooting 6 *"}]            ; minor passion -> " *"
             (detail/bio-rows nil pawn))))))

(deftest bio-rows-degrade-for-a-bare-pawn
  (testing "an un-generated pawn yields just its name (every absent field skipped)"
    (is (= [{:type :text :s "Dave"}]
           (detail/bio-rows nil {:kind :pawn :name "Dave"})))))

(deftest needs-rows-bars-mood-and-thoughts
  (testing "a bar per need the player can do something about, then a Mood bar, then a note
            per active thought"
    (let [pawn {:kind :pawn :needs {:food 0.2 :rest 0.8 :recreation 0.5}}
          rows (detail/needs-rows nil pawn)]
      (is (= [:header :bar :bar :header :bar :note :note] (mapv :type rows)))
      (is (= ["Food" "Rest"]
             (->> rows (filter #(= :bar (:type %))) (map :label) butlast)))
      (is (== 0.2 (:frac (nth rows 1))) "Food bar reads the need value")
      (is (= "Mood 56%" (:label (nth rows 4))))
      (is (= ["Hungry  -6%" "Extremely low expectations  +30%"] (map :s (drop 5 rows)))))))

(deftest the-mood-meter-says-where-mood-is-heading
  (let [meter (fn [mood] (nth (detail/needs-rows nil {:kind :pawn :mood mood}) 4))]
    (is (= ["Mood 40%, rising to 62%" 0.4] ((juxt :label :frac) (meter 0.4))))
    (is (= "Mood 70%, falling to 62%" (:label (meter 0.7))))
    (is (= "Mood 62%" (:label (meter 0.62))))))

(deftest needs-rows-show-memory-thoughts
  (testing "a stored memory thought appears as a note alongside situational ones"
    (let [pawn {:kind :pawn :needs {:food 0.9} :thoughts [{:def :slept-outside :age 0}]}
          rows (detail/needs-rows nil pawn)]
      (is (some #(= {:type :note :s "Slept outside  -4%"} %) rows)))))

(deftest needs-rows-headlines-a-mental-break
  (testing "a breaking pawn's Needs tab leads with the break (the most urgent thing)"
    (let [pawn {:kind :pawn :needs {:food 0.05}
                :mental-state {:id :sad-wander :age 0}}
          rows (detail/needs-rows nil pawn)]
      (is (= {:type :header :s "! Mental break: Sad wandering"} (first rows))))))

(deftest stub-tabs-have-placeholders
  (is (= [{:type :note :s "No injuries"}]        (detail/health-rows nil {})))
  (is (= [{:type :note :s "Unarmed, no apparel"}] (detail/gear-rows nil {}))))

(deftest the-health-tab-says-what-is-missing
  (let [gone  {:def :missing :part :left-leg :severity 30.0 :age 0 :tended? false}
        lines (fn [& health] (set (map :s (detail/health-rows nil {:health (vec health)}))))]
    (is (contains? (lines gone) "Missing left leg (fresh)"))
    (is (contains? (lines (assoc gone :tended? true)) "Missing left leg"))))

(deftest the-health-tab-says-how-far-hunger-has-gone
  (let [rows (detail/health-rows nil {:malnutrition 0.43})]
    (is (some #{{:type :bad-bar :label "Malnutrition 43%, moderate" :frac 0.43}} rows))
    (is (not-any? #(= "Injuries" (:s %)) rows))))

(deftest rows-dispatches-by-tab-id
  (let [pawn {:kind :pawn :name "X" :needs {:food 0.9}}]
    (is (= (detail/bio-rows   nil pawn) (detail/rows nil pawn :bio)))
    (is (= (detail/needs-rows nil pawn) (detail/rows nil pawn :needs)))
    (testing "an unknown tab id falls back to the first tab (reload-safe)"
      (is (= (detail/bio-rows nil pawn) (detail/rows nil pawn :bogus))))))

(deftest tabs-registry-is-complete
  (is (= [:bio :needs :health :gear] (map :id (take 4 (detail/tabs nil {:kind :pawn}))))
      "and after them whatever the systems bring"))

(deftest a-stranger-shows-who-they-are-but-not-how-they-feel
  (let [them {:kind :pawn :name "Odo" :gender :male :age 51 :faction :elsewhere :needs {:food 0.1}}]
    (is (= [:bio :health :gear] (map :id (take 3 (detail/tabs nil them)))))
    (is (= ["Odo" "male, 51, Stranger"] (map :s (detail/rows nil them :bio))) "whose side they are on")
    (is (= [{:type :text :s "Ada"} {:type :text :s "Stranger"}]
           (detail/rows nil {:kind :pawn :name "Ada" :faction :elsewhere} :bio)))
    (testing "with Needs left open from a colonist, the pane shows something they do have"
      (is (= :bio (:id (detail/tab nil them :needs))))
      (is (= (detail/bio-rows nil them) (detail/rows nil them :needs)))
      (is (= :needs (:id (detail/tab nil (dissoc them :faction) :needs)))))))
