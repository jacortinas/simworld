(ns sim.alerts-test
  "The alert detectors are pure (world) -> [alert], so they are asserted over
   hand-built worlds, the sim.detail-test discipline. Every trap the detectors
   were written to dodge gets its own case: the tended-wound path, the
   pawn-priorities default merge, and stack :count vs entity count."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.alerts   :as alerts]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.mood     :as mood]
   [sim.plug     :as plug]
   [sim.world    :as world]
   [sim.zone     :as zone]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- world builders --------------------------------------------------------

(defn- base-world [] (world/initial-world {:width 10 :height 10}))

(defn- with-entities
  "Add each entity to a fresh world through the add-entity chokepoint, so the
   derived :kinds index (which entity/pawns and entity/items read) is correct."
  [ents]
  (reduce entity/add-entity (base-world) ents))

(defn- pawn
  "A minimal colonist. Needs default to full so nothing else fires."
  ([name] (pawn name {}))
  ([name extra]
   (merge {:kind :pawn :name name :needs {:food 1.0 :rest 1.0 :recreation 1.0}}
          extra)))

(defn- food
  "A stack of `n` meals on the ground."
  [n]
  {:kind :item :def :food :material :food :count n :pos [1 1]})

(def ^:private cut          {:def :cut :part :left-leg :severity 7.0 :tended? false})
(def ^:private tended-cut   (assoc cut :tended? true))
(def ^:private bruise       {:def :bruise :part :torso :severity 7.0 :tended? false})
(def ^:private crippling    {:def :cut :part :brain :severity 9.5 :tended? false})

(defn- alert-by [world id]
  (first (filter #(= id (:id %)) (alerts/alerts world))))

;; --- quiet by default ------------------------------------------------------

(deftest healthy-colony-raises-nothing
  (testing "the quiet-by-default guarantee: a fed, whole colony has no alerts"
    (let [w (with-entities [(pawn "Ana") (pawn "Bo") (food 40)])]
      (is (= [] (alerts/alerts w))))))

(deftest empty-colony-raises-nothing
  (testing "no pawns at all: even low-food stays quiet (nobody to feed)"
    (is (= [] (alerts/alerts (base-world))))))

(deftest alerts-are-deterministic
  (let [w (with-entities [(pawn "Ana" {:health [cut]}) (food 40)])]
    (is (= (alerts/alerts w) (alerts/alerts w))
        "the same world yields an identical vector across calls")))

(deftest a-world-is-looked-at-once
  (let [asked     (atom 0)
        colonists entity/colonists
        w         (with-entities [(pawn "Ana" {:health [cut]}) (food 40)])]
    (with-redefs [entity/colonists (fn [w] (swap! asked inc) (colonists w))]
      (let [now? (fn [w] (reset! asked 0) [(count (alerts/alerts w)) (pos? @asked)])]
        (is (= [1 true] (now? w)))
        (is (= [1 false] (now? w)) "however many widgets ask")
        (is (= [0 true] (now? (assoc-in w [:entities (:id (first (colonists w))) :health] []))) "another world")
        (is (= [1 true] (now? w)))
        (defs/load!)
        (is (= [1 true] (now? w)) "the content was loaded anew")
        (try
          (plug/add! :alert {:id :pretend/raid :severity :note :detect (constantly {:count 1 :label "Raid"})})
          (is (= [2 true] (now? w)) "somebody else has something to say")
          (finally (plug/remove! :alert :pretend/raid)))))))

(deftest asking-for-one-thought-is-as-good-as-asking-for-all
  (let [w (base-world)]
    (doseq [food [0.0 0.05 0.2 1.0] rest [0.0 0.005 0.1 0.2 1.0] wasted [0.0 0.3 0.9] wounds [[] [cut]]
            :let [p   (pawn "Ana" {:needs {:food food :rest rest} :malnutrition wasted :health wounds})
                  all (set (map :id (mood/active-thoughts w p)))]
            id   [:starving :ravenous :hungry :exhausted :tired :drowsy :minor-pain :nothing]]
      (is (= (contains? all id) (mood/feels? w p id)) [id food rest wasted]))))

;; --- downed ----------------------------------------------------------------

(deftest one-downed-pawn-raises-one-critical-alert
  (let [w (with-entities [(pawn "Ana" {:health [crippling]}) (food 40)])
        a (alert-by w :pawn-downed)]
    (is (some? a) "a brain-crippled pawn is downed")
    (is (= :critical (:severity a)))
    (is (= 1 (:count a)))
    (is (= (:id (first (entity/pawns w))) (:pawn-id a)))
    (is (re-find #"Ana" (:label a)))))

(deftest nobody-needs-to-hear-of-the-downed-who-are-in-bed
  (let [lying (fn [fields] (with-entities [(pawn "Ana" (merge {:health [crippling]} fields)) (food 40)]))]
    (is (nil? (alert-by (lying {:job {:type :downed :bed-id 9}}) :pawn-downed)))
    (is (nil? (alert-by (lying {:carried-by 9}) :pawn-downed)) "or on the way there")
    (is (some? (alert-by (lying {:job {:type :downed}}) :pawn-downed)) "on the ground they do")))

(deftest two-downed-pawns-aggregate-with-the-lower-id
  (let [w   (with-entities [(pawn "Ana" {:health [crippling]})
                            (pawn "Bo"  {:health [crippling]})
                            (food 40)])
        ids (mapv :id (entity/pawns w))
        a   (alert-by w :pawn-downed)]
    (is (= 2 (:count a)) "ONE alert with a count, never one alert per pawn")
    (is (= (first ids) (:pawn-id a)) "the lowest affected id, deterministically")
    (is (re-find #"2 colonists" (:label a)))))

;; --- needs tending ---------------------------------------------------------

(deftest untended-bleeding-wound-raises-needs-tending
  (let [a (alert-by (with-entities [(pawn "Ana" {:health [cut]}) (food 40)]) :needs-tending)]
    (is (some? a))
    (is (= :critical (:severity a)))
    (is (re-find #"Ana" (:label a)))))

(deftest a-tended-wound-raises-nothing
  (testing "the path most likely to regress: tending clears the alert"
    (is (nil? (alert-by (with-entities [(pawn "Ana" {:health [tended-cut]}) (food 40)])
                        :needs-tending)))))

(deftest a-bruise-wants-a-bandage-too
  (is (some? (alert-by (with-entities [(pawn "Ana" {:health [bruise]}) (food 40)])
                       :needs-tending))))

;; --- starving --------------------------------------------------------------

(deftest starving-uses-the-mood-systems-definition
  (let [starving (with-entities [(pawn "Ana" {:needs {:food 0.0}}) (food 40)])
        hungry   (with-entities [(pawn "Ana" {:needs {:food 0.05}}) (food 40)])]
    (is (some? (alert-by starving :starving)) "nothing left in them")
    (is (nil? (alert-by hungry :starving))    "ravenous is bad, but not an alert")))

(deftest whoever-is-about-to-starve-comes-first
  (let [thin   (fn [name m food] (pawn name {:malnutrition m :needs {:food food}}))
        w      (with-entities [(thin "Ana" 0.1 0.0) (thin "Bo" 0.6 0.0) (thin "Cy" 0.7 0.5) (food 40)])
        a      (alert-by w :starving)
        [_ bo] (entity/pawns w)]
    (is (= ["Starving to death: Bo" 1 (:id bo)] ((juxt :label :count :pawn-id) a))
        "not Ana, who has days, nor Cy, who has eaten")))

;; --- no doctor -------------------------------------------------------------

(deftest no-doctor-does-not-fire-for-a-default-colony
  (testing "the pawn-priorities merge trap: a fresh pawn has Doctor at the
            default priority, so a wounded colony with one healthy colonist is
            NOT doctorless"
    (let [w (with-entities [(pawn "Ana" {:health [cut]}) (pawn "Bo") (food 40)])]
      (is (nil? (alert-by w :no-doctor))))))

(deftest no-doctor-fires-when-everyone-able-is-down
  (let [w (with-entities [(pawn "Ana" {:health [cut crippling]})
                          (pawn "Bo"  {:health [crippling]})
                          (food 40)])
        a (alert-by w :no-doctor)]
    (is (some? a) "wounded present and every colonist downed")
    (is (= :warn (:severity a)))
    (is (= "No colonist can treat the wounded" (:label a)))))

(deftest no-doctor-fires-when-doctor-work-is-switched-off
  (let [w (with-entities [(pawn "Ana" {:health [cut]
                                       :work-priorities {:doctor 0}})
                          (food 40)])]
    (is (some? (alert-by w :no-doctor))
        "an explicit 0 disables Doctor even though the defaults would enable it")))

;; --- mental break ----------------------------------------------------------

(deftest mental-break-alert-carries-the-break-label
  (let [w (with-entities [(pawn "Ana" {:mental-state {:id :sad-wander :age 0}})
                          (food 40)])
        a (alert-by w :mental-break)]
    (is (some? a))
    (is (= :warn (:severity a)))
    (is (re-find #"Ana" (:label a)))
    (is (re-find #"Sad wandering" (:label a)) "the label comes from mental/breaks")))

;; --- break risk ------------------------------------------------------------

(deftest a-low-mood-warns-before-the-breakdown
  (let [risk (fn [& moods]
               (->> (with-entities (conj (map-indexed #(pawn (str "P" %1) {:mood %2}) moods) (food 40)))
                    alerts/alerts
                    (mapv (juxt :severity :label :pawn-id))))]
    (is (= [] (risk 0.35 0.6)))
    (is (= [:warn "Minor break risk: P1"] (take 2 (first (risk 0.6 0.3)))))
    (is (= [[:critical "Major break risk: 2 colonists"]] (map #(take 2 %) (risk 0.3 0.1 0.1)))
        "the worse alert speaks for both")
    (is (= [[:critical "Extreme break risk: P0"]] (map #(take 2 %) (risk 0.01))))
    (testing "not once they are breaking down"
      (is (= [:mental-break]
             (map :id (alerts/alerts (with-entities [(pawn "Ana" {:mood 0.01 :mental-state {:id :sad-wander :age 0}})
                                                     (food 40)]))))))))

;; --- low food --------------------------------------------------------------

(defn- settled
  "A colony old enough to have laid in food, with a stockpile where `food` lies."
  [ents]
  (-> (with-entities ents)
      (assoc :clock alerts/low-food-silent)
      (zone/add-stockpile [1 1] [1 1])))

(deftest low-food-compares-storage-against-colonist-count
  (let [w (settled [(pawn "Ana") (pawn "Bo") (pawn "Cy") (food 6)])
        a (alert-by w :low-food)]
    (is (= "Low food (6 meals stored)" (:label a)))
    (is (nil? (alert-by (assoc w :clock 0) :low-food)) "a new colony gets time to settle in")))

(deftest low-food-counts-what-fills-a-stomach
  (testing "one stack of 5 is 5 meals, and a meal fills 0.9 of a stomach"
    (is (nil? (alert-by (settled [(pawn "Ana") (food 5)]) :low-food)))
    (is (some? (alert-by (settled [(pawn "Ana") (food 4)]) :low-food))))
  (testing "berries count for what is in them: 18 to a meal"
    (let [berries (fn [n] (assoc (food n) :def :berries :material :berries))]
      (is (= "Low food (3 meals stored)"
             (:label (alert-by (settled [(pawn "Ana") (food 1) (berries 45)]) :low-food))))
      (is (nil? (alert-by (settled [(pawn "Ana") (food 1) (berries 70)]) :low-food))))))

(deftest food-lying-about-is-not-in-storage
  (doseq [pos [nil [2 2]]]
    (is (some? (alert-by (settled [(pawn "Ana") (assoc (food 20) :pos pos)]) :low-food)) pos)))

;; --- ordering --------------------------------------------------------------

(deftest the-most-severe-alert-comes-first
  (let [w (with-entities [(pawn "Ana" {:health [cut crippling] :needs {:food 0.05}})
                          (food 1)])
        severities (map :severity (alerts/alerts w))]
    (is (< 1 (count (distinct severities))))
    (is (every? #{:critical :warn :note} severities))
    (is (apply <= (map {:critical 0 :warn 1 :note 2} severities)))))

(deftest every-alert-carries-a-details-tab
  (let [w (with-entities [(pawn "Ana" {:health [cut]}) (food 1)])]
    (is (every? #(contains? #{:bio :needs :health :gear :social} (:tab %))
                (alerts/alerts w))
        "a click on an alert knows which pane tab to open")))
