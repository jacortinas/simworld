(ns sim.research-checks-test
  "The rules the research tree has to keep, run over the bundled content, plus one broken
   example per rule to prove that each rule can fail."
  (:require
   [clojure.string      :as str]
   [clojure.test        :refer [deftest is testing use-fixtures]]
   [sim.defs            :as defs]
   [sim.entity          :as entity]
   [sim.job             :as job]
   [sim.plug :as plug]
   [sim.research        :as research]
   [sim.research-checks :as checks]
   [sim.simulation      :as simulation]
   [sim.tile            :as tile]
   [sim.world           :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(deftest the-bundled-tree-is-sound
  (is (= [] (checks/problems))))

;; --- each rule can fail ----------------------------------------------------

(def ^:private sound
  {:nodes       {:a {:tier 1 :unlocks [:hut]}
                 :b {:tier 1 :unlocks [:tower] :requires [:a]
                     :idea {:deed :lived-in-hut}}}
   :things      {:hut   {:kind :building}
                 :tower {:kind :building}
                 :tent  {:kind :building :from-start? true}
                 :wood  {:kind :item}}
   :tiers       {1 {}}
   :backstories {:mason {:ideas [:a]}}
   :deeds       {:lived-in-hut {:needs #{:hut}}
                 :lived-in-tower {:needs #{:tower}}}})

(defn- only-problem [content fragment]
  (let [ps (checks/problems content)]
    (is (= 1 (count ps)) (str ps))
    (is (str/includes? (str (first ps)) fragment) (str ps))))

(deftest every-rule-can-fail
  (is (= [] (checks/problems sound)) "the example itself is sound")
  (testing "a node must unlock something, and something that exists"
    (only-problem (assoc-in sound [:nodes :c] {:tier 1 :unlocks []}) "unlocks nothing")
    (only-problem (assoc-in sound [:nodes :c] {:tier 1 :unlocks [:moat]}) ":moat"))
  (testing "a building is unlocked by a node or known from the start, and not both"
    (only-problem (assoc-in sound [:things :barn] {:kind :building}) ":barn can never be had")
    (only-problem (assoc-in sound [:things :hut :from-start?] true) ":hut is known from the start"))
  (testing "prerequisites exist and do not loop"
    (only-problem (assoc-in sound [:nodes :a :requires] [:zzz]) "requires :zzz")
    (is (some #(str/includes? % "requires itself")
              (checks/problems (assoc-in sound [:nodes :a :requires] [:b])))))
  (testing "an idea is possible before the node it helps with"
    (only-problem (assoc-in sound [:nodes :b :idea :deed] :lived-in-tower) "needs :tower")
    (only-problem (assoc-in sound [:nodes :b :requires] []) "needs :hut"))
  (testing "an idea waits for something that is counted"
    (only-problem (assoc-in sound [:nodes :b :idea :deed] :wished) "nothing counts"))
  (testing "tiers and backstories point at things that exist"
    (only-problem (assoc-in sound [:nodes :a :tier] 9) "tier 9")
    (only-problem (assoc-in sound [:backstories :mason :ideas] [:zzz]) "backstory :mason")))

;; --- every registered deed is really counted, by playing it out -------------

(defn- run [w n] (nth (iterate simulation/tick w) n))

(defn- pawn-id [w] (:id (first (entity/pawns w))))

(def ^:private playing
  "deed -> a world in which one colonist is about to do it."
  {:rock-mined
   (fn []
     (-> (world/initial-world {:width 8 :height 8})
         (update :grid tile/set-tile 4 4 :stone)
         (assoc :mine-cells #{[4 4]})
         (entity/add-entity (entity/make-pawn "Mira" [2 4]))))
   :bush-picked
   (fn []
     (-> (world/initial-world {:width 8 :height 8})
         (entity/add-entity (assoc (entity/make-flora :berry-bush [4 4]) :chop? true))
         (entity/add-entity (entity/make-pawn "Mira" [2 4]))))
   :slept-on-ground
   (fn []
     (-> (world/initial-world {:width 8 :height 8})
         (entity/add-entity (-> (entity/make-pawn "Mira" [2 4])
                                (assoc-in [:needs :rest] 0.98)
                                (assoc :job (assoc (job/sleep nil) :state :in-progress))))))})

(deftest every-deed-is-counted-when-it-happens
  (is (= (set (keep #(when (= 'sim.research (:owner %)) (:id %)) (plug/entries :deed))) (set (keys playing)))
      "a new deed needs an example of somebody doing it")
  (doseq [[deed start] playing]
    (testing deed
      (let [w  (start)
            w' (run w 1000)]
        (is (zero? (research/deed-count w deed)))
        (is (= {(pawn-id w) 1} (get-in w' [:research :deeds deed]))
            "once, for the colonist who did it")))))
