(ns sim.mood-test
  "Mood: what a colonist's life is worth to them (the target), and how their mood follows
   it over the hours."
  (:require
   [farming.farming :as farming]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.events     :as events]
   [sim.job        :as job]
   [sim.mood       :as mood]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

;; Memory-thought tests resolve thoughts.edn; reload bundled defs each test so a
;; sibling ns can't leave the registry partial (mirrors sim.inspect-test).
(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- pawn [& {:as fields}] (merge {:kind :pawn} fields))

;; None of what is asked here reads the world, so nil is a fine stand-in.
(def ^:private w nil)

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 1e-9))
(defn- ids [p] (disj (set (map :id (mood/active-thoughts w p))) :expectations))

;; --- the target -----------------------------------------------------------

(deftest a-colonist-with-no-troubles-is-content
  (is (near? 0.62 (mood/target w (pawn :needs {:food 1.0}))) "0.32, and 0.30 for expecting little")
  (is (near? 0.62 (mood/target w (pawn))) "absent needs read as full"))

(deftest traits-shift-the-target
  (is (near? 0.74 (mood/target w (pawn :traits #{:sanguine}))))
  (is (near? 0.56 (mood/target w (pawn :traits #{:pessimist})))))

(deftest needs-weigh-more-the-worse-they-are
  (let [offset (fn [needs] (- (mood/target w (pawn :needs needs)) 0.62))]
    (testing "one band at a time, and nothing yet at the 30% where people go to eat"
      (doseq [[food id hit] [[0.29 nil 0.0] [0.24 nil 0.0] [0.23 :hungry -0.06] [0.12 :hungry -0.06]
                             [0.11 :ravenous -0.12] [0.01 :ravenous -0.12] [0.0 :starving -0.20]]]
        (is (= (if id #{id} #{}) (ids (pawn :needs {:food food}))) (str "food " food))
        (is (near? hit (offset {:food food})) (str "food " food))))
    (testing "with nothing left in them it is malnutrition that goes on weighing more"
      (doseq [[m hit] [[0.0 -0.20] [0.19 -0.20] [0.2 -0.26] [0.4 -0.32] [0.6 -0.38] [0.8 -0.44]]]
        (let [p (pawn :needs {:food 0.0} :malnutrition m)]
          (is (= [:starving] (remove #{:expectations} (map :id (mood/active-thoughts w p)))) (str m))
          (is (near? (max 0.0 (+ 0.62 hit)) (mood/target w p)) (str m))))
      (is (= #{} (ids (pawn :needs {:food 0.9} :malnutrition 0.7))) "and none of it once they have eaten"))
    (doseq [[rest id hit] [[0.28 nil 0.0] [0.27 :drowsy -0.06] [0.13 :tired -0.12]
                           [0.01 :tired -0.12] [0.0 :exhausted -0.18]]]
      (is (= (if id #{id} #{}) (ids (pawn :needs {:rest rest}))) (str "rest " rest))
      (is (near? hit (offset {:rest rest})) (str "rest " rest)))))

(deftest the-target-stays-within-0-and-1
  (is (= 0.0 (mood/target w (pawn :needs {:food 0.0 :rest 0.0} :traits #{:depressive}
                                  :health [{:def :cut :part :torso :severity 70.0}]))))
  (is (= 1.0 (mood/target w (pawn :traits #{:sanguine} :thoughts [{:def :catharsis :age 0}])))))

(deftest work-one-loves-lifts-the-mood-while-doing-it
  (let [builder (fn [passion phase]
                  (pawn :skills {:construction {:level 5 :passion passion :xp 0.0}}
                        :job    (assoc (job/construct 9 [0 0]) :phase phase)))]
    (is (near? 0.76 (mood/target w (builder :major :build))))
    (is (near? 0.70 (mood/target w (builder :minor :build))))
    (is (near? 0.62 (mood/target w (builder :none :build))))
    (is (near? 0.62 (mood/target w (builder :major :go-to-site))) "walking there is not it")
    (is (near? 0.62 (mood/target w (assoc (builder :major :build) :job nil))))
    (testing "farming is one of the things to love"
      (is (near? 0.76 (mood/target w (pawn :skills {:plants {:level 5 :passion :major :xp 0.0}}
                                           :job    (assoc (farming/sow :rice-plant [0 0] [0 1]) :phase :sow))))))))

;; --- memories -------------------------------------------------------------

(deftest a-memory-that-does-not-stack-starts-afresh
  (let [once (mood/add-thought [] :had-idea)]
    (is (= [{:def :had-idea :age 0}] once))
    (is (= once (mood/add-thought (assoc-in once [0 :age] 99) :had-idea)))
    (is (= 2 (count (mood/add-thought once :catharsis))) "another kind is another memory")))

(deftest every-disturbance-counts-in-full
  (let [woken (nth (iterate #(mood/add-thought % :disturbed-sleep) []) 3)]
    (is (near? -0.03 (- (mood/target w (pawn :thoughts woken)) 0.62)))))

(deftest griefs-add-up-each-a-little-less
  (let [die    (fn [thoughts n] (nth (iterate #(mood/add-thought % :colonist-died) thoughts) n))
        weight (fn [n] (- (mood/target w (pawn :thoughts (die [] n))) 0.62))]
    (is (near? -0.03 (weight 1)))
    (is (near? (* -0.03 1.75) (weight 2)))
    (is (near? (* -0.03 (+ 1 0.75 0.5625 0.421875 0.31640625)) (weight 5)))
    (testing "five is all one can carry: the sixth renews the oldest"
      (let [aged (map-indexed (fn [i t] (assoc t :age (* 100 i))) (die [] 5))]
        (is (= [0 100 200 300 0] (map :age (die aged 1))))))
    (testing "they show as one line"
      (is (= ["A colonist died x2"] (map :label (mood/memory-thoughts (pawn :thoughts (die [] 2)))))))))

(deftest a-memory-lasts-exactly-its-duration
  (let [aged (fn [age] (mood/age-thoughts {:thoughts [{:def :catharsis :age age}]} 125))]
    (is (= [{:def :catharsis :age 90000}] (aged 89875)))
    (is (= [] (aged 90000)))))

(deftest an-unknown-memory-weighs-nothing
  (is (near? 0.62 (mood/target w (pawn :thoughts [{:def :bogus :age 0}])))))

;; --- the mood follows -----------------------------------------------------

(defn- alone
  "A world with one colonist carrying `fields`, their needs met for a day."
  [fields]
  (entity/add-entity (world/initial-world {:width 12 :height 12 :seed 3})
                     (merge (entity/make-pawn "Mira" [5 5]) fields)))
(defn- mira [world] (first (entity/pawns world)))
(defn- hours [world h] (nth (iterate simulation/tick world) (* h calendar/ticks-per-hour)))
(defn- mood-of [world] (mood/mood world (mira world)))

(deftest mood-rises-12-points-an-hour-and-sinks-8
  (let [w (alone {:mood 0.30})]
    (is (< 0.409 (mood-of (hours w 1)) 0.421))
    (testing "and stops where it was heading"
      (is (near? 0.62 (mood-of (hours w 4))))))
  (is (< 0.719 (mood-of (hours (alone {:mood 0.80}) 1)) 0.729)))

(deftest somebody-new-is-not-in-a-mood-yet
  (is (near? 0.62 (mood-of (assoc (alone {}) :clock (* 2 calendar/ticks-per-hour))))
      "with the chill of the early morning gone"))

(deftest mood-stands-still-in-sleep
  (let [w (hours (alone {:mood 0.30 :job (assoc (job/sleep nil) :state :in-progress)
                         :needs {:food 1.0 :rest 0.1}})
                 2)]
    (is (= :asleep (:phase (:job (mira w)))))
    (is (near? 0.30 (mood-of w)))))

(deftest seeing-a-death-is-worse-than-hearing-of-it
  (let [w (reduce entity/add-entity (world/initial-world {:width 40 :height 40})
                  [(entity/make-pawn "Near" [5 5])
                   (entity/make-pawn "Far" [30 30])
                   (assoc (entity/make-pawn "Asleep" [6 6]) :job (job/sleep nil))])
        w (events/handle w (events/event :pawn-died {:pawn-id 99 :name "Bo" :at [5 8]}))]
    (is (= {"Near" [:witnessed-death] "Far" [:colonist-died] "Asleep" [:colonist-died]}
           (into {} (map (juxt :name #(map :def (:thoughts %)))) (entity/pawns w))))))
