(ns exposure.exposure-test
  "What cold and heat do to people. The numbers are RimWorld's, per day."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.entity      :as entity]
   [exposure.exposure    :as exposure]
   [sim.field       :as field]
   [sim.health      :as health]
   [sim.letters     :as letters]
   [sim.mood        :as mood]
   [sim.schedule    :as schedule]
   [sim.simulation  :as simulation]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(def ^:private day 240)       ; rare turns

(defn- near? [a b] (< (Math/abs (- (double a) (double b))) 0.015))
(defn- after "What `pawn` has of `id` after `turns` at `degrees`." [pawn id degrees turns]
  (health/condition (nth (iterate #(exposure/suffer % degrees) pawn) turns) id))
(def ^:private somebody {:kind :pawn})

(deftest cold-grows-by-the-degree
  (testing "nothing at all down to ten degrees under what is comfortable"
    (is (= somebody (exposure/suffer somebody 14) (exposure/suffer somebody 0) (exposure/suffer somebody -1.5))))
  (is (near? 0.75 (after somebody :hypothermia -5 day)) "not less than this a day")
  (is (near? 0.99 (after somebody :hypothermia -17 day)))
  (is (= 0.0 (after somebody :heatstroke -17 day))))

(deftest so-does-heat
  (is (= somebody (exposure/suffer somebody 35.9)))
  (is (near? 0.375 (after somebody :heatstroke 38 day)))
  (is (near? 0.97 (after somebody :heatstroke 51 day)))
  (testing "a hundred degrees more is not a hundred times worse"
    (is (< 1.45 (/ (after somebody :heatstroke 136 24) (after somebody :heatstroke 86 24)) 1.55))))

(deftest it-passes-in-comfort-and-only-there
  (let [cold (health/with-condition somebody :hypothermia 0.5)]
    (is (= 0.5 (after cold :hypothermia 5 day)) "at 5 degrees it gets no worse and no better")
    (is (< 0.04 (after cold :hypothermia 15 12) 0.2) "an hour or two by the fire do wonders")
    (is (= somebody (nth (iterate #(exposure/suffer % 15) cold) 40)) "and then nothing is left of it")
    (is (near? 0.0 (after (health/with-condition somebody :heatstroke 0.3) :heatstroke 0 24)) "heat passes in the cold too")))

(defn- place
  "A world with one colonist, `degrees` warm all over, but only at the start."
  [degrees & [fields]]
  (assoc (entity/add-entity (assoc (world/initial-world {:width 12 :height 12 :seed 3}) :clock 7500)
                            (merge (entity/make-pawn "Mira" [5 5]) fields))
         :heat (field/field 12 12 (int-array 144 (int (* 1000 degrees))))))

(defn- mira [w] (first (entity/pawns w)))

(deftest it-weighs-on-them-by-the-degree
  (let [feel (fn [degrees] (->> (mood/active-thoughts (place degrees) (mira (place degrees)))
                                (filter #(#{:chilly :cold :freezing :sweaty :hot :sweltering} (:id %)))
                                (map (juxt :id :offset))))]
    (is (= [[] [[:chilly -0.04]] [[:chilly -0.04]] [[:cold -0.08]] [[:freezing -0.12]] [[:freezing -0.12]]]
           (map feel [8.5 8.3 -1 -2 -12 -40])))
    (is (= [[] [[:sweaty -0.04]] [[:hot -0.08]] [[:sweltering -0.12]]] (map feel [25.9 27 37 80])))))

(deftest it-weakens-then-fells-then-kills
  (let [at (fn [x] (health/with-condition (mira (place 14)) :hypothermia x))]
    (is (= [1.0 0.95 0.9 0.78 0.1] (map #(health/capacity (at %) :consciousness) [0.03 0.04 0.2 0.35 0.62]))
        "from 0.35 on it aches as well")
    (is (< (health/capacity (at 0.35) :manipulation) 0.3) "with fingers like that nobody gets much done")))

(deftest nobody-lives-through-two-nights-in-the-open
  (let [frost (fn [w turns]
                (with-redefs [weather/degrees (fn ^double [_] -15.0)]
                  (nth (iterate simulation/tick w) (* turns (long (:rare schedule/bands))))))
        w     (assoc (place -15) :storyteller {:def :nobody})
        half  (frost w (* 0.75 day))
        dead  (frost w (* 1.3 day))]
    (is (health/downed? (mira half)))
    (is (nil? (mira dead)))
    (is (= [:colonist-froze] (remove #{:idea} (map :def (letters/letters dead)))) "and we are told of what")))
