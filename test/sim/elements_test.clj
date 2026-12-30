(ns sim.elements-test
  "Warmth, wet and flame meet each other and the things on the map. What gives them here is made
   up: a spell, a bomb, a leaking pipe and rain, each of them one entry or one def, of which
   nothing in the game has ever heard."
  (:require
   [clojure.test        :refer [deftest is testing use-fixtures]]
   [sim.burning-ground  :refer [after cells light mean plot room stack with-steady-weather]]
   [sim.defs            :as defs]
   [sim.elements        :as elements]
   [sim.entity          :as entity]
   [sim.heat            :as heat]
   [sim.plug            :as plug]
   [sim.save            :as save]
   [sim.tick-delta      :as td]
   [fire.wet             :as wet]))

(def ^:private pretend
  {:fireball   {:radius 1.5 :elements {:warmth 300 :flame 0.6}}
   :frost-bomb {:radius 2.5 :elements {:warmth -500 :wet 300}}})

(defn- cast-at [world spell cell]
  (let [{:keys [radius elements]} (pretend spell)]
    (elements/pour world (elements/round world cell radius) elements)))

(def ^:private coolant-pipe
  {:kind :building :label "Coolant pipe" :ticker-type :never :size [1 1]
   :heat {:degrees -40 :until -150}})

(use-fixtures :once
  with-steady-weather
  (fn [run]
    (let [content (defs/content)]
      (defs/load-sources! (update-vals (assoc-in content [:thing :pretend/pipe] coolant-pipe) vector))
      (plug/add! :wet {:id :pretend/rain
                       :gives (fn [w] (when-let [units (:pretend/rain w)] [{:at :sky :units units}]))})
      (try (run)
           (finally (plug/remove! :wet :pretend/rain)
                    (defs/load!))))))

(defn- fires [w] (count (:fires w)))

(defn- burning-store
  "A stone room with three stacks that have burnt for an hour and a half, and one that does not."
  []
  (-> (plot 25 :gravel 14)
      (room [9 9] 7 :wall)
      (stack :wood [9 9] [10 9] [9 10] [15 15])
      (light 0.1 [9 9] [10 9] [9 10])
      (after 1.5)))

(deftest a-spell-nobody-has-heard-of-burns
  (let [w (-> (plot 25 :gravel 14) (stack :wood [12 12] [13 12]) (stack :stone [11 12]) (cast-at :fireball [12 12]))]
    (is (= {[12 12] 0.6 [13 12] 0.6} (:fires w)) "in that very moment, and only what burns")
    (is (= 314.0 (heat/degrees w [12 11])))
    (is (= 14.0 (heat/degrees w [20 20])))
    (is (> (heat/degrees (after w 1) [12 12]) 50) "and it burns on by itself")))

(deftest a-frost-bomb
  (testing "in the open it puts a fire out at once, and what it wetted does not catch again"
    (let [lit (-> (plot 25 :gravel 14) (stack :wood [12 12]) (light 1.0 [12 12]))
          w   (cast-at lit :frost-bomb [12 12])]
      (is (zero? (fires w)))
      (is (= -273.0 (heat/degrees w [12 12])) "nothing gets colder than that")
      (is (= 0.3 (wet/share w [12 12])))))
  (testing "in a room that burns it holds the fires down, and no longer than that"
    (let [hot  (burning-store)
          bomb (update-in pretend [:frost-bomb :elements] dissoc :wet)
          now  (with-redefs [pretend bomb] (cast-at hot :frost-bomb [9 9]))]
      (is (= 3 (fires hot)))
      (is (every? (fn [[cell size]] (< (get (:fires now) cell 0.0) size)) (:fires hot)) "smaller in that very moment")
      (is (< (mean now (cells [9 9] 7)) (- (mean hot (cells [9 9] 7)) 80)))
      (is (< (Math/abs (- (mean (after now 1) (cells [9 9] 7)) (mean (after hot 1) (cells [9 9] 7)))) 120)
          "an hour later it is nearly as hot as without it")))
  (testing "the op does the same as the call"
    (let [w  (-> (plot 25 :gravel 14) (stack :wood [12 12]) (light 1.0 [12 12]))
          at (elements/round w [12 12] 2.5)
          by (:elements (pretend :frost-bomb))]
      (is (= (elements/pour w at by)
             (td/apply-op w (td/pour-op at by)))))))

(deftest a-leaking-pipe-puts-a-burning-room-out
  (let [hot  (burning-store)
        pipe (reduce #(entity/add-entity %1 (entity/make-built :pretend/pipe %2)) hot [[8 9] [8 10] [9 8] [11 10] [10 11]])
        w    (after pipe 1)]
    (is (= 3 (fires (after hot 1))))
    (is (< (mean w (cells [9 9] 7)) (- (mean (after hot 1) (cells [9 9] 7)) 150)))
    (testing "and never makes it colder than it says, but for a last step of those side by side"
      (is (every? #(<= -200 (heat/degrees (after pipe 12) %) 30) (cells [9 9] 7))))))

(deftest rain-puts-out-a-wildfire
  (let [w     (first (filter #(< 10 (fires %)) (map #(-> (plot 61 :grass 14 %) (light 1.0 [30 30] [31 30] [30 31]) (after 2)) (range 1 20))))
        under (fn [units hours] (fires (after (assoc w :pretend/rain units) hours)))]
    (is (< (fires w) (under nil 1.5)))
    (is (zero? (under 50 2.5)))
    (is (zero? (under 100 1.5)))
    (testing "but not a fire under a roof"
      (let [in (assoc (burning-store) :pretend/rain 100)]
        (is (= 3 (fires (after in 1))))))))

(deftest what-is-wet-dries
  (let [w (elements/pour (plot 15 :gravel 14) [[5 5]] {:wet 2000})]
    (is (= 1.0 (wet/share w [5 5])) "no more than soaked")
    (is (zero? (wet/share w [6 5])))
    (is (< 0.2 (wet/share (after w 12) [5 5]) 0.6))
    (is (nil? (:wet (after w 24))) "and then there is nothing to keep")
    (is (< 0.85 (wet/share (after (elements/pour (plot 15 :gravel 1) [[5 5]] {:wet 1000}) 12) [5 5]) 0.99) "slowly when it is cold")
    (is (= 1.0 (wet/share (after (elements/pour (plot 15 :gravel -10) [[5 5]] {:wet 1000}) 12) [5 5])))
    (is (= 1.0 (wet/share (plot 15 :water 14) [5 5])))
    (testing "and is saved"
      (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-wet-test")]
        (save/save! (light w 0.5 [3 3]) "wet")
        (is (= (:wet w) (:wet (save/load! "wet"))))
        (is (= {[3 3] 0.5} (:fires (save/load! "wet"))))))))
