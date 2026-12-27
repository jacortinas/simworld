(ns sim.heat-test
  "How warm it is, cell by cell: that a room settles where RimWorld's would, and how warmth gets
   about."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.field       :as field]
   [sim.heat        :as heat]
   [sim.roof        :as roof]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.tile        :as tile]
   [sim.weather     :as weather]
   [sim.world       :as world]))

(def ^:private hour 125)       ; steps

(defn- meadow
  "Open grass, all of it as warm as it is outside, which is `outside` for as long as `settled` runs."
  [outside]
  (assoc (world/initial-world {:width 40 :height 30})
         :heat (field/field 40 30 (int-array (* 40 30) (int (* 1000 outside))))))

(defn- house
  "`w` with a house of `iw` by `ih` cells inside, the first of them at [x y], roofed whole. The
   middle of its lower wall is (make-way-in cell), a door if not given."
  [w [x y] [iw ih] & [make-way-in]]
  (let [door [(+ x (quot iw 2)) (+ y ih)]
        all  (for [cy (range (dec y) (+ y ih 1)) cx (range (dec x) (+ x iw 1))] [cx cy])]
    (as-> w w
      (reduce (fn [w [cx cy]] (roof/set-roof-in w cx cy :thin)) w all)
      (reduce (fn [w [cx cy :as cell]]
                (cond (= door cell)                                          (entity/add-entity w ((or make-way-in entity/make-door) cell))
                      (or (< cx x) (< cy y) (= cx (+ x iw)) (= cy (+ y ih))) (entity/add-entity w (entity/make-building cell))
                      :else                                                  w))
              w all))))

(defn- fire [w cell] (entity/add-entity w (entity/make-built :campfire cell)))

(defn- steps
  "`w` after `n` steps of nothing but warmth, while it stays as it is `outside`."
  [w outside n]
  (with-redefs [weather/degrees (fn ^double [_] (double outside))]
    (nth (iterate #(assoc % :heat (heat/step %)) w) n)))

(defn- mean [w [x y] [iw ih]]
  (/ (reduce + (for [cy (range y (+ y ih)) cx (range x (+ x iw))] (heat/degrees w [cx cy]))) (* iw ih)))

(defn- rimworld
  "Where a room with one campfire and no door settles there: what the fire gives in a tick, over
   what goes through the walls and the roof for each degree of difference."
  [[iw ih] outside]
  (min 28.0 (+ outside (/ 0.35 (+ (* 2 (+ iw ih) 0.00017) (* iw ih 5e-5))))))

(deftest a-room-with-a-fire-settles-where-rimworlds-does
  (doseq [size [[7 7] [9 9] [12 12] [14 8]], outside [0 -10 -19]]
    (let [middle [(+ 5 (quot (first size) 2)) (+ 5 (quot (second size) 2))]
          w      (-> (meadow outside) (house [5 5] size entity/make-building) (fire middle) (steps outside (* 36 hour)))
          here   (mean w [5 5] size)
          there  (rimworld size outside)]
      ;; Near 28 a fire holds back: there by the room, here by the cells round it, which are the
      ;; warmest, so a room stays some degrees cooler.
      (if (< (heat/degrees w (update middle 0 inc)) 26)
        (is (< (abs (- here there)) 1.5) (str size " at " outside ": " here ", there " there))
        (is (< (- there 6) here there) (str size " at " outside ": " here ", there " there))))))

(deftest warmth-in-and-round-a-house
  (let [cold  (-> (meadow -10) (house [5 5] [7 7]) (fire [8 8]))
        warm  (steps cold -10 (* 12 hour))
        in    #(mean % [5 5] [7 7])
        door  (:id (first (filter :portal? (entity/buildings warm))))]
    (testing "a hut is warm in some hours"
      (is (< 8 (in (steps cold -10 (* 2 hour))) 18))
      (is (< 20 (in warm) 28)))
    (testing "warmest by the fire, coolest in the corner, and cold beyond the door"
      (is (< -10.1 (heat/degrees warm [8 13]) 0 (heat/degrees warm [5 5]) (heat/degrees warm [7 8]) 40)))
    (testing "a door left open is felt, most of all by it"
      (let [open (steps (entity/update-entity warm door assoc :open 19) -10 hour)]
        (is (< 0.2 (- (in warm) (in open)) 6))
        (is (< 4 (- (heat/degrees warm [8 11]) (heat/degrees open [8 11]))))))
    (testing "and with the fire out it is gone in a few hours"
      (let [out (fn [n] (in (steps (entity/update-entity warm (:id (first (filter #(= :campfire (:def %)) (entity/buildings warm))))
                                                         assoc :out? true)
                                   -10 n)))]
        (is (< 0 (out (* 2 hour)) (out hour) (in warm)))
        (is (< (out (* 8 hour)) 0))))))

(deftest a-fire-in-the-open-warms-who-sits-by-it
  (let [w (steps (fire (meadow -10) [20 15]) -10 (* 6 hour))
        at #(- (heat/degrees w [(+ 20 %) 15]) -10)]
    (is (< 8 (at 1)))
    (is (< 3 (at 3) (at 2) (at 1)))
    (is (< (at 9) 1))))

(deftest people-warm-a-small-hut-a-little
  (let [w0 (house (meadow -10) [5 5] [5 5])
        w  (reduce #(entity/add-entity %1 (entity/make-pawn "Ana" %2)) w0 [[5 5] [7 6] [9 9]])]
    (is (< 3 (- (mean (steps w -10 (* 24 hour)) [5 5] [5 5]) (mean (steps w0 -10 (* 24 hour)) [5 5] [5 5])) 8))))

(deftest a-mountain-keeps-what-it-has
  (let [w0 (as-> (world/initial-world {:width 40 :height 30}) w
             (assoc w :grid (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) (:grid w)
                                    (for [x (range 5 35) y (range 5 25)] [x y])))
             (assoc w :grid (reduce (fn [g [x y]] (tile/set-tile g x y :rough-stone)) (:grid w)
                                    (for [x (range 18 23) y (range 13 18)] [x y])))
             (reduce (fn [w [x y]] (roof/set-roof-in w x y :thick)) w (for [x (range 5 35) y (range 5 25)] [x y])))]
    (is (= 15.0 (heat/degrees w0 [20 15])) "before the first step")
    (is (< 10 (heat/degrees (steps w0 -19 (* 72 hour)) [20 15])) "three days of hard frost are hardly felt")
    (is (< 20 (mean (steps (fire w0 [20 15]) -19 (* 24 hour)) [18 13] [5 5])) "and it is easily heated")))

(deftest nothing-is-lost-but-through-the-roof
  (let [n      (* 40 30)
        start  (field/field 40 30 (int-array (map #(- (mod (* 7919 (long %)) 40000) 20000) (range n))))
        closed {:side (int-array (map #(nth [800 218 28 6] (mod % 4)) (range n))) :up (int-array n)}
        after  (field/flow start closed 0)]
    (is (= (reduce + (field/cells start)) (reduce + after)))
    (is (not= (seq (field/cells start)) (seq after)))))

(deftest the-field-is-plain-state
  (let [w (fn [] (nth (iterate simulation/tick (-> (world/initial-world {:width 40 :height 30}) (house [5 5] [5 5]) (fire [7 7])
                                                   (entity/add-entity (entity/make-pawn "Ana" [20 20]))))
                      500))
        a (w)
        b (w)]
    (is (= (:heat a) (:heat b)) "the same seed, the same warmth")
    (is (not (identical? (:cells (:heat a)) (:cells (:heat b)))))
    (testing "a step leaves the world before it alone"
      (let [before (vec (field/cells (:heat a)))]
        (heat/step a)
        (is (= before (vec (field/cells (:heat a)))))))
    (testing "saved and loaded it goes on as it would have"
      (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-heat-test")]
        (save/save! a "warm")
        (let [c (save/load! "warm")]
          (is (= (:heat a) (:heat c)))
          (is (= (:heat (nth (iterate simulation/tick a) 100)) (:heat (nth (iterate simulation/tick c) 100)))))))))

(deftest a-field-for-another-map-is-begun-anew
  (let [w (assoc (meadow -10) :grid (tile/make-grid 10 8 :grass) :roof-grid (roof/make-roof-grid 10 8))]
    (is (< (abs (- (weather/degrees w) (heat/degrees w [3 3]))) 0.001))
    (is (< (abs (- (weather/degrees w) (heat/degrees (assoc w :heat (heat/step w)) [3 3]))) 0.01))))

(deftest shares-settle
  (let [{:keys [air sky roof mountain]} (defs/entry :heat :shares)]
    (is (<= (+ (* 4 air) (max sky roof mountain)) field/of-all))))
