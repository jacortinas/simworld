(ns sim.light-test
  "How light it is, where, and what that does to somebody."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity     :as entity]
   [sim.light      :as light]
   [sim.roof       :as roof]
   [sim.simulation]
   [sim.stats      :as stats]
   [sim.world      :as world]))

(def ^:private midnight 22500)
(def ^:private noon 7500)

(defn- land [clock & entities]
  (reduce entity/add-entity (assoc (world/initial-world {:width 30 :height 30}) :clock clock) entities))

(deftest the-sky-lights-what-has-no-roof
  (is (= 1.0 (light/glow-at (land noon) [5 5])))
  (is (= 0.0 (light/glow-at (land midnight) [5 5])))
  (is (= 0.0 (light/glow-at (update (land noon) :roof-grid roof/set-roof 5 5 :thin) [5 5]))))

(deftest a-fire-lights-what-it-can-see
  (let [wall (for [y (range 0 30)] (entity/make-building [12 y]))
        w    (apply land midnight (entity/make-built :campfire [10 10]) wall)]
    (is (= 0.5 (light/glow-at w [11 10])) "a lamp gives half of daylight at most")
    (is (< (light/glow-at w [3 10]) (light/glow-at w [6 10])) "less further off")
    (is (pos? (light/glow-at w [12 10])) "the face of the wall")
    (is (zero? (light/glow-at w [14 10])) "nothing behind it")
    (is (= "Lit (50%)" (light/describe w [11 10])))
    (is (= "Dark (0%)" (light/describe w [14 10])))
    (testing "and is counted anew when the wall is gone"
      (let [open (reduce #(entity/remove-entity %1 %2) w (map :id (filter #(= [12 10] (:pos %)) (entity/buildings w))))]
        (is (pos? (light/glow-at open [14 10])))))
    (testing "a plan of a fire gives none"
      (is (zero? (light/glow-at (land midnight (entity/make-blueprint :campfire [10 10])) [11 10]))))))

(deftest nothing-gets-through-where-two-walls-touch
  (let [w (land midnight (entity/make-building [5 6]) (entity/make-building [6 5]))]
    (is (not (light/sees? w [5 5] [6 6])))
    (is (light/sees? w [4 4] [4 9]))
    (testing "seeing goes both ways"
      (doseq [a [[2 2] [9 4] [5 5]] b [[7 8] [6 6] [3 9]]]
        (is (= (light/sees? w a b) (light/sees? w b a)) [a b])))))

(deftest the-dark-slows-people-down
  (let [pawn  (entity/make-pawn "Ana" [5 5])
        speed (fn [w] (/ (double (stats/stat-now w pawn :move-speed)) (double (stats/stat pawn :move-speed))))]
    (is (= 1.0 (speed (land noon))))
    (is (< (Math/abs (- 0.8 (speed (land midnight)))) 1e-9))
    (is (= 1.0 (speed (land midnight (entity/make-built :campfire [6 5])))))
    (is (= (stats/stat pawn :move-speed) (stats/stat-now nil pawn :move-speed)) "nowhere in particular")))
