(ns sim.render.crowd-test
  "What is worked out once for everybody is what the plain functions say of each."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity         :as entity]
   [sim.pawngen        :as pawngen]
   [sim.render.body    :as body]
   [sim.render.crowd   :as crowd]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.simulation     :as simulation]
   [sim.world          :as world]
   [sim.worldgen       :as worldgen])
  (:import
   (sim.render.crowd Person)))

(defn- colony []
  (let [w    (worldgen/generate (world/initial-world {}) {:seed 5 :width 60 :height 60})
        w    (reduce (fn [w i] (entity/add-entity w (first (pawngen/pawn (+ 40 (long i)) [(+ 26 (long i)) 30])))) w (range 8))
        [a b c] (entity/pawns w)
        w    (entity/add-entity w (entity/make-built :bed (:pos a)))
        bed  (last (entity/buildings w))]
    (-> w
        (entity/update-entity (:id a) assoc :job {:type :sleep :phase :asleep :bed-id (:id bed)})
        (entity/update-entity (:id b) assoc :job {:type :sleep :phase :asleep})
        (entity/update-entity (:id c) assoc :job nil))))

(deftest as-the-plain-functions-have-it
  (doseq [w (take-nth 40 (take 400 (iterate simulation/tick (colony))))
          :let [people (crowd/of w)]]
    (is (= (map :id (entity/pawns w)) (map #(.-id ^Person %) (crowd/all people))))
    (doseq [e (entity/pawns w) :let [p (crowd/person people e)]]
      (is (= [(body/pose w e) (graphic/facing-for (:move e))] [(.-pose p) (.-facing p)]))
      (is (= (interp/draw-pos e 32 60) (crowd/corner p 32 60)))
      (is (= (body/rect w e 32 60) (crowd/body-rect w p 32 60))))))

(deftest a-bed-that-is-gone-is-seen
  (let [w    (colony)
        a    (first (entity/pawns w))
        pose (fn [w] (.-pose (crowd/person (crowd/of w) (entity/entity w (:id a)))))]
    (is (= :tucked-in (pose w)))
    (is (= :lying (pose (entity/remove-entity w (:bed-id (:job a))))))))

(deftest somebody-else-than-in-the-world
  (testing "a pawn that is not in that world, or not like this, is looked at anew"
    (let [w (colony) a (last (entity/pawns w))]
      (is (= 7.0 (.-x (crowd/person (crowd/of w) (assoc a :pos [7 7] :move nil)))))
      (is (= -5 (.-id (crowd/person (crowd/of w) (assoc a :id -5))))))))
