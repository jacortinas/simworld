(ns sim.render.crowd-test
  "What is worked out once for everybody is what the plain functions say of each."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.entity         :as entity]
   [sim.pawngen        :as pawngen]
   [sim.render.body    :as body]
   [sim.render.crowd   :as crowd]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.roof           :as roof]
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
          :let [people (crowd/all (crowd/of w))]]
    (is (= (map :id (entity/pawns w)) (map #(.-id ^Person %) people)))
    (doseq [^Person p people :let [e (.-e p)]]
      (is (= [(body/pose w e) (graphic/facing-for (:move e))] [(.-pose p) (.-facing p)]))
      (is (= (interp/draw-pos e 32 60) (crowd/corner p 32 60)))
      (is (= (body/rect w e 32 60) (crowd/body-rect w p 32 60))))))

(deftest nothing-is-drawn-on-somebody-who-is-not-to-be-seen
  (let [w     (reduce (fn [w [x y]] (roof/set-roof-in w x y :thick)) (world/initial-world {:width 20 :height 9})
                      (for [x (range 6 20) y (range 9)] [x y]))
        torch {:lit? true :held? true}
        w     (reduce entity/add-entity w [(assoc (entity/make-pawn "Ana" [15 4]) :torch torch)
                                           (assoc (entity/make-pawn "Mo" [16 4]) :faction :someone :torch torch)])
        shown (fn [w] (map (fn [^Person p] (:name (.-e p))) (crowd/shown w :torch)))]
    (is (= ["Ana"] (shown w)) "a stranger in a cave that nobody knows")
    (is (= ["Ana" "Mo"] (shown (assoc-in w [:gloom :seen] (set (range (* 20 9)))))))))

(deftest a-bed-that-is-gone-is-seen
  (let [w    (colony)
        a    (first (entity/pawns w))
        pose (fn [w] (.-pose ^Person (first (crowd/all (crowd/of w)))))]
    (is (= :tucked-in (pose w)))
    (is (= :lying (pose (entity/remove-entity w (:bed-id (:job a))))))))
