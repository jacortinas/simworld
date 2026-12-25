(ns sim.gloom-test
  "How dark it is inside a mountain, and what is known of what lies there."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.entity     :as entity]
   [sim.gloom      :as gloom]
   [sim.roof       :as roof]
   [sim.simulation]
   [sim.tile       :as tile]
   [sim.world      :as world]))

(defn- hill
  "A map of rock from column 10 on, under a mountain, with a tunnel along row 10 up to column 20.
   The colony is on the left."
  [& entities]
  (let [w    (world/initial-world {:width 24 :height 20})
        cave (fn [w x] (update w :grid tile/set-tile x 10 :rough-stone))
        rock (reduce (fn [w [x y]] (-> w (update :grid tile/set-tile x y :stone) (update :roof-grid roof/set-roof x y :thick)))
                     w (for [x (range 10 24) y (range 20)] [x y]))]
    (reduce entity/add-entity (reduce cave rock (range 10 21)) entities)))

(deftest daylight-reaches-a-few-steps-in
  (let [w (hill)]
    (is (= [0 1 2 3 4 4] (map #(gloom/level w % 10) [9 10 11 12 13 20])))
    (is (= [4 4] [(gloom/level w 16 9) (gloom/level w 21 10)]) "the walls of the tunnel are as dark as it is")
    (is (= 0 (gloom/level w 10 5)) "and the face of the mountain is not"))
  (testing "a house is no cave"
    (let [room (reduce #(update %1 :roof-grid roof/set-roof (first %2) (second %2) :thin)
                       (world/initial-world {:width 24 :height 20}) (for [x (range 3 9) y (range 3 9)] [x y]))]
      (is (= 0 (gloom/level room 6 6))))))

(deftest what-was-lit-is-remembered
  (let [w     (hill (entity/make-built :campfire [14 10]) (entity/make-item :wood [15 10]) (entity/make-item :wood [20 10]))
        after (gloom/look-about w nil)
        fire  (first (entity/buildings after))
        out   (entity/remove-entity after (:id fire))]
    (is (gloom/hidden? w [15 10]))
    (is (not (gloom/hidden? w [11 10])) "where the daylight reaches there is nothing to find out")
    (is (not (gloom/hidden? after [15 10])))
    (is (gloom/hidden? after [21 10]) "a light shows no more than two thirds of what it reaches")
    (testing "also when the fire is out: goods stay known, strangers do not"
      (is (not (gloom/hidden? out [15 10])))
      (let [stranger (assoc (entity/make-pawn "Mo" [15 10]) :faction :someone)]
        (is (gloom/out-of-sight? out stranger))
        (is (not (gloom/out-of-sight? after stranger)))
        (is (not (gloom/out-of-sight? out (dissoc stranger :faction))) "one's own are never lost")))))
