(ns sim.damage-test
  "What things suffer, what becomes of them, and who mends them."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.damage     :as damage]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.inspect    :as inspect]
   [sim.log        :as log]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

(defn- land [& entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 20 :height 20}) :storyteller {:def :nobody})
          entities))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- the [w def-id] (first (filter #(= def-id (:def %)) (entity/all-entities w))))
(defn- harmed [w def-id n] (damage/harm w (:id (the w def-id)) n))

(deftest what-is-whole-says-nothing-of-damage
  (let [w (land (entity/make-built :wood-wall [5 5]))]
    (is (not (contains? (the w :wood-wall) :damage)))
    (is (= 40.0 (:damage (the (harmed w :wood-wall 40) :wood-wall))))
    (is (= w (-> w (harmed :wood-wall 40) (harmed :wood-wall -50))) "mended, it is as it was")
    (is (some #{"  Damaged: 21%"} (inspect/describe-tile (harmed w :wood-wall 40) [5 5])))))

(deftest what-has-had-enough-is-gone-and-it-is-told
  (let [w  (land (entity/make-built :wood-wall [5 5]))
        w' (harmed w :wood-wall (:holds-out (defs/thing :wood-wall)))]
    (is (nil? (the w' :wood-wall)))
    (is (= [[:destroyed [5 5]]] (map (juxt :type (comp :pos :thing)) (:events w'))))))

(deftest what-cannot-be-damaged
  (let [w (land (entity/make-blueprint :wood-wall [5 5]) (entity/make-built :casket [8 8])
                (assoc (entity/make-pawn "Ana" [2 2]) :carrying 99)
                (assoc (entity/make-item :wood nil 10) :id 99 :pos nil :carried-by 3))]
    (is (identical? w (reduce #(damage/harm %1 %2 1000) w (keys (:entities w))))
        "a plan, a casket, a body, and what somebody carries")
    (is (identical? w (damage/harm w 12345 10)) "nor what is no more")))

(deftest a-stack-shares-what-it-has-suffered
  (let [w (-> (land (entity/make-item :wood [5 5] 30)) (harmed :wood 60))]
    (is (= 60.0 (:damage (the (entity/place w (entity/make-item :wood nil 10) [9 9]) :wood))) "another stack is no part of it")
    (is (= 45.0 (:damage (the (entity/place w (entity/make-item :wood nil 10) [5 5]) :wood))) "whole wood on top of it")
    (let [w (entity/pick-up (entity/add-entity w (assoc (entity/make-pawn "Ana" [5 5]) :id 50)) 50 (:id (the w :wood)) 10)]
      (is (= [60.0 60.0] (map :damage (entity/items w))) "what is taken from it is as bad"))))

(deftest a-crate-that-breaks-spills-what-it-held
  (let [w (-> (land (assoc (entity/make-built :old-crate [5 5]) :holds {:goods [[:food 7]] :notes :study}))
              (harmed :old-crate 1000)
              (run 1))]
    (is (= [[:food 7 [5 5]]] (map (juxt :def :count :pos) (entity/items w))))))

(deftest builders-mend-what-is-theirs
  (let [ana   (assoc (entity/make-pawn "Ana" [5 7]) :needs {:food 1.0 :rest 1.0 :recreation 1.0})
        built #(land ana (entity/make-built % [5 5]))]
    (testing "a wall that is half gone, in half an hour, and then it is as new"
      (let [w (harmed (built :wood-wall) :wood-wall 100)]
        (is (:damage (the (run w 500) :wood-wall)))
        (is (not (:damage (the (run w 700) :wood-wall))))
        (is (seq (filter #(= :repair (:job %)) (log/of-type (run w 700) :job/complete))))))
    (testing "not what is to be taken down, nor what was here before them"
      (is (= 100.0 (:damage (the (run (harmed (built :old-wall) :old-wall 100) 200) :old-wall))))
      (let [w (harmed (built :wall) :wall 100)
            w (run (entity/update-entity w (:id (the w :wall)) assoc :deconstruct? true) 100)]
        (is (= 100.0 (:damage (the w :wall))))))))
