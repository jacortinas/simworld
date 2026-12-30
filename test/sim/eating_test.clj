(ns sim.eating-test
  "A meal from the stack to the mouth. Which food somebody goes for is in sim.think-test."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.eating   :as eating]
   [sim.entity   :as entity]
   [sim.job      :as job]
   [sim.log      :as log]
   [sim.tick-delta :as td]
   [sim.world    :as world]))

(defn- step
  "One tick of the job of `pawn`."
  [world pawn]
  (td/apply-delta world (job/advance-delta world pawn)))

(defn- drive
  "`world` once the job of `pid` is over, or after so many ticks."
  [world pid at-most]
  (loop [w world, n 0]
    (if (or (job/done? (:job (entity/entity w pid))) (>= n (long at-most)))
      w
      (recur (step w (entity/entity w pid)) (inc n)))))

(defn- setup-food
  "[world pawn-id food-id]: somebody hungry at `pawn-pos` and a meal at `food-pos`."
  [pawn-pos food-pos]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (assoc (entity/make-pawn "eater" pawn-pos) :needs {:food 0.1}))
        [w2 food] (entity/spawn w1 (entity/make-item :food food-pos))]
    [w2 (:id pawn) (:id food)]))

(deftest eat-happy-path
  (let [[w0 pid fid] (setup-food [0 0] [3 0])
        w1   (entity/update-entity w0 pid assoc :job (eating/eat fid))
        wf   (drive w1 pid 400)
        pawn (entity/entity wf pid)]
    (is (job/complete? (:job pawn))          "eat job completes")
    (is (= 1.0 (get-in pawn [:needs :food])) "food need refilled to full")
    (is (nil? (entity/entity wf fid))        "the food item is consumed (removed)")
    (is (seq (log/of-type wf :job/eat))      "eating was logged")))

(deftest eat-consume-phase
  (testing "food in hand, :consume uses it up over the length of a meal"
    (let [[w0 pid fid] (setup-food [3 0] [3 0])
          w1   (-> (entity/pick-up w0 pid fid 1)
                   (entity/update-entity pid assoc :job (assoc (eating/eat fid) :phase :consume)))
          bite #(step % (entity/entity % pid))
          w2   (nth (iterate bite w1) 249)
          _    (is (= 0.1 (get-in (entity/entity w2 pid) [:needs :food])) "not until it is finished")
          w2   (bite w2)
          pawn (entity/entity w2 pid)]
      (is (job/complete? (:job pawn))          "job completes on consume")
      (is (= 1.0 (get-in pawn [:needs :food])) "need refilled")
      (is (nil? (entity/entity w2 fid))        "food removed from the world")
      (is (= [:ate-without-table] (map :def (:thoughts pawn)))))))

(deftest eat-fails-when-food-disappears
  (testing "food removed mid-eat fails the job rather than NPEing"
    (let [[w0 pid fid] (setup-food [0 0] [3 0])
          w1   (entity/update-entity w0 pid assoc :job (eating/eat fid))
          w2   (entity/remove-entity w1 fid)
          w3   (step w2 (entity/entity w2 pid))]
      (is (job/failed? (:job (entity/entity w3 pid))))
      (is (seq (log/of-type w3 :job/failed)) "failure was logged"))))
