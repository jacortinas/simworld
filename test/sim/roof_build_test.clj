(ns sim.roof-build-test
  "The roofing ACTIVITY end-to-end: an idle pawn in an enclosed room deliberates a
   :build-roof job (auto-roof, a Construction WorkGiver), and the job walks the
   pawn onto a pending cell and lays :thin roof so the cell reads indoors. Headless,
   driven tick-by-tick like sim.job-test."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.regions    :as regions]
   [sim.roof       :as roof]
   [sim.roof-plan  :as roof-plan]
   [sim.rooms      :as rooms]
   [sim.think      :as think]
   [sim.tick-delta :as tick-delta]
   [sim.world      :as world]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'regions/cache nil)
    (reset! @#'rooms/cache nil)
    (reset! @#'roof-plan/enclosed-cache nil)
    (t)))

(def ^:private box-ring
  (vec (for [x (range 1 6) y (range 1 6)
             :when (or (= x 1) (= x 5) (= y 1) (= y 5))]
         [x y])))

(defn- room-world
  "A 7x7 world (all-open roof grid) walled into a 5x5 box, so (2,2)..(4,4) is an
   enclosed 3x3 room, with one pawn placed at `pawn-pos` inside it. Returns
   [world pawn-id]. needs are full so no hunger reflex fires."
  [pawn-pos]
  (let [w0 (reduce (fn [w p] (entity/add-entity w (entity/make-building p)))
                   (world/initial-world {:width 7 :height 7 :seed 1})
                   box-ring)
        p  (assoc (entity/make-pawn "roofer" pawn-pos)
                  :needs {:food 1.0 :rest 1.0 :recreation 1.0})
        w1 (entity/add-entity w0 p)]
    [w1 (dec (long (:next-entity-id w1)))]))

(defn- step [world pid]
  (tick-delta/apply-delta world (job/advance-delta world (entity/entity world pid))))

(defn- drive [world pid max-steps]
  (loop [w world n 0]
    (let [j (:job (entity/entity w pid))]
      (if (or (nil? j) (job/done? j) (>= n max-steps))
        w
        (recur (step w pid) (inc n))))))

(deftest idle-pawn-in-enclosed-room-deliberates-build-roof
  (testing "an idle, fed pawn inside a sealed room chooses to roof a pending cell"
    (let [[w pid] (room-world [3 3])
          job     (think/deliberate w (entity/entity w pid))]
      (is (= :build-roof (:type job)) "auto-roof: the only available work is roofing")
      (is (contains? (roof-plan/pending-cells w) (:cell job))
          "the chosen cell is one that wants a roof"))))

(deftest build-roof-job-roofs-the-cell-it-stands-on
  (testing "a build-roof job on the pawn's own cell lays :thin roof -> indoors"
    (let [[w0 pid] (room-world [3 3])
          w1       (entity/update-entity w0 pid assoc :job (job/build-roof [3 3]))
          wf       (drive w1 pid 200)]
      (is (= :thin (roof/roof-at (:roof-grid wf) 3 3)) "the cell is now thin-roofed")
      (is (roof/indoors? wf 3 3))
      (is (= :complete (:state (:job (entity/entity wf pid))))))))

(deftest build-roof-walks-to-a-distant-cell-then-roofs-it
  (testing "the pawn walks across the room to a pending cell before roofing it"
    (let [[w0 pid] (room-world [2 2])
          w1       (entity/update-entity w0 pid assoc :job (job/build-roof [4 4]))
          wf       (drive w1 pid 300)]
      (is (= :thin (roof/roof-at (:roof-grid wf) 4 4)))
      (is (= [4 4] (:pos (entity/entity wf pid))) "ended standing on the roofed cell")
      (is (roof/indoors? wf 4 4)))))

(deftest build-roof-aborts-if-cell-already-roofed
  (testing "a job whose target got roofed by someone else fails cleanly (frees it)"
    (let [[w0 pid] (room-world [3 3])
          w1       (-> w0
                       (roof/set-roof-in 3 3 :thin)        ; already roofed
                       (entity/update-entity pid assoc :job (job/build-roof [3 3])))
          wf       (drive w1 pid 50)]
      (is (= :failed (:state (:job (entity/entity wf pid))))))))

(deftest remove-roof-job-strips-a-thin-roof
  (testing "a remove-roof job opens a thin-roofed cell back to sky"
    (let [[w0 pid] (room-world [3 3])
          w1       (-> w0
                       (roof/set-roof-in 3 3 :thin)
                       (entity/update-entity pid assoc :job (job/remove-roof [3 3])))
          wf       (drive w1 pid 200)]
      (is (nil? (roof/roof-at (:roof-grid wf) 3 3)) "roof removed")
      (is (roof/outdoors? wf 3 3))
      (is (= :complete (:state (:job (entity/entity wf pid))))))))

(deftest idle-pawn-tears-down-a-no-roof-thin-roof
  (testing "with the room fully roofed and [3 3] marked no-roof, the pawn unroofs it"
    (let [[w0 pid] (room-world [3 3])
          ;; roof the whole interior so nothing is pending, then forbid roof at [3 3]
          w1       (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w0
                           (for [x (range 2 5) y (range 2 5)] [x y]))
          w2       (assoc w1 :no-roof-cells #{[3 3]})
          job      (think/deliberate w2 (entity/entity w2 pid))]
      (is (= :remove-roof (:type job)) "build is exhausted, so the unroof giver fires")
      (is (= [3 3] (:cell job))))))
