(ns sim.roof-build-test
  "The roofing ACTIVITY end-to-end: an idle pawn in an enclosed room deliberates a
   :build-roof job (auto-roof, a Construction WorkGiver), and the job walks the
   pawn there and lays :thin roof over the 3x3 around the cell. Headless,
   driven tick-by-tick like sim.job-test."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.roof-support :as roof-support]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.log        :as log]
   [sim.regions    :as regions]
   [sim.roof       :as roof]
   [sim.roof-plan  :as roof-plan]
   [sim.rooms      :as rooms]
   [sim.simulation :as simulation]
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

(defn- roof-at [w cell] (apply roof/roof-at (:roof-grid w) cell))

(deftest build-roof-roofs-three-by-three
  (let [[w0 pid] (room-world [3 3])
        w1       (entity/update-entity w0 pid assoc :job (job/build-roof [2 2] [3 3]))
        wf       (drive w1 pid 200)
        block    (set (for [x (range 1 4) y (range 1 4)] [x y]))]
    (is (= block (set (for [x (range 7) y (range 7) :when (roof-at wf [x y])] [x y])))
        "over the walls too, but nothing outside")
    (is (= :complete (:state (:job (entity/entity wf pid)))))
    (is (= [3 3] (:pos (entity/entity wf pid))) "from beside it")
    (is (= (:skills (entity/entity w0 pid)) (:skills (entity/entity wf pid))) "it teaches nothing")))

(deftest one-piece-of-roof-takes-19-ticks
  (let [[w0 pid] (room-world [2 2])
        ticks    (fn [level]
                   (loop [w (entity/update-entity w0 pid assoc
                                                  :job (job/build-roof [2 2] [2 2])
                                                  :skills {:construction {:level level :xp 0.0}})
                          n 0]
                     (if (job/done? (:job (entity/entity w pid))) n (recur (step w pid) (inc n)))))]
    (is (> (ticks 0) (ticks 8) (ticks 20)) "sooner for a good builder")
    (is (<= 17 (ticks 10) 22))))

(deftest build-roof-walks-to-a-distant-cell-then-roofs-it
  (testing "the pawn walks across the room to a pending cell before roofing it"
    (let [[w0 pid] (room-world [2 2])
          w1       (entity/update-entity w0 pid assoc :job (job/build-roof [4 4] [4 4]))
          wf       (drive w1 pid 300)]
      (is (= :thin (roof-at wf [4 4])))
      (is (= [4 4] (:pos (entity/entity wf pid))) "ended standing below it"))))

(deftest a-tree-in-the-way-is-felled-first
  (let [[w0 pid] (room-world [3 3])
        w0       (assoc w0 :storyteller {:def :none})
        tree     (entity/make-tree [2 2])
        w1       (entity/add-entity w0 tree)
        id       (:id (first (entity/trees w1)))
        only     (assoc w1 :no-roof-cells (disj (set (for [x (range 7) y (range 7)] [x y])) [2 2]))
        job      (think/deliberate only (entity/entity only pid))]
    (is (= [:chop id] ((juxt :type :tree-id) job)) "nobody marked it, it has to go")
    (let [wf (nth (iterate simulation/tick w1) 6000)]
      (is (empty? (entity/trees wf)))
      (is (empty? (roof-plan/pending-cells wf)) "and the house gets its whole roof")
      (is (every? #(<= (:cells %) 9) (log/of-type wf :job/roofed)))
      (is (rooms/indoors? wf 2 2)))))

(deftest build-roof-aborts-if-cell-already-roofed
  (testing "a job whose target got roofed by someone else fails cleanly (frees it)"
    (let [[w0 pid] (room-world [3 3])
          w1       (-> w0
                       (roof/set-roof-in 3 3 :thin)        ; already roofed
                       (entity/update-entity pid assoc :job (job/build-roof [3 3] [3 3])))
          wf       (drive w1 pid 50)]
      (is (= :failed (:state (:job (entity/entity wf pid))))))))

(deftest remove-roof-job-strips-a-thin-roof
  (testing "a remove-roof job opens a thin-roofed cell back to sky"
    (let [[w0 pid] (room-world [3 3])
          w1       (-> w0
                       (roof/set-roof-in 3 3 :thin)
                       (entity/update-entity pid assoc :job (job/remove-roof [3 3] [3 3])))
          wf       (drive w1 pid 200)]
      (is (nil? (roof/roof-at (:roof-grid wf) 3 3)) "roof removed")
      (is (= :complete (:state (:job (entity/entity wf pid))))))))

(deftest what-comes-loose-when-a-roof-is-taken-down-hurts-nobody
  (let [[w0 pid] (room-world [3 3])
        roofed   (fn [cells roof] (reduce (fn [w [x y]] (roof/set-roof-in w x y roof)) w0 cells))
        off      (fn [w] (drive (entity/update-entity w pid assoc :job (job/remove-roof [2 3] [2 3])) pid 200))
        strip    [[1 3] [2 3] [3 3]]                             ; [3 3], the middle, has only [2 3]
        at       (fn [w x] (roof/roof-at (:roof-grid w) x 3))]
    (testing "a thin piece comes away with it"
      (let [w (off (roofed strip :thin))]
        (is (= [:thin nil nil] (map #(at w %) [1 2 3])))
        (is (empty? (roof-support/unsupported-roof-cells w)) "so there is nothing left to fall")
        (is (nil? (:health (entity/entity w pid))))))
    (testing "an overhead mountain does not"
      (let [w (off (roof/set-roof-in (roofed strip :thin) 3 3 :thick))]
        (is (= [:thin nil :thick] (map #(at w %) [1 2 3])))
        (is (= #{[3 3]} (roof-support/unsupported-roof-cells w)))))))

(deftest idle-pawn-tears-down-a-no-roof-thin-roof
  (testing "with the room fully roofed and [3 3] marked no-roof, the pawn unroofs it"
    (let [[w0 pid] (room-world [3 3])
          ;; roof the whole house so nothing is pending, then forbid roof at [3 3]
          w1       (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w0
                           (for [x (range 1 6) y (range 1 6)] [x y]))
          w2       (assoc w1 :no-roof-cells #{[3 3]})
          job      (think/deliberate w2 (entity/entity w2 pid))]
      (is (= :remove-roof (:type job)) "build is exhausted, so the unroof giver fires")
      (is (= [3 3] (:cell job))))))
