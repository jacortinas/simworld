(ns sim.job-test
  "Tests for the job FSMs in sim.job — especially the 4-phase haul job, the
   most intricate pure logic in the sim. All headless: jobs are pure
   (world,pawn)->world, so we can drive them tick-by-tick and assert on the
   resulting world without any rendering."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.world  :as world]
   [sim.entity :as entity]
   [sim.tile     :as tile]
   [sim.log      :as log]
   [sim.movement :as movement]
   [sim.pathgrid :as pathgrid]
   [sim.tick-delta :as tick-delta]
   [sim.job      :as job]))

(defn- step
  "Drive one job-execution tick for `pawn`: propose its delta (job/advance-delta)
   and apply it (tick-delta/apply-delta). The test-side mirror of one pawn's slot
   in advance-jobs-system's reconcile, so the existing assertions double as the
   sequential-equivalence gate for the delta reshape."
  [world pawn]
  (tick-delta/apply-delta world (job/advance-delta world pawn)))

(defn- setup
  "Build a 12x12 all-grass world with a hauler pawn and one :wood item.
   Returns [world pawn-id item-id]."
  [pawn-pos item-pos]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "hauler" pawn-pos))
        [w2 item] (entity/spawn w1 (entity/make-item :wood item-pos))]
    [w2 (:id pawn) (:id item)]))

(defn- drive
  "Step the pawn's job (via `step`: advance-delta + apply-delta) until done? (or
   max-steps hit). Re-fetches the pawn each step: the pawn's job/pos mutate between
   calls, mirroring how advance-jobs-system's reconcile drives a job."
  [world pid max-steps]
  (loop [w world n 0]
    (let [j (:job (entity/entity w pid))]
      (if (or (nil? j) (job/done? j) (>= n max-steps))
        w
        (recur (step w (entity/entity w pid)) (inc n))))))

(defn- drive-n
  "Step the pawn's job exactly `n` times, re-fetching the pawn each step."
  [world pid n]
  (reduce (fn [w _] (step w (entity/entity w pid))) world (range n)))

(defn- wood-count
  "Total WOOD UNITS on the ground (summing stack :count), not the entity count."
  [w]
  (reduce + 0 (map #(long (:count % 1))
                   (filter #(= :wood (:material %)) (entity/items w)))))

;; ---------------------------------------------------------------------------
;; Haul — full lifecycle
;; ---------------------------------------------------------------------------

(deftest haul-happy-path
  (let [[w0 pid iid] (setup [0 0] [3 0])
        dest         [6 0]
        w1           (entity/update-entity w0 pid assoc :job (job/haul iid dest))
        wf           (drive w1 pid 200)
        pawn         (entity/entity wf pid)
        item         (entity/entity wf iid)]
    (is (job/complete? (:job pawn)) "haul job reaches :complete")
    (is (nil? (:carrying pawn))     "pawn is no longer carrying")
    (is (= dest (:pos pawn))        "pawn ends at the destination")
    (is (= dest (:pos item))        "item left on the ground at destination")
    (is (nil? (:carried-by item))   "item is no longer carried")
    (is (seq (log/of-type wf :job/pickup)) "pickup was logged")
    (is (seq (log/of-type wf :job/drop))   "drop was logged")
    (is (seq (log/of-type wf :job/complete)) "completion was logged")))

;; ---------------------------------------------------------------------------
;; Haul — individual phases
;; ---------------------------------------------------------------------------

(deftest haul-pickup-phase
  (testing "picking up binds item<->pawn and clears the item's ground pos"
    (let [[w0 pid iid] (setup [3 0] [3 0])   ; pawn standing on the item
          w1   (entity/update-entity w0 pid assoc :job
                                     (assoc (job/haul iid [6 0]) :phase :pickup))
          w2   (step w1 (entity/entity w1 pid))
          pawn (entity/entity w2 pid)
          item (entity/entity w2 iid)]
      (is (= iid (:carrying pawn))   "pawn now carries the item")
      (is (= pid (:carried-by item)) "item knows its carrier")
      (is (nil? (:pos item))         "carried item has no ground position")
      (is (= :go-to-dest (get-in pawn [:job :phase])) "advances to :go-to-dest"))))

(deftest haul-drop-phase
  (testing "dropping places the item at the pawn's tile and completes"
    (let [[w0 pid iid] (setup [6 0] [3 0])
          w1   (-> w0
                   (entity/update-entity pid assoc
                                         :carrying iid
                                         :job (assoc (job/haul iid [6 0]) :phase :drop))
                   (entity/update-entity iid assoc :carried-by pid :pos nil))
          w2   (step w1 (entity/entity w1 pid))
          pawn (entity/entity w2 pid)
          item (entity/entity w2 iid)]
      (is (job/complete? (:job pawn))  "job completes on drop")
      (is (nil? (:carrying pawn))      "pawn stops carrying")
      (is (= [6 0] (:pos item))        "item dropped at the pawn's tile")
      (is (nil? (:carried-by item))    "item is free again"))))

(deftest haul-takes-what-the-cell-has-room-for
  (let [[w0 pid iid] (setup [0 0] [3 0])
        [w1 there]   (entity/spawn (entity/update-entity w0 iid assoc :count 40)
                                   (entity/make-item :wood [6 0] 60))
        haul-to      (fn [w dest]
                       (drive (entity/update-entity w pid assoc :job (job/haul iid dest)) pid 200))]
    (testing "onto a part stack: it is filled up and the rest stays where it was"
      (let [wf (haul-to w1 [6 0])]
        (is (= 75 (:count (entity/entity wf (:id there)))))
        (is (= [[3 0] 25] ((juxt :pos :count) (entity/entity wf iid))))))
    (testing "onto something else, or a full stack: nothing is picked up"
      (doseq [w [(entity/update-entity w1 (:id there) assoc :count 75)
                 (entity/update-entity w1 (:id there) assoc :def :stone)]]
        (let [wf (haul-to w [6 0])]
          (is (job/failed? (:job (entity/entity wf pid))))
          (is (= [[3 0] 40] ((juxt :pos :count) (entity/entity wf iid)))))))
    (testing "one good arm carries half as much"
      (let [w  (entity/update-entity w1 pid assoc :health [{:def :missing :part :left-arm :severity 30.0 :age 90000 :tended? true}])
            wf (haul-to w [8 0])]
        (is (= [[[3 0] 2] [[6 0] 60] [[8 0] 38]]
               (sort (map (juxt :pos :count) (entity/items wf)))))))))

(deftest haul-fails-when-item-disappears
  (testing "an item that vanishes mid-haul fails the job rather than NPEing"
    (let [[w0 pid iid] (setup [0 0] [3 0])
          w1   (entity/update-entity w0 pid assoc :job (job/haul iid [6 0]))
          w2   (entity/remove-entity w1 iid)            ; item despawns
          w3   (step w2 (entity/entity w2 pid))]
      (is (job/failed? (:job (entity/entity w3 pid))))
      (is (seq (log/of-type w3 :job/failed)) "failure was logged"))))

;; ---------------------------------------------------------------------------
;; go-to — completion and failure
;; ---------------------------------------------------------------------------

(defn- setup-deliver
  "12x12 grass world with a builder pawn, a :stone item, and a :wall blueprint.
   Returns [world pawn-id item-id blueprint-id]."
  [pawn-pos item-pos bp-pos]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "builder" pawn-pos))
        [w2 item] (entity/spawn w1 (entity/make-item :stone item-pos))
        [w3 bp]   (entity/spawn w2 (entity/make-blueprint :wall bp-pos))]
    [w3 (:id pawn) (:id item) (:id bp)]))

(defn- delivery
  "A :deliver job taking `item` to `sites`, each [blueprint-id units stand]."
  [w iid & sites]
  (job/deliver (entity/entity w iid)
               (for [[id n stand] sites] {:id id :count n :stand stand})))

(defn- in-hand
  "`w` with the pawn already carrying item `iid` and `jobv` at `phase`."
  [w pid iid jobv phase]
  (-> w
      (entity/update-entity pid assoc :carrying iid
                            :job (assoc jobv :phase phase :state :in-progress :item-id nil))
      (entity/update-entity iid assoc :carried-by pid :pos nil)))

(deftest deliver-happy-path
  (let [[w0 pid iid bid] (setup-deliver [0 0] [3 0] [6 0])
        w1   (entity/update-entity w0 pid assoc :job (delivery w0 iid [bid 5 [5 0]]))
        wf   (drive w1 pid 200)
        pawn (entity/entity wf pid)
        bp   (entity/entity wf bid)]
    (is (job/complete? (:job pawn))     "deliver reaches :complete")
    (is (nil? (:carrying pawn))         "pawn is no longer carrying")
    (is (= [5 0] (:pos pawn))           "beside the site, not on it")
    (is (nil? (entity/entity wf iid))   "the material item is consumed into the site")
    (is (= 1 (get-in bp [:delivered :stone])) "the blueprint tallies one stone")
    (is (seq (log/of-type wf :job/deliver)) "delivery was logged")))

(deftest deliver-deposit-increments-not-overwrites
  (testing "the :deposit phase consumes the item and bumps an existing tally"
    (let [[w0 pid iid bid] (setup-deliver [5 0] [3 0] [6 0])
          w1   (-> (in-hand w0 pid iid (delivery w0 iid [bid 1 [5 0]]) :deposit)
                   (entity/update-entity bid assoc :delivered {:stone 2}))
          w2   (step w1 (entity/entity w1 pid))]
      (is (job/complete? (:job (entity/entity w2 pid))))
      (is (nil? (entity/entity w2 iid)) "item consumed")
      (is (= 3 (get-in (entity/entity w2 bid) [:delivered :stone]))))))

(deftest deliver-takes-only-what-the-site-wants
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "builder" [0 0]))
        [w2 item] (entity/spawn w1 (entity/make-item :wood [3 0] 46))
        [w3 bp]   (entity/spawn w2 (entity/make-blueprint :wood-wall [6 0]))
        pid (:id pawn) bid (:id bp)
        w4  (entity/update-entity w3 pid assoc :job (delivery w3 (:id item) [bid 46 [5 0]]))]
    (testing "at the stack"
      (let [wf (drive w4 pid 200)]
        (is (= {:wood 5} (:delivered (entity/entity wf bid))))
        (is (= 41 (:count (entity/entity wf (:id item)))) "the rest never left")))
    (testing "at the site, when somebody else has brought some meanwhile"
      (let [w  (-> (in-hand w4 pid (:id item) (:job (entity/entity w4 pid)) :deposit)
                   (entity/move-entity pid [5 0])
                   (entity/update-entity bid assoc :delivered {:wood 2}))
            wf (drive w pid 5)]
        (is (= {:wood 5} (:delivered (entity/entity wf bid))))
        (is (nil? (:carrying (entity/entity wf pid))))
        (is (= [[[5 0] 43]] (map (juxt :pos :count) (entity/items wf))) "what is over is put down")))))

(deftest one-load-serves-several-sites
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "builder" [0 0]))
        [w2 item] (entity/spawn w1 (entity/make-item :wood [3 0] 30))
        [w3 a]    (entity/spawn w2 (entity/make-blueprint :wood-wall [6 0]))
        [w4 b]    (entity/spawn w3 (entity/make-blueprint :wood-wall [8 0]))
        [w5 c]    (entity/spawn w4 (entity/make-blueprint :wood-wall [10 0]))
        pid (:id pawn)
        w6  (entity/update-entity w5 pid assoc :job
                                  (delivery w5 (:id item) [(:id a) 5 [5 0]] [(:id b) 5 [7 0]] [(:id c) 5 [9 0]]))
        ;; the middle one is cancelled while they are on their way
        w7  (entity/remove-entity (drive-n w6 pid 60) (:id b))
        wf  (drive w7 pid 400)]
    (is (job/complete? (:job (entity/entity wf pid))))
    (is (= [{:wood 5} {:wood 5}] (map :delivered (entity/blueprints wf))))
    (is (= 20 (reduce + (map :count (entity/items wf)))) "and the cancelled share is still about")))

(deftest deliver-fails-when-blueprint-vanishes
  (testing "a cancelled or already-built blueprint fails the delivery, no NPE"
    (let [[w0 pid iid bid] (setup-deliver [0 0] [3 0] [6 0])
          w1   (entity/update-entity w0 pid assoc :job (delivery w0 iid [bid 1 [5 0]]))
          w2   (entity/remove-entity w1 bid)            ; blueprint cancelled mid-haul
          w3   (drive w2 pid 3)]
      (is (job/failed? (:job (entity/entity w3 pid)))))))

(deftest deliver-fails-when-item-vanishes
  (let [[w0 pid iid bid] (setup-deliver [0 0] [3 0] [6 0])
        w1   (entity/update-entity w0 pid assoc :job (delivery w0 iid [bid 1 [5 0]]))
        w2   (entity/remove-entity w1 iid)
        w3   (step w2 (entity/entity w2 pid))]
    (is (job/failed? (:job (entity/entity w3 pid))))))

;; ---------------------------------------------------------------------------
;; Construct -- build a READY blueprint into its finished form (increment 4).
;; The pawn stands ADJACENT (a wall promotes to a blocker) and accumulates work;
;; promotion goes through remove-entity + add-entity so the pathgrid memo busts.
;; ---------------------------------------------------------------------------

(defn- setup-construct
  "12x12 grass world with a builder pawn and a READY wall blueprint (its 5 stone
   already delivered). Returns [world pawn-id blueprint-id]."
  [pawn-pos bp-pos]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "builder" pawn-pos))
        [w2 bp]   (entity/spawn w1 (assoc (entity/make-blueprint :wall bp-pos) :delivered {:stone 5}))]
    [w2 (:id pawn) (:id bp)]))

(deftest construct-happy-path
  (let [[w0 pid bid] (setup-construct [0 0] [5 5])
        w1    (entity/update-entity w0 pid assoc :job (job/construct bid [4 5]))   ; stand adjacent
        wf    (drive w1 pid 600)
        pawn  (entity/entity wf pid)
        built (first (filter entity/built? (entity/buildings wf)))]
    (is (job/complete? (:job pawn))         "construct reaches :complete")
    (is (entity/built? (entity/entity wf bid)) "the blueprint id now holds the built wall (id reused for a pure tick)")
    (is (some? built)                       "a built wall now exists")
    (is (= [5 5] (:pos built))              "at the blueprint's position")
    (is (true? (:blocks-path? built))       "the finished wall blocks paths")
    (is (= [4 5] (:pos pawn))               "builder stood adjacent, not inside the wall")
    (is (seq (log/of-type wf :job/built))   "build was logged")))

(deftest construct-promotion-busts-the-pathgrid-memo
  (testing "promotion via remove+add changes the building-set identity, so the wall blocks"
    (let [[w0 pid bid] (setup-construct [4 5] [5 5])       ; pawn already adjacent
          w1 (entity/update-entity w0 pid assoc :job
                                   (assoc (job/construct bid [4 5]) :phase :build))]
      (is (pathgrid/passable? (pathgrid/for-world w1) 5 5) "ghost cell starts passable")
      (let [wf (drive w1 pid 400)]
        (is (not (pathgrid/passable? (pathgrid/for-world wf) 5 5))
            "after build the wall cell is blocked (the memo rebuilt)")))))

(deftest construct-fails-when-blueprint-vanishes
  (let [[w0 pid bid] (setup-construct [4 5] [5 5])
        w1   (entity/update-entity w0 pid assoc :job (job/construct bid [4 5]))
        w2   (entity/remove-entity w1 bid)
        w3   (step w2 (entity/entity w2 pid))]
    (is (job/failed? (:job (entity/entity w3 pid))))))

(deftest deliver-failure-drops-carried-material-not-leaks-it
  (testing "a deliver that fails WHILE carrying returns the material to the ground"
    (let [[w0 pid iid bid] (setup-deliver [6 0] [3 0] [6 0])
          w1   (-> (in-hand w0 pid iid (delivery w0 iid [bid 1 [5 0]]) :go-to-dest)
                   (entity/remove-entity bid))               ; blueprint built/cancelled out from under it
          w2   (drive w1 pid 3)
          pawn (entity/entity w2 pid)
          item (entity/entity w2 iid)]
      (is (job/failed? (:job pawn))  "the job fails")
      (is (nil? (:carrying pawn))    "pawn stops carrying")
      (is (some? item)               "the material item still exists (NOT leaked)")
      (is (= [6 0] (:pos item))      "dropped back at the pawn's cell")
      (is (nil? (:carried-by item))  "and is free to be hauled again"))))

(deftest construct-defers-promotion-while-footprint-occupied
  (testing "a finished build holds rather than sealing a pawn standing on the cell"
    (let [[w0 pid bid] (setup-construct [4 5] [5 5])
          [wa other]   (entity/spawn w0 (entity/make-pawn "passer" [5 5]))  ; standing ON the ghost cell
          w1 (-> wa
                 (entity/update-entity pid assoc :job
                                       (assoc (job/construct bid [4 5]) :phase :build :state :in-progress))
                 (entity/update-entity bid assoc :work-done 349))   ; one tick from done
          w2 (reduce (fn [w _] (step w (entity/entity w pid))) w1 (range 5))]
      (is (entity/blueprint? (entity/entity w2 bid)) "still a blueprint; not sealed over the pawn")
      (is (pathgrid/passable? (pathgrid/for-world w2) 5 5) "cell stays passable while occupied")
      (testing "once the occupant steps off, it promotes"
        (let [w3 (entity/move-entity w2 (:id other) [5 6])
              w4 (step w3 (entity/entity w3 pid))]
          (is (entity/built? (entity/entity w4 bid)) "promotes once the cell clears")
          (is (not (pathgrid/passable? (pathgrid/for-world w4) 5 5))))))))

(deftest a-builder-does-not-wait-for-somebody-to-get-up
  (let [[w0 pid bid] (setup-construct [4 5] [5 5])
        [wa _]       (entity/spawn w0 (assoc (entity/make-pawn "sleeper" [5 5])
                                             :job (assoc (job/sleep nil) :phase :asleep)))
        w            (-> wa
                         (entity/update-entity pid assoc :job
                                               (assoc (job/construct bid [4 5]) :phase :build :state :in-progress))
                         (entity/update-entity bid assoc :work-done 349))
        w            (step w (entity/entity w pid))]
    (is (job/failed? (:job (entity/entity w pid))))
    (is (entity/blueprint? (entity/entity w bid)))
    (is (<= 350 (:work-done (entity/entity w bid))) "the work itself is not lost")))

(deftest a-novice-botches-a-building-now-and-then
  (let [build (fn [level seed]
                (let [[w1 pawn] (entity/spawn (world/initial-world {:width 12 :height 12 :seed seed})
                                              (assoc (entity/make-pawn "b" [4 5]) :skills {:construction {:level level :passion :none :xp 0.0}}))
                      [w2 bp]   (entity/spawn w1 (assoc (entity/make-blueprint :wood-wall [5 5]) :delivered {:wood 5}))
                      pid       (:id pawn)
                      w3        (entity/update-entity w2 pid assoc :job (assoc (job/construct (:id bp) [4 5]) :phase :build))
                      ;; every tick is a new roll, so here the clock has to run
                      wf        (->> (iterate #(-> % (update :clock inc) (step (entity/entity % pid))) w3)
                                     (drop-while #(not (job/done? (:job (entity/entity % pid)))))
                                     first)]
                  [(entity/entity wf (:id bp)) (wood-count wf)]))
        botched? (fn [[b _]] (entity/blueprint? b))
        novice   (map #(build 0 %) (range 200))]
    (is (< 35 (count (filter botched? novice)) 65) "one in four at level 0")
    (doseq [[bp wood] (filter botched? novice)]
      (is (= [0 {}] ((juxt :work-done :delivered) bp)) "all to do again")
      (is (<= 2 wood 3) "with half of the material"))
    (is (not-any? botched? (map #(build 8 %) (range 50))) "never from level 8 on")))

(deftest what-fell-on-the-site-is-not-walled-in
  (let [[w0 pid bid] (setup-construct [4 5] [5 5])
        [w1 item]    (entity/spawn w0 (entity/make-item :wood [5 5] 12))
        wf           (drive (entity/update-entity w1 pid assoc :job (job/construct bid [4 5])) pid 600)]
    (is (entity/built? (entity/entity wf bid)))
    (is (= [[5 4] 12] ((juxt :pos :count) (entity/entity wf (:id item)))))))

(deftest construct-door-blueprint-promotes-with-portal-and-size
  (testing "a multi-cell door blueprint builds into a portal door, flags + :size restored"
    (let [w0   (world/initial-world {:width 12 :height 12})
          [wa pawn] (entity/spawn w0 (entity/make-pawn "builder" [0 5]))
          [wb bp]   (entity/spawn wa (-> (entity/make-blueprint :door [4 5]) (assoc :size [3 1] :delivered {:wood 3})))
          pid  (:id pawn) bid (:id bp)
          w1   (entity/update-entity wb pid assoc :job (job/construct bid [3 5]))
          wf   (drive w1 pid 400)
          door (entity/entity wf bid)]
      (is (entity/built? door)          "the door is built")
      (is (= :door (:def door)))
      (is (true? (:portal? door))       "portal flag restored from the def")
      (is (= 19 (:open-ticks door))     "open-ticks restored from the def")
      (is (= 0 (:open door))            "starts closed")
      (is (= [3 1] (:size door))        "multi-cell footprint preserved")
      (is (false? (:blocks-path? door)) "a door does not block paths"))))

;; ---------------------------------------------------------------------------
;; Deconstruct: a finished building comes down again, and half of it comes back
;; ---------------------------------------------------------------------------

(deftest taking-down-a-building-gives-back-half
  (let [down (fn [def-id seed]
               (let [[w1 pawn] (entity/spawn (world/initial-world {:width 12 :height 12 :seed seed})
                                             (entity/make-pawn "b" [4 5]))
                     [w2 b]    (entity/spawn w1 (assoc (entity/promote-blueprint (entity/make-blueprint def-id [5 5]))
                                                       :deconstruct? true))
                     w3        (entity/update-entity w2 (:id pawn) assoc :job (job/deconstruct (:id b) [4 5]))]
                 [w3 (:id pawn) (:id b)]))
        back (fn [def-id seed]
               (let [[w pid bid] (down def-id seed)
                     wf          (drive w pid 1000)]
                 (is (nil? (entity/entity wf bid)))
                 (map (juxt :def :pos :count) (entity/items wf))))]
    (is (= #{[[:stone [5 5] 2]] [[:stone [5 5] 3]]} (set (map #(back :wall %) (range 20))))
        "of five, two or three")
    (is (= [] (back :campfire 1)) "a fire leaves nothing")
    (let [[w pid bid] (down :wall 1)]
      (testing "a wall takes 279 ticks, and stands until then"
        (is (entity/built? (entity/entity (drive-n w pid 275) bid)))
        (is (nil? (entity/entity (drive-n w pid 285) bid))))
      (testing "called off half way, it stays"
        (let [wf (drive (entity/update-entity (drive-n w pid 100) bid dissoc :deconstruct?) pid 1000)]
          (is (job/failed? (:job (entity/entity wf pid))))
          (is (entity/built? (entity/entity wf bid))))))))

;; ---------------------------------------------------------------------------
;; Chop: the renewable supply, fell a designated tree into wood
;; ---------------------------------------------------------------------------

(defn- setup-chop
  "12x12 grass world with a chopper pawn at `pawn-pos` and a chop-DESIGNATED tree
   (:growth `growth`, default mature 1.0) at `tree-pos`. Returns [world pid tid]."
  ([pawn-pos tree-pos] (setup-chop pawn-pos tree-pos 1.0))
  ([pawn-pos tree-pos growth]
   (let [w0        (world/initial-world {:width 12 :height 12})
         [w1 pawn] (entity/spawn w0 (entity/make-pawn "lumberjack" pawn-pos))
         [w2 tree] (entity/spawn w1 (assoc (entity/make-tree tree-pos growth) :chop? true))]
     [w2 (:id pawn) (:id tree)])))

(defn- fell
  "Fell a tree of `growth` from [4 5] beside it. Returns [world pawn ticks]."
  ([growth] (fell growth {}))
  ([growth pawn-fields]
   (let [[w0 pid tid] (setup-chop [4 5] [5 5] growth)
         w1 (entity/update-entity w0 pid merge {:job (assoc (job/chop tid [4 5]) :phase :chop)} pawn-fields)]
     (loop [w w1 n 0]
       (let [p (entity/entity w pid)]
         (if (or (job/done? (:job p)) (> n 1000)) [w p n] (recur (step w p) (inc n))))))))

(deftest chop-happy-path
  (let [[w0 pid tid] (setup-chop [1 5] [5 5])
        w1   (entity/update-entity w0 pid assoc :job (job/chop tid [4 5]))
        wf   (drive w1 pid 1000)
        pawn (entity/entity wf pid)]
    (is (job/complete? (:job pawn))         "chop reaches :complete")
    (is (nil? (entity/entity wf tid))       "the tree is felled (removed)")
    (is (= [4 5] (:pos pawn))               "from beside it")
    (is (= [[[4 5] 46]] (map (juxt :pos :count) (entity/items wf)))
        "all of its wood is one stack, where the chopper stands")
    (is (seq (log/of-type wf :job/chopped)) "the fell was logged")))

(deftest chop-yield-scales-with-growth
  (testing "half the wood when just ripe, all of it full grown, none from a sapling"
    (let [wood (fn [growth] (wood-count (first (fell growth))))]
      (is (= 46 (wood 1.0)))
      (is (<= 34 (wood 0.7) 35))
      (is (<= 23 (wood 0.41) 24))
      (is (= 0 (wood 0.4) (wood 0.05)))))
  (testing "a sapling falls in a third of the time, and teaches nothing"
    (let [skills {:skills {:plants {:level 8 :passion :minor :xp 0.0}}}
          xp     (fn [[_ pawn _]] (get-in pawn [:skills :plants :xp]))]
      (is (<= 700 (last (fell 1.0)) 701))
      (is (<= 212 (last (fell 0.0)) 214))
      (is (< 118.0 (xp (fell 1.0 skills)) 120.0))
      (is (zero? (xp (fell 0.2 skills)))))))

(deftest chop-fails-when-designation-cancelled
  (testing "clearing :chop? mid-chop (the player cancels) fails the job, tree survives"
    (let [[w0 pid tid] (setup-chop [4 5] [5 5])
          w1 (entity/update-entity w0 pid assoc :job (assoc (job/chop tid [4 5]) :phase :chop))
          w2 (entity/update-entity w1 tid dissoc :chop?)
          w3 (step w2 (entity/entity w2 pid))]
      (is (job/failed? (:job (entity/entity w3 pid))))
      (is (some? (entity/entity w3 tid)) "a cancelled chop leaves the tree standing"))))

(deftest chop-fails-when-tree-vanishes
  (let [[w0 pid tid] (setup-chop [4 5] [5 5])
        w1 (entity/update-entity w0 pid assoc :job (assoc (job/chop tid [4 5]) :phase :chop))
        w2 (entity/remove-entity w1 tid)
        w3 (step w2 (entity/entity w2 pid))]
    (is (job/failed? (:job (entity/entity w3 pid))))))

;; ---------------------------------------------------------------------------
;; Picking: the same job on a bush, which stays
;; ---------------------------------------------------------------------------

(defn- pick
  "Work at a berry bush of `growth` until done. Returns [berries bush ticks]."
  [growth & {:keys [seed clears? pawn]}]
  (let [w0       (cond-> (world/initial-world {:width 12 :height 12}) seed (assoc :rng-seed seed))
        [w1 p]   (entity/spawn w0 (merge (entity/make-pawn "picker" [4 5]) pawn))
        [w2 b]   (entity/spawn w1 (assoc (entity/make-flora :berry-bush [5 5] growth) :chop? true))
        job      (cond-> (assoc (job/chop (:id b) [4 5]) :phase :chop) clears? (assoc :clears? true))]
    (loop [w (entity/update-entity w2 (:id p) assoc :job job) n 0]
      (let [p (entity/entity w (:id p))]
        (if (or (job/done? (:job p)) (> n 2000))
          [(reduce + (map :count (filter #(= :berries (:def %)) (entity/items w)))) (entity/entity w (:id b)) n]
          (recur (step w p) (inc n)))))))

(deftest a-bush-is-picked-and-grows-again
  (let [[berries bush ticks] (pick 1.0)]
    (is (= 10 berries))
    (is (= 0.3 (:growth bush)))
    (is (not (:chop? bush)) "one order is one picking")
    (is (<= 125 ticks 126)))
  (is (<= 5 (first (pick 0.66)) 6) "half as many when only just ripe")
  (is (= 0 (first (pick 0.65)))))

(deftest a-bush-in-the-way-of-a-building-goes-for-good
  (let [[berries bush _] (pick 1.0 :clears? true)]
    (is (nil? bush))
    (is (= 10 berries) "but what was on it is not lost"))
  (is (= [0 nil] (take 2 (pick 0.5 :clears? true)))))

(deftest the-unskilled-spoil-some-of-the-berries
  (let [spoilt (fn [level]
                 (count (filter #(zero? (long (first (pick 1.0 :seed % :pawn {:skills {:plants {:level level :xp 0.0}}}))))
                                (range 200))))]
    (is (<= 60 (spoilt 0) 100) "four in ten")
    (is (<= 8 (spoilt 5) 34) "one in ten")
    (is (= 0 (spoilt 8)))
    (is (= 0.3 (:growth (second (pick 1.0 :seed 1 :pawn {:skills {:plants {:level 0 :xp 0.0}}}))))
        "and the bush is bare either way")))

;; ---------------------------------------------------------------------------
;; Mine: break a designated rock cell into floor + stone
;; ---------------------------------------------------------------------------

(defn- setup-mine
  "12x12 grass world with a miner pawn at `pawn-pos` and a designated ROCK (:stone)
   cell at `rock`. Returns [world pid rock]."
  [pawn-pos rock]
  (let [w0        (-> (world/initial-world {:width 12 :height 12})
                      (update :grid tile/set-tile (first rock) (second rock) :stone)
                      (update :mine-cells (fnil conj #{}) rock))
        [w1 pawn] (entity/spawn w0 (entity/make-pawn "miner" pawn-pos))]
    [w1 (:id pawn) rock]))

(deftest mine-happy-path
  (let [[w0 pid rock] (setup-mine [4 5] [5 5])
        [rx ry] rock
        w1   (entity/update-entity w0 pid assoc :job (job/mine rock [4 5]))   ; stand adjacent
        wf   (drive w1 pid 600)
        pawn (entity/entity wf pid)]
    (is (job/complete? (:job pawn))                      "mine reaches :complete")
    (is (tile/passable? (tile/tile-at (:grid wf) rx ry)) "the rock is broken to passable floor")
    (is (= :rough-stone (tile/tile-at (:grid wf) rx ry)) "leaves the :mine-floor")
    (is (not (contains? (:mine-cells wf) rock))          "the cell is cleared from :mine-cells")
    (is (empty? (:mine-progress wf))                     "and so is the work done on it")
    (is (seq (log/of-type wf :job/mined))                "the dig was logged")))

(deftest one-mined-cell-in-four-gives-stone
  (let [[w0 pid rock] (setup-mine [4 5] [5 5])
        w1    (-> w0
                  (assoc :mine-progress {rock 349.5})
                  (entity/update-entity pid assoc :job (assoc (job/mine rock [4 5]) :phase :mine)))
        found (for [seed (range 400)
                    :let [w (step (assoc w1 :rng-seed seed) (entity/entity w1 pid))]]
                (map (juxt :def :pos :count) (entity/items w)))]
    (is (= #{[] [[:stone rock 20]]} (set found)))
    (is (< 80 (count (filter seq found)) 120))))

(deftest what-a-miner-has-done-stays-with-the-rock
  (let [[w0 pid rock] (setup-mine [4 5] [5 5])
        dig (fn [w] (assoc-in w [:entities pid :job] (assoc (job/mine rock [4 5]) :phase :mine)))
        w1  (drive-n (dig w0) pid 10)]
    (is (= {rock 10.0} (:mine-progress w1)))
    (is (= :stone (tile/tile-at (:grid w1) 5 5)) "not yet broken (mine-work 350)")
    (is (= {rock 15.0} (:mine-progress (drive-n (dig w1) pid 5))) "a new job goes on from there")))

(deftest mine-fails-when-designation-cancelled
  (testing "clearing the cell from :mine-cells mid-dig fails the job, rock survives"
    (let [[w0 pid rock] (setup-mine [4 5] [5 5])
          w1 (entity/update-entity w0 pid assoc :job (assoc (job/mine rock [4 5]) :phase :mine))
          w2 (update w1 :mine-cells disj rock)
          w3 (step w2 (entity/entity w2 pid))]
      (is (job/failed? (:job (entity/entity w3 pid))))
      (is (= :stone (tile/tile-at (:grid w3) 5 5)) "a cancelled dig leaves the rock standing"))))

(deftest go-to-completes
  (let [[w0 pid _] (setup [0 0] [0 0])
        w1   (entity/update-entity w0 pid assoc :job (job/go-to [4 4]))
        wf   (drive w1 pid 200)
        pawn (entity/entity wf pid)]
    (is (job/complete? (:job pawn)))
    (is (= [4 4] (:pos pawn)) "pawn arrives at the target tile")))

(deftest go-to-fails-when-target-unreachable
  (testing "pathing to an impassable tile fails the job on the first step"
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (-> w0
                   (update :grid tile/set-tile 5 5 :wall)
                   (entity/update-entity pid assoc :job (job/go-to [5 5])))
          w2   (step w1 (entity/entity w1 pid))]
      (is (job/failed? (:job (entity/entity w2 pid)))))))

;; ---------------------------------------------------------------------------
;; Sub-cell movement timing: a pawn GLIDES across a cell instead of teleporting one tile
;; per advance. :pos flips to the destination at move-start; the glide (:elapsed -> :cost)
;; is what takes time. A step is the walker's own pace plus the path cost of the cell.
;; ---------------------------------------------------------------------------

(defn- step-ticks
  "Ticks `pawn` takes to step from [0 0] to `to` on a map of grass with `things` on it."
  ([to things] (step-ticks to things (entity/make-pawn "p" [0 0])))
  ([to things pawn]
   (movement/step-cost (reduce entity/add-entity (world/initial-world {:width 12 :height 12}) things)
                       pawn [0 0] to)))

(defn- about? [expected x] (< (Math/abs (- (double expected) (double x))) 0.01))

(deftest a-step-is-the-walkers-pace-plus-the-ground
  (is (about? 7.52 (step-ticks [1 0] [])) "4 cells a second on grass")
  (is (about? 10.22 (step-ticks [1 1] [])) "only the pace is longer slantwise, not the ground")
  (testing "somebody half as fast loses no more time to the ground than anybody else"
    (let [slow (update (entity/make-pawn "p" [0 0]) :move-ticks * 2)]
      (is (about? 14.04 (step-ticks [1 0] [] slow)))))
  (testing "a stroll takes twice as long, and never less than 25 ticks"
    (let [stroller (assoc (entity/make-pawn "p" [0 0]) :job (job/stroll [1 0]))]
      (is (about? 25 (step-ticks [1 0] [] stroller)))
      (is (about? 55.04 (step-ticks [1 0] [(entity/make-tree [1 0])] stroller))))))

(deftest what-lies-in-a-cell-slows-the-step-by-the-dearest-of-it
  (is (about? 27.52 (step-ticks [1 0] [(entity/make-tree [1 0])])))
  (is (about? 13.52 (step-ticks [1 0] [(entity/make-item :wood [1 0])])))
  (is (about? 27.52 (step-ticks [1 0] [(entity/make-item :wood [1 0]) (entity/make-tree [1 0])])) "not the sum")
  (is (about? 7.52 (step-ticks [1 0] [(entity/make-flora :sunflower [1 0])])))
  (testing "a stack slows nobody once it is picked up"
    (let [w    (entity/add-entity (world/initial-world {:width 3 :height 3}) (entity/make-pawn "p" [0 0]))
          pawn (first (entity/pawns w))
          [w item] (entity/spawn w (entity/make-item :wood [1 0]))
          w    (entity/pick-up w (:id pawn) (:id item) 1)]
      (is (about? 7.52 (movement/step-cost w pawn [0 0] [1 0])))
      (is (about? 13.52 (movement/step-cost (entity/drop-carried (entity/update-entity w (:id pawn) assoc :pos [1 0])
                                                                 (:id pawn))
                                            pawn [0 0] [1 0]))
          "until it is put down again")))
  (testing "a building site does once there is something on it"
    (let [site (entity/make-blueprint :wall [1 0])]
      (is (about? 7.52 (step-ticks [1 0] [site])))
      (is (about? 13.52 (step-ticks [1 0] [(assoc site :delivered {:stone 1})]))))))

(deftest climbing-onto-furniture-is-paid-for-once
  (let [bed [(entity/make-built :bed [0 0])]]           ; [0 0] and [0 1]
    (is (about? 7.52 (step-ticks [0 1] bed)) "from one end of the bed to the other")
    (is (about? 27.52 (step-ticks [1 0] [(entity/make-built :campfire [1 0])])))
    (is (about? 27.52 (step-ticks [1 0] [(entity/make-tree [0 0]) (entity/make-tree [1 0])]))
        "every tree has to be got round")))

(deftest walking-flips-pos-and-records-a-segment
  (testing "starting a move sets :pos to the destination cell and records the
            from/to/cost it is gliding across: still in-progress, not arrived"
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (entity/update-entity w0 pid assoc :job (job/go-to [1 0]))
          w2   (drive-n w1 pid 2)            ; compute path, then start segment
          pawn (entity/entity w2 pid)
          mv   (:move pawn)]
      (is (= [1 0] (:pos pawn))    "pos flips to the destination at move-start")
      (is (= [0 0] (:from mv))     "move remembers the cell being left")
      (is (= [1 0] (:to mv))       "...and the cell being entered")
      (is (about? 7.52 (:cost mv)) "and how long it takes")
      (is (not (job/complete? (:job pawn))) "still gliding, not yet arrived"))))

(deftest walking-marks-in-progress-once-and-keeps-it
  (testing "the first advance marks a go-to :in-progress; later glide ticks keep it
            there (mark-in-progress skips the redundant per-tick state write and
            must NOT revert the state)"
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (entity/update-entity w0 pid assoc :job (job/go-to [3 0]))
          a1   (drive-n w1 pid 1)
          a5   (drive-n w1 pid 5)]
      (is (= :pending (get-in (entity/entity w1 pid) [:job :state]))
          "a freshly assigned go-to starts :pending")
      (is (= :in-progress (get-in (entity/entity a1 pid) [:job :state]))
          "the first advance marks the job :in-progress")
      (is (= :in-progress (get-in (entity/entity a5 pid) [:job :state]))
          "still :in-progress several glide ticks later (guard is a no-op, not a revert)")
      (is (not (job/complete? (:job (entity/entity a5 pid))))
          "a 3-cell walk is nowhere near done at tick 5"))))

(deftest crossing-a-cell-takes-many-ticks-not-one
  (testing "a one-cell go-to is NOT done after a couple ticks; it needs ~cost"
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (entity/update-entity w0 pid assoc :job (job/go-to [1 0]))
          mid  (drive-n w1 pid 8)            ; well short of cost (15)
          done (drive w1 pid 200)]
      (is (not (job/done? (:job (entity/entity mid pid))))
          "still walking partway across the cell")
      (is (job/complete? (:job (entity/entity done pid))) "completes once across")
      (is (= [1 0] (:pos (entity/entity done pid))) "ends on the target cell"))))

(deftest arrival-fires-on-the-exact-cost-tick
  (testing "a one-cell go-to (7.52 ticks) completes on the precise tick the glide
            finishes: tick 1 computes the path, tick 2 starts the step (elapsed 0),
            then 8 glide ticks."
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (entity/update-entity w0 pid assoc :job (job/go-to [1 0]))]
      (is (not (job/done? (:job (entity/entity (drive-n w1 pid 9) pid)))))
      (is (job/complete? (:job (entity/entity (drive-n w1 pid 10) pid)))))))

(deftest the-rest-of-a-tick-goes-into-the-next-step
  (testing "ten cells of 7.52 ticks take 76, not ten times 8; rolling from one step into
            the next costs no extra tick either"
    (let [[w0 pid _] (setup [0 0] [0 0])
          w1   (entity/update-entity w0 pid assoc :job (job/go-to [10 0]))]
      (is (not (job/done? (:job (entity/entity (drive-n w1 pid 77) pid)))))
      (is (job/complete? (:job (entity/entity (drive-n w1 pid 78) pid))))
      (is (= [10 0] (:pos (entity/entity (drive-n w1 pid 78) pid)))))))

(deftest a-new-order-lets-a-step-finish-first
  (testing "clicking about cannot move somebody faster than they walk"
    (let [[w0 pid _] (setup [0 0] [0 0])
          order (fn [w target] (job/assign w pid (job/go-to target) job/forced-by-player))
          w     (loop [w (order w0 [6 0]) n 0]           ; a new order on every tick
                  (if (= n 40) w
                      (recur (order (step w (entity/entity w pid)) [6 (mod n 2)]) (inc n))))]
      (is (<= (first (:pos (entity/entity w pid))) 6))
      (is (<= 5 (first (:pos (entity/entity w pid))))))))

;; ---------------------------------------------------------------------------
;; Step-validation: a wall built on a walking pawn's NEXT path cell must nil
;; the path (free replan via walk-toward's (nil? path) branch) rather than
;; gliding the pawn onto the wall. The PathGrid reflects the wall the instant
;; it is placed.
;; ---------------------------------------------------------------------------

(deftest wall-on-next-cell-forces-replan
  (testing "a wall built on a walking pawn's next path cell nils the path so it
            replans rather than gliding onto the wall"
    (let [g    (tile/make-grid 3 3)
          base {:grid g :entities {} :kinds (entity/empty-kinds) :next-entity-id 1}
          [w0 pawn] (entity/spawn base (-> (entity/make-pawn "p" [1 0])
                                           (assoc :job {:type :go-to :state :in-progress :target [2 0]
                                                        :path [[1 0] [2 0]] :path-index 0})))
          pid  (:id pawn)
          w    (entity/add-entity w0 (entity/make-building [2 0]))
          w'   (step w (entity/entity w pid))
          p'   (entity/entity w' pid)]
      (is (not= [2 0] (:pos p')) "pawn did not step onto the wall cell")
      (is (nil? (get-in p' [:job :path])) "stale path dropped for a free replan"))))

(deftest wall-on-a-cut-corner-forces-replan
  (testing "a path planned across open ground must not squeeze diagonally past a
            wall built since; one blocked side is enough, as in find-path"
    (doseq [walls [[[1 0]] [[0 1]] [[1 0] [0 1]]]]
      (let [w0       (reduce (fn [w c] (entity/add-entity w (entity/make-building c)))
                             (world/initial-world {:width 4 :height 4}) walls)
            [w pawn] (entity/spawn w0 (assoc (entity/make-pawn "p" [0 0])
                                             :job {:type :go-to :state :in-progress :target [1 1]
                                                   :path [[0 0] [1 1]] :path-index 0}))
            p'       (entity/entity (step w pawn) (:id pawn))]
        (is (= [0 0] (:pos p')) (str "stayed put with walls at " walls))
        (is (nil? (get-in p' [:job :path])) "stale path dropped for a free replan")))))

(deftest a-wall-further-along-is-seen-at-once
  (let [[w0 pid _] (setup [0 0] [0 0])
        w     (job/assign w0 pid (job/go-to [11 0]))
        w     (entity/add-entity (drive-n w pid 1) (entity/make-building [9 0]))
        {:keys [pos job]} (entity/entity (drive-n w pid 9) pid)]
    (is (= [1 0] pos) "on the first cell of eleven")
    (is (= [1 0] (first (:path job))) "and planning again")
    (is (not-any? #{[9 0]} (:path job)))))

;; ---------------------------------------------------------------------------
;; assign: the one path all assignment routes through
;; ---------------------------------------------------------------------------

(deftest assign-sets-job-and-logs
  (let [[w0 pid _] (setup [0 0] [0 0])
        w1   (job/assign w0 pid (job/go-to [3 3]) job/forced-by-player)
        pawn (entity/entity w1 pid)
        es   (log/of-type w1 :job/assigned)]
    (is (= :go-to  (get-in pawn [:job :type])))
    (is (= [3 3]   (get-in pawn [:job :target])))
    (is (= :forced (get-in pawn [:job :priority])) "override merged onto the job")
    (is (= :player (get-in pawn [:job :source])))
    (is (= 1 (count es)) "exactly one :job/assigned logged")
    (is (= pid  (:pawn   (first es))))
    (is (= [3 3] (:target (first es))) "entry derives target from the job map")))

(deftest assign-derives-haul-fields-from-job
  (let [[w0 pid iid] (setup [0 0] [3 0])
        w1 (job/assign w0 pid (job/haul iid [6 0]) job/forced-by-player)
        e  (first (log/of-type w1 :job/assigned))]
    (is (= :haul (:job e)))
    (is (= iid   (:item e))         "haul logs the item id")
    (is (= [6 0] (:destination e))  "haul logs the destination")))

;; ---------------------------------------------------------------------------
;; assign primes the go-to path eagerly — so the route exists in world state
;; the instant the order is given, drawable by the path overlay even while the
;; sim is PAUSED (no tick has run). Without this, :path stays nil until the
;; first tick after resume computes it lazily in walk-toward.
;; ---------------------------------------------------------------------------

(deftest assign-go-to-primes-path-immediately
  (testing "assigning a go-to computes the A* path at assign time — no tick run"
    (let [[w0 pid _] (setup [0 0] [3 0])
          w1   (job/assign w0 pid (job/go-to [3 3]) job/forced-by-player)
          path (get-in (entity/entity w1 pid) [:job :path])]
      (is (some? path)        "path is populated at assignment, before any advance")
      (is (= [0 0] (first path)) "path starts at the pawn's current position")
      (is (= [3 3] (peek path))  "path ends at the target"))))

(deftest assign-go-to-unreachable-leaves-path-nil
  (testing "if the target can't be reached, priming leaves :path nil (walk-toward
            will mark the job :failed on the first advance, as before)"
    (let [[w0 pid _] (setup [0 0] [0 0])
          ;; wall the target tile itself: find-path returns nil for it
          w0'  (update w0 :grid tile/set-tile 5 5 :wall)
          w1   (job/assign w0' pid (job/go-to [5 5]) job/forced-by-player)
          job  (:job (entity/entity w1 pid))]
      (is (nil? (:path job)) "no path -> :path stays nil")
      (is (= :go-to (:type job)) "job is still assigned"))))

(deftest assign-haul-does-not-prime-path
  (testing "haul jobs are NOT primed at assign — their path is recomputed per
            phase (next-phase nils it), so priming there would be wrong"
    (let [[w0 pid iid] (setup [0 0] [3 0])
          w1 (job/assign w0 pid (job/haul iid [6 0]) job/forced-by-player)]
      (is (nil? (get-in (entity/entity w1 pid) [:job :path]))
          "haul :path remains nil at assign time"))))

;; ---------------------------------------------------------------------------
;; Reservations — assign refuses an AUTO claim of a target another pawn already
;; holds (forced player orders override); the haul :pickup phase guards against
;; the same-tick double-grab so a contested item is carried at most once.
;; ---------------------------------------------------------------------------

(defn- drive-all
  "Advance every pawn in `pids` one job-step per round, until all are done? or
   max-steps. Mirrors how advance-jobs-system steps all pawns each tick."
  [world pids max-steps]
  (loop [w world n 0]
    (if (or (>= n max-steps)
            (every? (fn [pid] (let [j (:job (entity/entity w pid))]
                                (or (nil? j) (job/done? j))))
                    pids))
      w
      (recur (reduce (fn [w pid]
                       (let [p (entity/entity w pid)]
                         (if (and p (:job p) (not (job/done? (:job p))))
                           (step w p)
                           w)))
                     w pids)
             (inc n)))))

(deftest assign-blocks-auto-claim-of-reserved-target
  (testing "an auto (non-forced) haul of an item another pawn already hauls is
            refused: no job set, world logs :job/blocked"
    (let [[w0 a iid] (setup [0 0] [3 0])
          [w0b b] (entity/spawn w0 (entity/make-pawn "b" [1 1]))
          w1  (entity/update-entity w0b a assoc :job (job/haul iid [6 0])) ; a claims iid
          w2  (job/assign w1 (:id b) (job/haul iid [6 0]))]                 ; auto -> blocked
      (is (nil? (:job (entity/entity w2 (:id b)))) "b gets no job")
      (is (seq (log/of-type w2 :job/blocked))      "a :job/blocked entry was logged"))))

(deftest assign-forced-overrides-reservation
  (testing "a forced player order takes a claimed target anyway (player is boss)"
    (let [[w0 a iid] (setup [0 0] [3 0])
          [w0b b] (entity/spawn w0 (entity/make-pawn "b" [1 1]))
          w1  (entity/update-entity w0b a assoc :job (job/haul iid [6 0]))
          w2  (job/assign w1 (:id b) (job/haul iid [6 0]) job/forced-by-player)]
      (is (= :haul (get-in (entity/entity w2 (:id b)) [:job :type]))
          "forced haul is assigned despite the existing claim"))))

(deftest two-haulers-one-item-no-double-grab
  (testing "two pawns ordered to haul the same item: exactly one carries it to
            the destination, the other fails — never a double-grab"
    (let [w0   (world/initial-world {:width 12 :height 12})
          [wa a]  (entity/spawn w0 (entity/make-pawn "a" [2 0]))
          [wb b]  (entity/spawn wa (entity/make-pawn "b" [4 0]))   ; symmetric distance -> same-tick arrival
          [wc it] (entity/spawn wb (entity/make-item :wood [3 0]))
          dest [6 0]
          w1   (-> wc
                   (entity/update-entity (:id a) assoc :job (job/haul (:id it) dest))
                   (entity/update-entity (:id b) assoc :job (job/haul (:id it) dest)))
          wf   (drive-all w1 [(:id a) (:id b)] 100)
          ja   (:job (entity/entity wf (:id a)))
          jb   (:job (entity/entity wf (:id b)))
          item (entity/entity wf (:id it))]
      (is (= 1 (count (filter job/complete? [ja jb]))) "exactly one haul completes")
      (is (= 1 (count (filter job/failed?   [ja jb]))) "exactly one haul fails")
      (is (= dest (:pos item))    "item delivered once, at the destination")
      (is (nil? (:carried-by item)) "item is free at the end"))))

;; ---------------------------------------------------------------------------
;; Eat — a hungry pawn walks to a food item and consumes it, refilling :food.
;; ---------------------------------------------------------------------------

(defn- setup-food
  "12x12 world, a hungry pawn (food need 0.1) at pawn-pos, a :food item at
   food-pos. Returns [world pawn-id food-id]."
  [pawn-pos food-pos]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 pawn] (entity/spawn w0 (assoc (entity/make-pawn "eater" pawn-pos) :needs {:food 0.1}))
        [w2 food] (entity/spawn w1 (entity/make-item :food food-pos))]
    [w2 (:id pawn) (:id food)]))

(deftest eat-happy-path
  (let [[w0 pid fid] (setup-food [0 0] [3 0])
        w1   (entity/update-entity w0 pid assoc :job (job/eat fid))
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
                   (entity/update-entity pid assoc :job (assoc (job/eat fid) :phase :consume)))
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
          w1   (entity/update-entity w0 pid assoc :job (job/eat fid))
          w2   (entity/remove-entity w1 fid)
          w3   (step w2 (entity/entity w2 pid))]
      (is (job/failed? (:job (entity/entity w3 pid))))
      (is (seq (log/of-type w3 :job/failed)) "failure was logged"))))

(deftest whoever-is-interrupted-holds-nothing-and-is-free
  (let [w0    (world/initial-world {:width 12 :height 12})
        [w p] (entity/spawn w0 (entity/make-pawn "p" [4 4]))
        [w q] (entity/spawn w (entity/make-pawn "q" [4 4]))
        [w i] (entity/spawn w (entity/make-item :wood [4 4] 7))
        free  {:job nil :idle-until nil :carrying nil}
        of    (fn [w] (select-keys (entity/entity w (:id p)) (keys free)))]
    (testing "goods"
      (let [w (-> (entity/pick-up w (:id p) (:id i) 7)
                  (entity/update-entity (:id p) assoc :job (job/haul (:id i) [9 9]) :idle-until 99)
                  (job/interrupt (:id p)))]
        (is (= free (of w)))
        (is (= [4 4] (:pos (entity/entity w (:id i)))))))
    (testing "a friend"
      (let [w (-> (entity/update-entity w (:id p) assoc :carrying (:id q) :job (job/rescue (:id q) 99))
                  (entity/update-entity (:id q) assoc :carried-by (:id p))
                  (job/interrupt (:id p) {:idle-until 50}))]
        (is (= (assoc free :idle-until 50) (of w)) "and what else is to be so")
        (is (nil? (:carried-by (entity/entity w (:id q)))))))
    (testing "and a new job is no reason to hold on to the old load"
      (let [w (-> (entity/pick-up w (:id p) (:id i) 7) (job/assign (:id p) (job/sleep nil)))]
        (is (= [:sleep nil] [(:type (:job (entity/entity w (:id p)))) (:carrying (entity/entity w (:id p)))]))))))
