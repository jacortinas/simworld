(ns sim.tick-delta-test
  "The delta substrate: each op verb routes through the entity chokepoint, ops
   apply in vector order, reconcile folds ascending-by-id, and (the load-bearing
   case the adversarial review flagged) the movement roll-into-a-closed-door
   boundary clears the completed segment's :move. A naive reshape that emitted
   empty ops for the door-stall would drop that clear, freezing the pawn one cell
   short with a stale :move, NOT value-equal to the old code."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.tick-delta :as td]
   [sim.world  :as world]
   [sim.entity :as entity]
   [sim.tile   :as tile]
   [sim.ai     :as ai]
   [sim.job    :as job]
   [sim.log    :as log]))

(deftest set-terrain-op-mutates-grid-with-new-identity
  (testing "the world-level :set-terrain op sets a cell and makes a NEW grid, so the
            identity-keyed pathgrid/region memos rebuild (a mined cell turns pathable)"
    (let [w  (world/initial-world {:width 6 :height 6})
          w' (td/apply-op w (td/set-terrain-op [2 3] :stone))]
      (is (= :stone (tile/tile-at (:grid w') 2 3)))
      (is (= :grass (tile/tile-at (:grid w) 2 3)) "the original grid is unchanged (pure)")
      (is (not (identical? (:grid w) (:grid w'))) "new grid identity busts the memo"))))

(deftest disj-world-op-drops-from-a-world-set
  (testing "the :disj-world op removes a value from a world-level set (clears a mined
            cell from :mine-cells)"
    (let [w  (assoc (world/initial-world {}) :mine-cells #{[1 1] [2 2]})
          w' (td/apply-op w (td/disj-world-op [:mine-cells] [1 1]))]
      (is (= #{[2 2]} (:mine-cells w'))))))

(defn- world-with-pawns
  "A fresh 8x8 world with two pawns (consecutive ids, ascending)."
  []
  (-> (world/initial-world {:width 8 :height 8})
      (entity/add-entity (entity/make-pawn "a" [0 0]))
      (entity/add-entity (entity/make-pawn "b" [1 1]))))

;; ---------------------------------------------------------------------------
;; apply-op: each verb routes through the chokepoint.
;; ---------------------------------------------------------------------------

(deftest apply-op-verbs
  (let [w  (world-with-pawns)
        id (:id (first (entity/pawns w)))]
    (testing ":update merges fields onto the entity"
      (is (= 99 (:carrying (entity/entity (td/apply-op w (td/update-op id {:carrying 99})) id)))))
    (testing ":assoc-in sets a nested path"
      (is (= :done (get-in (entity/entity (td/apply-op w (td/assoc-in-op id [:job :state] :done)) id)
                           [:job :state]))))
    (testing ":tally adds to a nested numeric path (fnil + 0), repeatedly"
      (let [w' (-> w (td/apply-op (td/tally-op id [:delivered :stone] 2))
                     (td/apply-op (td/tally-op id [:delivered :stone] 3)))]
        (is (= 5 (get-in (entity/entity w' id) [:delivered :stone])))))
    (testing ":think adds to what is remembered by then, so nobody's memory gets lost"
      (let [w' (-> w (td/apply-op (td/think-op id [:slept-on-ground]))
                     (td/apply-op (td/think-op id [:ate-raw-food]))
                     (td/apply-op (td/think-op id [:slept-outside] #{:slept-on-ground})))]
        (is (= [:ate-raw-food :slept-outside] (map :def (:thoughts (entity/entity w' id)))))))
    (testing ":remove deletes the entity and clears its kind index"
      (let [w' (td/apply-op w (td/remove-op id))]
        (is (nil? (entity/entity w' id)))
        (is (not (contains? (get-in w' [:kinds :pawn]) id)))))
    (testing ":add inserts an entity, minting an id for an id-less one"
      (is (= 1 (count (entity/items (td/apply-op w (td/add-op (entity/make-item :wood [3 3]))))))))
    (testing "a stale id is a no-op, never an NPE"
      (is (= (:entities w) (:entities (td/apply-op w (td/update-op 99999 {:x 1}))))))))

;; ---------------------------------------------------------------------------
;; apply-delta: ops in vector order, then logs.
;; ---------------------------------------------------------------------------

(deftest apply-delta-orders-ops-then-logs
  (let [w  (world-with-pawns)
        id (:id (first (entity/pawns w)))
        d  {:ops [(td/update-op id {:carrying 1})
                  (td/update-op id {:carrying 2})]   ; later op wins => vector order
            :log [{:type :first} {:type :second}]}
        w' (td/apply-delta w d)]
    (is (= 2 (:carrying (entity/entity w' id))) "later op in the vector wins")
    (is (seq (log/of-type w' :first)))
    (is (seq (log/of-type w' :second)) "both log entries land")))

(deftest reconcile-folds-ascending-and-applies
  (testing "reconcile drives every pawn ascending-by-id, applying each delta to the
            threaded world-so-far"
    (let [w  (world-with-pawns)
          w' (td/reconcile w (fn [_w p] (td/delta [(td/update-op (:id p) {:carrying (:id p)})])))]
      (doseq [p (entity/pawns w')]
        (is (= (:id p) (:carrying p)) "each pawn stamped with its own id")))))

;; ---------------------------------------------------------------------------
;; The roll-into-closed-door boundary (blueprint section 2.4).
;; ---------------------------------------------------------------------------

(deftest roll-into-closed-door-clears-the-completed-move
  (testing "a glide segment that FINISHES the same tick its next path cell is a
            closed door must still clear the completed :move (the door stalls, but
            the clear cannot be dropped)"
    (let [base (world/initial-world {:width 5 :height 3})
          door (entity/make-door [3 1])                  ; CLOSED door on the route
          ;; pawn mid-glide INTO [2 1], one tick from finishing,
          ;; with the NEXT path cell [3 1] being the closed door.
          pawn (assoc (entity/make-pawn "p" [2 1])
                      :job {:type :go-to :state :in-progress :target [4 1]
                            :path [[1 1] [2 1] [3 1] [4 1]] :path-index 1}
                      :move {:from [1 1] :to [2 1] :elapsed 14 :cost 15})
          w0   (-> base (entity/add-entity door) (entity/add-entity pawn))
          pid  (:id (first (entity/pawns w0)))
          ;; one execution tick: the segment finishes, the roll hits the closed door
          w1   (td/apply-delta w0 (job/advance-delta w0 (entity/entity w0 pid)))
          p1   (entity/entity w1 pid)]
      (is (nil? (:move p1))
          "the completed segment's :move is cleared even though the door stalls")
      (is (= [2 1] (:pos p1)) "pawn settled on the cell before the door, not past it")
      (is (not (job/complete? (:job p1))) "still walking, waiting for the door to open"))))

;; ---------------------------------------------------------------------------
;; Parallel execution: propose over a frozen snapshot, apply disjoint deltas in
;; id order. It must equal the sequential reference and be deterministic.
;; ---------------------------------------------------------------------------

(defn- world-with-go-to-jobs
  "A world with `n` pawns, each assigned a go-to to a distinct, reachable cell in
   its own column, so their per-tick writes are DISJOINT (each writes only its own
   job/pos)."
  [n]
  (reduce (fn [w i]
            (let [[w p] (entity/spawn w (entity/make-pawn (str "p" i) [i 0]))]
              (job/assign w (:id p) (job/go-to [i 14]))))
          (world/initial-world {:width (+ n 2) :height 16})
          (range n)))

(deftest reconcile-parallel-equals-sequential
  (testing "with disjoint write-sets, frozen-snapshot parallel == threaded sequential"
    (let [w (world-with-go-to-jobs 6)]
      (is (= (td/reconcile-sequential w ai/advance-job-delta)
             (td/reconcile-parallel   w ai/advance-job-delta))
          "one reconcile: parallel matches sequential")
      (let [seqf (nth (iterate #(td/reconcile-sequential % ai/advance-job-delta) w) 40)
            parf (nth (iterate #(td/reconcile-parallel   % ai/advance-job-delta) w) 40)]
        (is (= seqf parf) "still equal after 40 reconciles (pawns walk, arrive, idle)")))))

(deftest reconcile-parallel-is-deterministic
  (testing "the same frozen snapshot reconciles to the same world every run"
    (let [w (world-with-go-to-jobs 6)]
      (is (= (td/reconcile-parallel w ai/advance-job-delta)
             (td/reconcile-parallel w ai/advance-job-delta))
          "parallel propose-reconcile is a pure function of the snapshot"))))

(deftest a-wall-never-finishes-on-top-of-a-pawn-stepping-in
  (testing "one pawn starts gliding into the site on the very tick another finishes
            the wall there, whichever of the two has the lower id"
    (doseq [builder-first? [true false]
            [label reconcile] {"sequential" td/reconcile-sequential
                               "parallel"   td/reconcile-parallel}]
      (let [w0     (world/initial-world {:width 7 :height 3})
            [w bp] (entity/spawn w0 (assoc (entity/make-blueprint :wall [3 1])
                                           :delivered {:stone 5} :work-done 1000000))
            build  (assoc (entity/make-pawn "b" [3 0])
                          :job (assoc (job/construct (:id bp) [3 0]) :phase :build :state :in-progress))
            walk   (assoc (entity/make-pawn "w" [2 1])
                          :job {:type :go-to :state :in-progress :target [4 1]
                                :path [[2 1] [3 1] [4 1]] :path-index 0})
            w      (reduce entity/add-entity w (if builder-first? [build walk] [walk build]))
            step   #(reconcile % ai/advance-job-delta)
            built  (fn [w] (remove entity/blueprint? (entity/buildings w)))
            sealed (fn [w] (let [walls (into #{} (map :pos) (built w))]
                             (filter (comp walls :pos) (entity/pawns w))))
            runs   (take 80 (iterate step w))]
        (testing (str label (if builder-first? ", builder first" ", walker first"))
          (is (every? #(empty? (sealed %)) runs) "nobody is ever inside a wall")
          (is (= [[3 1]] (map :pos (built (last runs))))
              "and the wall still goes up once the site is clear"))))))

(deftest tally-world-op-adds-up-whatever-the-order
  (let [ops [(td/tally-world-op [:research :points :a] 1.5)
             (td/tally-world-op [:research :points :a] 2.0)
             (td/tally-world-op [:research :points :b] 1)]]
    (is (= {:research {:points {:a 3.5 :b 1}}} (reduce td/apply-op {} ops)))
    (is (= (reduce td/apply-op {} ops) (reduce td/apply-op {} (reverse ops))))))
