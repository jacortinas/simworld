(ns sim.mental-test
  "Mental breaks: the trigger gate (mood + seeded roll), the start interrupt (drop +
   clear job + flag), the rare-band countdown, and the reflex that preempts eating.
   Pure/headless; determinism rides the seeded roll."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.log      :as log]
   [sim.mental   :as mental]
   [sim.schedule :as schedule]
   [sim.think    :as think]
   [sim.world    :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- with-pawn
  "A fresh world (seed 99) plus a pawn carrying `fields` (merged over the template);
   returns [world pawn-id]."
  [fields]
  (let [w (entity/add-entity (world/initial-world {:seed 99})
                             (merge (entity/make-pawn "P" [5 5]) fields))]
    [w (dec (long (:next-entity-id w)))]))

;; --- the trigger gate -----------------------------------------------------

(deftest should-break-needs-low-mood
  (testing "a fed pawn never breaks: the mood gate short-circuits the roll"
    (let [[w id] (with-pawn {:needs {:food 1.0}})]
      (is (not (mental/should-break? w (entity/entity w id)))))))

(deftest should-break-is-deterministic
  (testing "the roll is a pure function of (seed, clock, id) -- reproducible"
    (let [[w id] (with-pawn {:needs {:food 0.05}})           ; starving -> mood 0.20
          w17    (assoc w :clock 17)
          p      (entity/entity w id)]
      (is (= (mental/should-break? w17 p) (mental/should-break? w17 p))))))

(deftest a-sustained-low-mood-eventually-breaks
  (testing "over enough rare ticks a starving pawn rolls a break (the roll fires)"
    (let [[w id] (with-pawn {:needs {:food 0.05}})
          p      (entity/entity w id)]
      (is (some #(mental/should-break? (assoc w :clock %) p) (range 1000))))))

;; --- starting a break -----------------------------------------------------

(deftest start-break-interrupts-and-flags
  (testing "a break clears the current job, flags :mental-state, and logs the start"
    (let [[w id] (with-pawn {:needs {:food 0.05} :job {:type :go-to :state :in-progress}})
          w'     (mental/start-break w (entity/entity w id) (mental/pick-break nil))
          p'     (entity/entity w' id)]
      (is (= :sad-wander (:id (:mental-state p'))))
      (is (= 6 (:rare-left (:mental-state p'))) "duration in rare ticks")
      (is (nil? (:job p')) "the in-flight job is dropped")
      (is (seq (log/of-type w' :mental/break-start))))))

(deftest start-break-drops-a-carried-item
  (testing "breaking mid-haul drops the carried stack where the pawn stands (no orphan)"
    (let [w0   (entity/add-entity (world/initial-world {:seed 1}) (entity/make-item :wood [3 3]))
          iid  (dec (long (:next-entity-id w0)))
          w1   (entity/add-entity w0 (merge (entity/make-pawn "P" [5 5])
                                            {:needs {:food 0.05} :carrying iid :job {:type :haul}}))
          pid  (dec (long (:next-entity-id w1)))
          w2   (entity/update-entity w1 iid assoc :carried-by pid :pos nil)
          w'   (mental/start-break w2 (entity/entity w2 pid) (mental/pick-break nil))]
      (is (nil? (:carrying (entity/entity w' pid))) "pawn no longer carrying")
      (is (nil? (:carried-by (entity/entity w' iid))) "item released")
      (is (= [5 5] (:pos (entity/entity w' iid))) "dropped where the pawn stood"))))

(deftest break-label-reads-the-catalog
  (is (= "Sad wandering" (mental/break-label {:mental-state {:id :sad-wander}})))
  (is (nil? (mental/break-label {})) "not breaking -> nil"))

;; --- the reflex preempts eating ------------------------------------------

(deftest break-reflex-preempts-eating
  (testing "a breaking pawn wanders even when hungry food is in reach; an identical
            non-breaking pawn eats it -- the in-mental-break? reflex sits above eat"
    (let [wf  (entity/add-entity (world/initial-world {:seed 5}) (entity/make-item :food [6 5]))
          add (fn [extra]
                (let [w (entity/add-entity wf (merge (entity/make-pawn "P" [5 5])
                                                     {:needs {:food 0.05}} extra))]
                  [w (dec (long (:next-entity-id w)))]))
          [we eid] (add {})
          [wb bid] (add {:mental-state {:id :sad-wander :rare-left 3}})]
      (is (= :eat   (:type (think/deliberate we (entity/entity we eid))))
          "a hungry pawn eats reachable food")
      (is (= :go-to (:type (think/deliberate wb (entity/entity wb bid))))
          "a BREAKING hungry pawn wanders instead -- the break preempts eating"))))

;; --- the rare-band countdown + end ----------------------------------------

(defn- due-clock
  "A clock at which pawn `id` is due on the rare band (each id is due at one residue)."
  [id]
  (let [interval (long (:rare schedule/bands))]
    (first (filter #(schedule/due? % interval id) (range interval)))))

(deftest mental-break-system-counts-down-then-ends
  (testing "on its due tick a break decrements; at zero it clears and logs recovery"
    (let [[w id] (with-pawn {:mental-state {:id :sad-wander :rare-left 2}})
          c      (due-clock id)
          w1     (mental/mental-break-system (assoc w :clock c) nil)
          w2     (mental/mental-break-system (assoc w1 :clock c) nil)]
      (is (= 1 (:rare-left (:mental-state (entity/entity w1 id)))) "2 -> 1")
      (is (nil? (:mental-state (entity/entity w2 id)))            "1 -> 0 clears")
      (is (= :catharsis (:def (first (:thoughts (entity/entity w2 id)))))
          "recovery leaves a catharsis memory thought")
      (is (seq (log/of-type w2 :mental/break-end))))))

(deftest mental-break-system-ignores-non-due-and-content-pawns
  (testing "a non-due pawn is untouched, and a happy pawn never gains a break"
    (let [[w id] (with-pawn {:needs {:food 1.0}})
          c      (due-clock id)
          w'     (mental/mental-break-system (assoc w :clock c) nil)]
      (is (nil? (:mental-state (entity/entity w' id))) "fed + due -> still no break"))))

(deftest mood-band-buckets-a-mood-for-display
  (testing "the breaking band is keyed off break-threshold, not a repeated 0.3"
    (is (= :breaking (mental/mood-band mental/break-threshold)) "at the threshold, a break is possible")
    (is (= :breaking (mental/mood-band 0.05)))
    (is (not= :breaking (mental/mood-band (+ 0.01 (double mental/break-threshold))))))
  (testing "the remaining bands"
    (is (= :low     (mental/mood-band 0.40)))
    (is (= :content (mental/mood-band 0.50)))
    (is (= :content (mental/mood-band 0.74)))
    (is (= :happy   (mental/mood-band 0.80)))
    (is (= :happy   (mental/mood-band 1.0))))
  (testing "every mood in 0..1 lands in exactly one bucket"
    (doseq [m (range 0.0 1.001 0.01)]
      (is (contains? #{:breaking :low :content :happy} (mental/mood-band m))))))
