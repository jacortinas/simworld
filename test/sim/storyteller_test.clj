(ns sim.storyteller-test
  "The event director: WHEN a beat fires (due?, gated by grace/min-interval/seeded
   MTB roll), WHAT fires (pick-incident, a seeded weighted pool pick that skips a
   lingering incident already active), the three MVP incident executors run
   through the real events/handle pipeline, the Chilled mood detector a cold snap
   feeds, and the self-throttled band system end to end. Headless, like the
   sibling seeded/band-system tests (sim.mental-test, sim.roof-collapse-test)."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.log         :as log]
   [sim.mood        :as mood]
   [sim.roof        :as roof]
   [sim.storyteller :as storyteller]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; ---------------------------------------------------------------------------
;; due? gating
;; ---------------------------------------------------------------------------

(deftest due-false-during-grace-period
  (testing "clock inside the grace period => false regardless of seed, even a lucky roll"
    (doseq [seed [1 2 3 42 12345]]
      (let [w (fn [c] {:clock c :rng-seed seed :storyteller {:def :cassandra :last-incident 0}})]
        (is (not (storyteller/due? (w 0))))
        (is (not (storyteller/due? (w 3599))))))))

(deftest due-false-inside-min-interval
  (testing "past grace but (clock - last-incident) still under min-interval => false,
            regardless of seed"
    (doseq [seed [1 2 3 42 12345]]
      (is (not (storyteller/due? {:clock 4000 :rng-seed seed
                                  :storyteller {:def :cassandra :last-incident 0}})))
      (is (not (storyteller/due? {:clock 6000 :rng-seed seed
                                  :storyteller {:def :cassandra :last-incident 5000}}))))))

(deftest due-is-deterministic-for-a-fixed-world
  (testing "the same world produces the same due? answer twice"
    (let [w {:clock 12000 :rng-seed 7 :storyteller {:def :cassandra :last-incident 0}}]
      (is (= (storyteller/due? w) (storyteller/due? w))))))

(deftest due-sequence-reproducible-and-fires-at-least-once
  (testing "scanning check ticks 3600..60000 by 600, the due? sequence for a fixed seed
            is identical across two passes, and at least one tick in the scan is due
            (mtb 18000, check-interval 600 => ~1/33 chance per eligible check; ~90
            eligible checks makes a miss vanishingly unlikely)"
    (let [seed  42
          ticks (range 3600 60001 600)
          due-seq (fn []
                    (mapv (fn [c] (storyteller/due? {:clock c :rng-seed seed
                                                     :storyteller {:def :cassandra :last-incident 0}}))
                          ticks))
          pass1 (due-seq)
          pass2 (due-seq)]
      (is (= pass1 pass2) "same seed, same scan, same answers")
      (is (some true? pass1) "at least one check tick in the scan is due"))))

;; ---------------------------------------------------------------------------
;; pick-incident
;; ---------------------------------------------------------------------------

(deftest pick-incident-deterministic-for-a-fixed-world
  (let [w {:clock 100 :rng-seed 9 :active-incidents []}]
    (is (= (storyteller/pick-incident w) (storyteller/pick-incident w)))))

(deftest pick-incident-returns-a-pool-member
  (testing "every non-nil pick is one of the three MVP incidents"
    (doseq [c (range 0 500 7)]
      (let [id (storyteller/pick-incident {:clock c :rng-seed 3 :active-incidents []})]
        (is (contains? #{:wanderer-joins :resource-drop :cold-snap} id))))))

(deftest pick-incident-skips-an-already-active-lingering-incident
  (testing "cold-snap already active (an unexpired entry far in the future) is never
            re-picked while it lingers, across many seeded draws"
    (let [active [{:def :cold-snap :until 999999999}]]
      (doseq [c (range 0 1000 3)]
        (let [id (storyteller/pick-incident {:clock c :rng-seed 11 :active-incidents active})]
          (is (not= :cold-snap id)))))))

;; ---------------------------------------------------------------------------
;; active?
;; ---------------------------------------------------------------------------

(deftest active?-true-for-unexpired-entry
  (is (storyteller/active? {:clock 100 :active-incidents [{:def :cold-snap :until 200}]}
                           :cold-snap)))

(deftest active?-false-for-expired-entry
  (is (not (storyteller/active? {:clock 200 :active-incidents [{:def :cold-snap :until 200}]}
                                :cold-snap))))

(deftest active?-false-with-no-active-incidents
  (is (not (storyteller/active? {:clock 0} :cold-snap))))

;; ---------------------------------------------------------------------------
;; Incident execution through events/handle
;; ---------------------------------------------------------------------------

(deftest wanderer-joins-adds-an-edge-pawn
  (testing "a generated colonist arrives at a passable map-edge cell"
    (let [w0     (world/initial-world {:width 20 :height 15 :seed 3})
          before (count (entity/pawns w0))
          w1     (events/handle w0 {:type :incident :incident :wanderer-joins})
          after  (entity/pawns w1)
          p      (first after)]
      (is (= (inc before) (count after)))
      (is (string? (:name p)))
      (let [[x y] (:pos p)]
        (is (or (= x 0) (= x 19) (= y 0) (= y 14)) "spawns on the map edge"))
      (is (seq (log/of-type w1 :incident/wanderer-joins))))))

(deftest resource-drop-adds-a-material-stack
  (testing "cargo pods drop one material stack of positive count"
    (let [w0     (world/initial-world {:width 20 :height 15 :seed 4})
          before (count (entity/items w0))
          w1     (events/handle w0 {:type :incident :incident :resource-drop})
          after  (entity/items w1)
          i      (first after)]
      (is (= (inc before) (count after)))
      (is (pos? (:count i)))
      (is (seq (log/of-type w1 :incident/resource-drop))))))

(deftest cold-snap-starts-a-lingering-incident
  (testing "a cold snap becomes an :active-incidents entry lasting :duration ticks"
    (let [w0  (world/initial-world {:seed 5})
          w1  (events/handle w0 {:type :incident :incident :cold-snap})
          dur (:duration (defs/incident :cold-snap))]
      (is (some #(and (= :cold-snap (:def %)) (= dur (:until %)))
               (:active-incidents w1)))
      (is (seq (log/of-type w1 :incident/cold-snap))))))

;; ---------------------------------------------------------------------------
;; The Chilled mood detector
;; ---------------------------------------------------------------------------

(deftest chilled-lowers-mood-for-an-outdoor-pawn-under-a-cold-snap
  (testing "an active cold snap dings mood for a pawn standing under open sky"
    (let [w0     (entity/add-entity (world/initial-world {:seed 6}) (entity/make-pawn "P" [5 5]))
          pawn   (first (entity/pawns w0))
          w-cold (assoc w0 :active-incidents [{:def :cold-snap :until 999999}])]
      (is (< (mood/mood w-cold pawn) (mood/mood w0 pawn)))
      (is (some #(= :chilled (:id %)) (mood/active-thoughts w-cold pawn)))
      (is (not (some #(= :chilled (:id %)) (mood/active-thoughts w0 pawn)))))))

(deftest chilled-does-not-bite-a-roofed-pawn
  (testing "a roof over the pawn's cell shelters it from the cold snap: mood matches
            the no-incident baseline"
    (let [w0       (entity/add-entity (world/initial-world {:seed 6}) (entity/make-pawn "P" [5 5]))
          pawn     (first (entity/pawns w0))
          w-cold   (assoc w0 :active-incidents [{:def :cold-snap :until 999999}])
          w-roofed (update w-cold :roof-grid roof/set-roof 5 5 :thin)]
      (is (= (mood/mood w-roofed pawn) (mood/mood w0 pawn)))
      (is (not (some #(= :chilled (:id %)) (mood/active-thoughts w-roofed pawn)))))))

;; ---------------------------------------------------------------------------
;; storyteller-system end to end
;; ---------------------------------------------------------------------------

(defn- find-due-clock
  "Search check ticks from just past cassandra's min-interval until due? fires for
   `seed` (:last-incident held at 0, mirroring a fresh world). Bounded, so a search
   that never lands surfaces as a thrown test error rather than an infinite loop."
  [seed]
  (let [base {:rng-seed seed :storyteller {:def :cassandra :last-incident 0}}]
    (or (first (filter (fn [c] (storyteller/due? (assoc base :clock c)))
                       (range 5400 300000 600)))
        (throw (ex-info "no due clock found in search window" {:seed seed})))))

(deftest storyteller-system-enqueues-and-executes-a-due-incident
  (testing "at a due check tick the system enqueues an :incident event and stamps
            :last-incident; the queued event then executes through the normal
            drain+apply pipeline"
    (let [seed      12345
          due-clock (find-due-clock seed)
          w0        (assoc (world/initial-world {:seed seed}) :clock due-clock)
          w1        (storyteller/storyteller-system w0 nil)]
      (is (some #(= :incident (:type %)) (:events w1)))
      (is (= due-clock (get-in w1 [:storyteller :last-incident])))
      (let [[evs w2] (events/drain w1)
            w3       (events/apply-events w2 evs)]
        (is (seq (log/of-type w3 #{:incident/wanderer-joins :incident/resource-drop
                                    :incident/cold-snap :incident/fizzled}))
            "the queued incident executed through events/handle")))))

(deftest storyteller-system-is-a-no-op-off-the-check-cadence
  (testing "a clock not divisible by check-interval returns the SAME world object untouched"
    (let [w (assoc (world/initial-world {:seed 12345}) :clock 601)]
      (is (identical? w (storyteller/storyteller-system w nil))))))

;; ---------------------------------------------------------------------------
;; Expiry pruning
;; ---------------------------------------------------------------------------

(deftest storyteller-system-prunes-expired-active-incidents
  (testing "an expired :active-incidents entry is dropped on a check tick, even while
            still inside the grace period (so no new incident muddies the assertion)"
    (let [w0 (-> (world/initial-world {:seed 1})
                (assoc :clock 600 :active-incidents [{:def :cold-snap :until 100}]))
          w1 (storyteller/storyteller-system w0 nil)]
      (is (empty? (:active-incidents w1))))))
