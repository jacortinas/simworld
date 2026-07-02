(ns sim.health-test
  "Phase 2 health: body parts, hediffs, derived capacities (pain/bleed/downed/
   dead), damage entry + death, the healing/bleeding band system, and the
   integrations that make a wound MATTER: sim.stats (a shot leg is a slow
   pawn), sim.mood (In-pain thoughts), the downed interrupt (sim.ai/sim.think),
   the tend job end to end, and the roof-collapse crush wiring. Pure derivations
   are asserted on hand-built pawn maps (no world needed, mirrors sim.mood-test);
   the rest drives real jobs/systems over a headless world, mirroring
   sim.job-test / sim.construction-test's step/drive helpers."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.ai            :as ai]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.health        :as health]
   [sim.job           :as job]
   [sim.log           :as log]
   [sim.mood          :as mood]
   [sim.pathgrid      :as pathgrid]
   [sim.reservation   :as reservation]
   [sim.roof          :as roof]
   [sim.roof-collapse :as roof-collapse]
   [sim.roof-support  :as roof-support]
   [sim.schedule      :as schedule]
   [sim.simulation    :as simulation]
   [sim.stats         :as stats]
   [sim.think         :as think]
   [sim.tick-delta    :as td]
   [sim.tile          :as tile]
   [sim.world         :as world]))

(use-fixtures :each
  (fn [t]
    (defs/load!)
    (reset! @#'pathgrid/cache nil)
    (reset! @#'roof-support/cache nil)
    (t)))

;; ---------------------------------------------------------------------------
;; 1. Pure derivations on hand-built pawn maps -- no world needed, the same
;;    discipline sim.mood-test/sim.stats-test use for pure derived numbers.
;; ---------------------------------------------------------------------------

(deftest impaired-checks
  (testing "the fast pristine guard: anything wrong at all?"
    (is (false? (health/impaired? {})))
    (is (true? (health/impaired? {:health [{:def :cut :part :torso :severity 1.0 :tended? false}]})))
    (is (true? (health/impaired? {:blood 0.5})))))

(deftest capacity-pristine-pawn-is-1-for-every-tag
  (testing "a pristine pawn short-circuits to 1.0 for any capacity tag"
    (doseq [tag [:moving :manipulation :consciousness :sight]]
      (is (== 1.0 (health/capacity {} tag))))))

(deftest capacity-leg-wound-lowers-moving-not-consciousness
  (let [p {:health [{:def :cut :part :left-leg :severity 15.0 :tended? false}]}]
    (is (< (health/capacity p :moving) 1.0) "a damaged left leg drags the moving average down")
    (is (< (Math/abs (- 0.75 (health/capacity p :moving))) 1e-9)
        "left-leg 0.5 health, right-leg 1.0 -> average 0.75")
    (is (== 1.0 (health/capacity p :consciousness)) "the brain is untouched")))

(deftest capacity-brain-injury-gates-consciousness-and-moving
  (testing "a brain hit lowers consciousness directly, and moving THROUGH the
            consciousness gate even with no leg damage at all"
    (let [p {:health [{:def :cut :part :brain :severity 5.0 :tended? false}]}]
      (is (< (Math/abs (- 0.5 (health/capacity p :consciousness))) 1e-9) "brain hp 10, damage 5 -> 0.5")
      (is (< (Math/abs (- 0.5 (health/capacity p :moving))) 1e-9)
          "legs are pristine (1.0), gated by consciousness 0.5 -> moving 0.5"))))

(deftest capacity-blood-loss-lowers-consciousness
  (testing "blood-factor: full above 0.7, scaling to 0 below"
    (is (< (Math/abs (- 0.5 (health/capacity {:blood 0.35} :consciousness))) 1e-9)
        "0.35 / 0.7 = 0.5")))

(deftest pain-scales-by-severity-and-pain-per-sev
  (is (< (Math/abs (- 0.2 (health/pain {:health [{:def :cut :part :torso :severity 10.0 :tended? false}]})))
         1e-9)
      "10 x 0.02 pain-per-sev = 0.2")
  (is (== 0.0 (health/pain {})) "a pristine pawn feels no pain"))

(deftest bleed-rate-untended-vs-tended-vs-non-bleeding
  (is (< (Math/abs (- 0.01 (health/bleed-rate {:health [{:def :cut :part :torso :severity 10.0 :tended? false}]})))
         1e-9)
      "10 x 0.001 bleed-per-sev = 0.01")
  (is (== 0.0 (health/bleed-rate {:health [{:def :cut :part :torso :severity 10.0 :tended? true}]}))
      "tending zeroes bleeding")
  (is (== 0.0 (health/bleed-rate {:health [{:def :bruise :part :torso :severity 10.0 :tended? false}]}))
      "a bruise never bleeds (bleed-per-sev 0)"))

(deftest needs-tending-checks
  (is (true? (health/needs-tending? {:health [{:def :cut :part :torso :severity 5.0 :tended? false}]})))
  (is (false? (health/needs-tending? {:health [{:def :cut :part :torso :severity 5.0 :tended? true}]}))
      "already tended")
  (is (false? (health/needs-tending? {:health [{:def :bruise :part :torso :severity 5.0 :tended? false}]}))
      "bruises don't bleed, so no one bandages them")
  (is (false? (health/needs-tending? {}))))

(deftest downed-checks
  (is (false? (health/downed? {})))
  (let [p {:health [{:def :crush :part :left-leg :severity 30.0 :tended? false}
                     {:def :crush :part :right-leg :severity 30.0 :tended? false}]}]
    (is (== 0.0 (health/capacity p :moving)) "both legs destroyed -> zero moving")
    (is (true? (health/downed? p))))
  (is (true? (health/downed? {:blood 0.1})) "consciousness ~0.14 is under the 0.3 threshold"))

(deftest dead-checks
  (is (false? (health/dead? {})))
  (is (true? (health/dead? {:blood 0.0})) "bled out")
  (is (true? (health/dead? {:health [{:def :crush :part :brain :severity 10.0 :tended? false}]}))
      "brain hp 10 destroyed -- a vital part")
  (is (true? (health/dead? {:health [{:def :crush :part :heart :severity 15.0 :tended? false}]}))
      "heart hp 15 destroyed -- a vital part")
  (is (false? (health/dead? {:health [{:def :crush :part :torso :severity 1000.0 :tended? false}]}))
      "the torso is not vital, so even a destroyed torso alone is not fatal"))

;; ---------------------------------------------------------------------------
;; 2. apply-damage -- needs a world (an entity to write into).
;; ---------------------------------------------------------------------------

(defn- fresh-pawn-world
  "A world with one pristine pawn at `pos`. Returns [world pawn-id]."
  [pos]
  (let [w (entity/add-entity (world/initial-world {:seed 7}) (entity/make-pawn "V" pos))]
    [w (dec (long (:next-entity-id w)))]))

(deftest apply-damage-adds-a-hediff-and-logs
  (let [[w0 pid] (fresh-pawn-world [2 2])
        w1   (health/apply-damage w0 pid :bruise 2.0 42)
        pawn (entity/entity w1 pid)]
    (is (= 1 (count (:health pawn))) "one hediff added")
    (is (some? (:part (first (:health pawn)))) "a body part was picked")
    (is (seq (log/of-type w1 :health/injured)))))

(deftest apply-damage-is-deterministic-by-seed
  (testing "the same seed picks the same part on two independent pristine pawns"
    (let [[w0a pida] (fresh-pawn-world [2 2])
          [w0b pidb] (fresh-pawn-world [5 5])
          w1a (health/apply-damage w0a pida :bruise 2.0 42)
          w1b (health/apply-damage w0b pidb :bruise 2.0 42)]
      (is (= (:part (first (:health (entity/entity w1a pida))))
             (:part (first (:health (entity/entity w1b pidb)))))))))

(deftest apply-damage-merges-same-kind-same-part
  (testing "a second hit of the same kind, seeded to land on the same part,
            deepens the existing hediff (not a second entry) and re-opens tending"
    (let [[w0 pid] (fresh-pawn-world [2 2])
          w1  (health/apply-damage w0 pid :bruise 2.0 42)
          w1' (entity/update-entity w1 pid assoc-in [:health 0 :tended?] true)
          w2  (health/apply-damage w1' pid :bruise 3.0 42)
          h   (:health (entity/entity w2 pid))]
      (is (= 1 (count h)) "merged into one hediff, not two")
      (is (< (Math/abs (- 5.0 (double (:severity (first h))))) 1e-9) "severities summed 2.0 + 3.0")
      (is (false? (:tended? (first h))) "re-opened: tended? cleared"))))

(deftest apply-damage-kills-on-a-vital-hit
  (testing "a large enough hit that lands on a vital part (brain/heart) kills on
            the spot: pawn removed, a corpse dropped, death logged and enqueued"
    (let [found (first (keep (fn [seed]
                                (let [[w0 pid] (fresh-pawn-world [2 2])
                                      w1 (health/apply-damage w0 pid :crush 15.0 seed)]
                                  (when (nil? (entity/entity w1 pid)) [pid w1])))
                              (range 200)))]
      (is (some? found) "found a seed whose pick-part hits a vital organ within 200 tries")
      (when found
        (let [[pid w1] found
              corpse (first (filter #(and (= :corpse (:def %)) (= [2 2] (:pos %))) (entity/items w1)))]
          (is (nil? (entity/entity w1 pid)) "the pawn entity is gone")
          (is (some? corpse) "a corpse item exists at the pawn's position")
          (is (str/starts-with? (:name corpse) "Corpse of"))
          (is (seq (log/of-type w1 :health/died)))
          (is (some #(= :pawn-died (:type %)) (:events w1)) "a :pawn-died event was enqueued"))))))

;; ---------------------------------------------------------------------------
;; 3. health-system: bleed, heal, regenerate, die -- on its rare-band due tick.
;; ---------------------------------------------------------------------------

(defn- due-clock
  "A clock at which pawn `id` is due on the rare band (each id is due at one residue)."
  [id]
  (let [interval (long (:rare schedule/bands))]
    (first (filter #(schedule/due? % interval id) (range interval)))))

(deftest health-system-untended-wound-bleeds-and-heals-slowly
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                       :health [{:def :cut :part :torso :severity 10.0 :tended? false}]))
        pid    (:id p)
        c      (due-clock pid)
        w2     (health/health-system (assoc w1 :clock c) nil)
        p'     (entity/entity w2 pid)]
    (is (< (Math/abs (- 0.99 (health/blood p'))) 1e-9) "blood drains by the untended bleed-rate 0.01")
    (is (< (Math/abs (- 9.9 (double (:severity (first (:health p')))))) 1e-9)
        "severity falls by untended-heal 0.1")))

(deftest health-system-tended-wound-heals-fast-and-blood-regenerates
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                       :blood 0.5
                                       :health [{:def :cut :part :torso :severity 10.0 :tended? true}]))
        pid    (:id p)
        c      (due-clock pid)
        w2     (health/health-system (assoc w1 :clock c) nil)
        p'     (entity/entity w2 pid)]
    (is (< (Math/abs (- 9.5 (double (:severity (first (:health p')))))) 1e-9)
        "tended severity falls 5x faster: tended-heal 0.5")
    (is (< (Math/abs (- 0.51 (health/blood p'))) 1e-9)
        "nothing bleeds, so blood regenerates by blood-regen 0.01")))

(deftest health-system-drops-a-fully-healed-hediff
  (testing "a hediff healed past zero severity drops out of :health, leaving any
            other hediffs on the pawn untouched"
    (let [w0     (world/initial-world {:width 12 :height 12})
          [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                         :health [{:def :cut :part :torso :severity 0.05 :tended? true}
                                                  {:def :bruise :part :left-arm :severity 5.0 :tended? false}]))
          pid    (:id p)
          c      (due-clock pid)
          w2     (health/health-system (assoc w1 :clock c) nil)
          p'     (entity/entity w2 pid)]
      (is (= 1 (count (:health p'))) "the healed-to-zero cut is gone")
      (is (= :bruise (:def (first (:health p')))) "the bruise remains"))))

(deftest health-system-fully-recovered-pawn-returns-to-pristine-shape
  (testing "when the last hediff heals AND blood is full, both fields dissoc --
            back to the fast :impaired? false path"
    (let [w0     (world/initial-world {:width 12 :height 12})
          [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                         :health [{:def :cut :part :torso :severity 0.3 :tended? true}]))
          pid    (:id p)
          c      (due-clock pid)
          w2     (health/health-system (assoc w1 :clock c) nil)
          p'     (entity/entity w2 pid)]
      (is (not (contains? p' :health)) ":health dissoc'd")
      (is (not (contains? p' :blood)) ":blood dissoc'd")
      (is (false? (health/impaired? p'))))))

(deftest health-system-kills-a-pawn-whose-blood-hits-zero
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "W" [2 2])
                                       :blood 0.005
                                       :health [{:def :cut :part :torso :severity 10.0 :tended? false}]))
        pid    (:id p)
        c      (due-clock pid)
        w2     (health/health-system (assoc w1 :clock c) nil)]
    (is (nil? (entity/entity w2 pid)) "the pawn died")
    (is (some #(= :corpse (:def %)) (entity/items w2)) "a corpse appears")
    (is (seq (log/of-type w2 :health/died)))))

(deftest pawn-died-event-gives-every-other-colonist-a-grief-thought
  (testing "the enqueued :pawn-died event, drained through sim.simulation's
            registered handler, adds :colonist-died to every OTHER pawn"
    (let [w0         (world/initial-world {:width 12 :height 12})
          [w1 dying] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2]) :blood 0.0))
          [w2 other] (entity/spawn w1 (entity/make-pawn "O" [5 5]))
          did        (:id dying)
          oid        (:id other)
          w3         (health/kill w2 (entity/entity w2 did))
          w4         (simulation/process-events-system w3 nil)
          other'     (entity/entity w4 oid)]
      (is (nil? (entity/entity w4 did)) "the dead pawn stays gone")
      (is (= :colonist-died (:def (first (:thoughts other')))) "the survivor grieves"))))

;; ---------------------------------------------------------------------------
;; 4. Stats integration: a shot leg/arm is a slow pawn, no new movement wiring.
;; ---------------------------------------------------------------------------

(deftest stats-move-speed-scales-with-moving-capacity
  (let [p {:health [{:def :cut :part :left-leg :severity 15.0 :tended? false}
                    {:def :cut :part :right-leg :severity 15.0 :tended? false}]}]
    (is (< (Math/abs (- 0.5 (stats/stat p :move-speed))) 1e-9)
        "both legs at half health -> move-speed halved")))

(deftest stats-work-speed-scales-with-manipulation-capacity
  (let [p {:health [{:def :cut :part :left-arm :severity 15.0 :tended? false}
                    {:def :cut :part :right-arm :severity 15.0 :tended? false}]}]
    (is (< (Math/abs (- 0.5 (stats/stat p :work-speed-global))) 1e-9)
        "both arms at half health -> work-speed-global halved")))

(deftest stats-pristine-pawn-is-1-for-both
  (is (== 1.0 (stats/stat {} :move-speed)))
  (is (== 1.0 (stats/stat {} :work-speed-global))))

;; ---------------------------------------------------------------------------
;; 5. Mood integration: the pain bands, exclusive like Starving vs Hungry.
;; ---------------------------------------------------------------------------

(deftest mood-pain-bands-are-exclusive
  (let [mild   {:health [{:def :cut :part :torso :severity 10.0 :tended? false}]}   ; pain 0.2
        severe {:health [{:def :cut :part :torso :severity 20.0 :tended? false}]}]  ; pain 0.4
    (is (contains? (set (mapv :id (mood/active-thoughts nil mild))) :in-pain))
    (is (not (contains? (set (mapv :id (mood/active-thoughts nil mild))) :severe-pain)))
    (is (contains? (set (mapv :id (mood/active-thoughts nil severe))) :severe-pain))
    (is (not (contains? (set (mapv :id (mood/active-thoughts nil severe))) :in-pain))
        "severe pain (>= 0.4) fires ONLY :severe-pain, not both bands")))

;; ---------------------------------------------------------------------------
;; 6. Downed flow: the ai interrupt, the think-tree reflex, and recovery.
;; ---------------------------------------------------------------------------

(deftest advance-job-delta-on-a-downed-pawn-clears-the-job
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2])
                                       :blood 0.1
                                       :job {:type :go-to :state :in-progress :target [5 5]
                                             :path nil :path-index 0}))
        pid    (:id p)
        d      (ai/advance-job-delta w1 (entity/entity w1 pid))
        w2     (td/apply-delta w1 d)]
    (is (nil? (:job (entity/entity w2 pid))) "the in-flight job is cleared")))

(deftest advance-job-delta-on-a-downed-pawn-drops-a-carried-item
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 item] (entity/spawn w0 (entity/make-item :wood [2 2]))
        [w2 p]    (entity/spawn w1 (assoc (entity/make-pawn "D" [2 2])
                                          :blood 0.1
                                          :carrying (:id item)
                                          :job {:type :haul :state :in-progress}))
        pid       (:id p)
        iid       (:id item)
        w3        (entity/update-entity w2 iid assoc :carried-by pid :pos nil)
        d         (ai/advance-job-delta w3 (entity/entity w3 pid))
        w4        (td/apply-delta w3 d)
        item'     (entity/entity w4 iid)
        p'        (entity/entity w4 pid)]
    (is (nil? (:job p')))
    (is (nil? (:carrying p')))
    (is (= [2 2] (:pos item')) "the carried item drops at the pawn's cell")
    (is (nil? (:carried-by item')))))

(deftest think-deliberate-on-a-downed-idle-pawn-gives-the-downed-job
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "D" [2 2]) :blood 0.1))
        j      (think/deliberate w1 (entity/entity w1 (:id p)))]
    (is (= :downed (:type j)) "the downed reflex sits above every other behavior")))

(deftest downed-job-completes-once-the-pawn-recovers
  (let [w0     (world/initial-world {:width 12 :height 12})
        [w1 p] (entity/spawn w0 (assoc (entity/make-pawn "R" [2 2])
                                       :job (assoc (job/be-downed) :state :in-progress)))
        d      (job/advance-delta w1 (entity/entity w1 (:id p)))
        w2     (td/apply-delta w1 d)]
    (is (job/complete? (:job (entity/entity w2 (:id p))))
        "a pristine (no longer downed) pawn's :downed job self-completes")))

;; ---------------------------------------------------------------------------
;; 7. Tend flow end to end: give-tend -> job/tend -> healed patient.
;; ---------------------------------------------------------------------------

(defn- tend-scene
  "A 10x8 grass world with doctor A at [2 2] and wounded pawn B at [4 2] (one
   untended, bleeding cut). Returns [world doctor-id patient-id]."
  []
  (let [w0     (world/initial-world {:width 10 :height 8})
        [w1 a] (entity/spawn w0 (entity/make-pawn "Doc" [2 2]))
        [w2 b] (entity/spawn w1 (assoc (entity/make-pawn "Pat" [4 2])
                                       :health [{:def :cut :part :torso :severity 5.0 :tended? false}]))]
    [w2 (:id a) (:id b)]))

(deftest give-tend-targets-the-wounded-pawn
  (let [[w aid bid] (tend-scene)
        j (think/deliberate w (entity/entity w aid))]
    (is (= :tend (:type j)) "Doctor is the first work type, so it wins over an idle wander")
    (is (= bid (:patient-id j)))))

(defn- step [w pid]
  (td/apply-delta w (job/advance-delta w (entity/entity w pid))))

(defn- drive-tend
  "Step the doctor's job until it completes, or max-steps is hit. Returns [world
   ticks-or-:never], mirroring sim.stats-test's ticks-to-walk/ticks-to-build."
  [world pid max-steps]
  (loop [w world n 0]
    (cond
      (job/complete? (:job (entity/entity w pid))) [w n]
      (>= n max-steps) [w :never]
      :else (recur (step w pid) (inc n)))))

(deftest tend-job-heals-the-patient-end-to-end
  (let [[w0 aid bid] (tend-scene)
        j            (think/deliberate w0 (entity/entity w0 aid))
        w1           (job/assign w0 aid j)
        [wf n]       (drive-tend w1 aid 5000)]
    (is (not= :never n) "the tend job (walk + 90 work ticks) finishes well within 5000 ticks")
    (is (every? :tended? (:health (entity/entity wf bid))) "every hediff on the patient is tended")
    (is (seq (log/of-type wf :job/tended)))
    (is (job/complete? (:job (entity/entity wf aid))))))

(deftest tend-reservation-stops-a-second-doctor-double-booking-the-patient
  (let [[w0 aid bid] (tend-scene)
        j            (think/deliberate w0 (entity/entity w0 aid))
        w1           (job/assign w0 aid j)
        [w2 c]       (entity/spawn w1 (entity/make-pawn "Doc2" [6 6]))
        reserved     (reservation/reserved-targets (:job (entity/entity w2 aid)))
        j2           (think/deliberate w2 (entity/entity w2 (:id c)))]
    (is (contains? (set reserved) bid) "the tend job reserves its patient")
    (is (not= :tend (:type j2))
        "the only patient is claimed by the first doctor, so the second doesn't tend")))

;; ---------------------------------------------------------------------------
;; 8. Roof-collapse crush: mirrors sim.roof-collapse-test's setup, with the
;;    Phase 2 health hook (:crush damage / a kill) added on top.
;; ---------------------------------------------------------------------------

(defn- rc-world [grid]
  {:clock 0 :grid grid :entities {} :kinds (entity/empty-kinds)
   :schedule (schedule/empty-index) :log log/empty-log :rng-seed 1 :next-entity-id 1
   :roof-grid (roof/from-grid grid)})

(deftest collapse-crushes-or-kills-the-pawn-standing-under-it
  (testing "a collapsing roof tile deals :crush damage to the pawn beneath it (via
            sim.health/apply-damage), or kills it outright on a vital hit"
    (let [w0  (-> (assoc (rc-world (tile/make-grid 5 5))
                        :roof-grid (-> (roof/make-roof-grid 5 5) (roof/set-roof 2 2 :thin)))
                 (entity/add-entity (entity/make-pawn "P" [2 2])))
          pid       (dec (long (:next-entity-id w0)))
          w1        (roof-collapse/collapse-cell w0 [2 2])
          survivor  (entity/entity w1 pid)
          corpse    (some #(and (= :corpse (:def %)) (= [2 2] (:pos %)) %) (entity/items w1))]
      (is (or (and (some? survivor) (some #(= :crush (:def %)) (:health survivor)))
              (and (nil? survivor) (some? corpse)))
          "the pawn either carries a :crush hediff or was killed and replaced by a corpse")
      (is (or (seq (log/of-type w1 :health/injured)) (seq (log/of-type w1 :health/died)))
          "the crush damage (or the resulting death) was logged"))))
