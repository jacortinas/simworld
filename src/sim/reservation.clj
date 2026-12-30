(ns sim.reservation
  "Reservations — who has claimed which target — as a PURE DERIVED QUERY over
   the pawns' active jobs. Nothing is stored: each job already encodes its
   target (a haul's :item-id), so 'who claims X' is a function of current state.

   The payoff of deriving rather than storing: RELEASE IS A NON-EVENT. When a
   job clears, its claim simply vanishes — there is no release fn to call and no
   job-end hook to forget, so the 'phantom reservation' bug class (RimWorld's
   manager must release on every despawn/fail/complete/interrupt path) cannot
   occur here.

   This namespace interprets jobs but does NOT depend on sim.job — that keeps
   the graph acyclic (sim.job consults can-reserve? in assign). It depends only
   on sim.entity."
  (:require
   [sim.entity :as entity]))

(set! *warn-on-reflection* true)

(defmulti reserved-targets
  "What a job claims (reserves), as a seq of entity ids and cells, or nil: whatever it will
   write to. One method for each type of job; a type without one claims nothing, as :go-to does."
  (fn [job] (:type job))
  :default nil)

(defmethod reserved-targets nil [_] nil)

(defn- claims-of
  "Have jobs of `types` claim what they have under `ks`."
  [types & ks]
  (doseq [type types]
    (defmethod reserved-targets type [job]
      (seq (keep #(get job %) ks)))))

;; The stack somebody goes to, until they have taken their share of it. :deliver does NOT
;; claim its sites: many deliver to one blueprint, so over-commitment is bounded by what is
;; already on its way (sim.think's :deliveries).
(claims-of [:deliver] :item-id)
;; and the seat they will eat it at
(claims-of [:eat] :item-id :seat)
;; and the cell it goes to as well, so that two loads never meet on one
(claims-of [:haul] :item-id :destination)
(claims-of [:construct] :blueprint-id)
(claims-of [:deconstruct] :building-id)
(claims-of [:open] :container-id)
(claims-of [:chop] :tree-id)
;; One doctor to a patient: the writes to their :health stay disjoint.
(claims-of [:tend] :patient-id)
;; Both ends of the errand: who, and what for them. The food is claimed only until it is in
;; hand (the job forgets the stack then), so others can eat from the rest of it.
(claims-of [:feed] :patient-id :item-id)
(claims-of [:rescue] :patient-id :bed-id)
;; No bed for somebody on the ground.
(claims-of [:downed :sleep] :bed-id)
(claims-of [:research] :bench-id)
;; These claim their CELL, not an entity: one miner to a rock, one roofer to a roof, one
;; sower to a furrow. Claims are compared as values, so a cell works like an id.
(claims-of [:sow :mine :build-roof :remove-roof] :cell)

(defn- active?
  "A job that still needs its target — not done. (sim.job/done? is the public
   form; inlined here so this namespace needn't depend on sim.job.)"
  [job]
  (and job (not (#{:complete :failed} (:state job)))))

(defn claimant
  "The id of the pawn whose active job claims `target`, or nil. Resolves ties to
   the LOWEST id (not merely the first found). (entity/pawns) now yields pawns
   ascending by id, so the min is belt-and-suspenders rather than the sole
   guarantee — but it's kept deliberately: this fn must not couple its
   correctness to another namespace's sort invariant, and the min lets a future
   parallel reconcile pick the same winner regardless of thread scheduling."
  [world target]
  (let [ids (->> (entity/pawns world)
                 (filter (fn [p] (and (active? (:job p))
                                      (some #(= target %)
                                            (reserved-targets (:job p))))))
                 (map :id))]
    (when (seq ids) (apply min ids))))

(defn can-reserve?
  "True if `target` is unclaimed, or already claimed by `pawn-id` itself.
   Single-target form: derives one claimant (O(pawns)). To check MANY targets in
   one deliberation, build a `claims` map once and use `reservable?` instead; that
   amortizes the pawn scan to O(pawns) total rather than O(pawns) per target."
  [world target pawn-id]
  (let [c (claimant world target)]
    (or (nil? c) (= c pawn-id))))

(defn claim
  "Add one pawn's active-job targets to a `claims` map (a no-op for an idle or
   finished pawn). Ties keep the lowest pawn-id via `(fnil min ...)`, exactly as
   `claimant` does. `claims` is a fold of this over every pawn, and a caller that
   assigns jobs mid-pass uses it to keep its map current, so the from-scratch and
   the incremental map share one rule and cannot drift."
  [claims pawn]
  (let [job (:job pawn)
        id  (:id pawn)]
    (if (active? job)
      (reduce (fn [m t] (update m t (fnil min id) id))
              claims (reserved-targets job))
      claims)))

(defn claims
  "Map of reserved-target to lowest claiming pawn-id, over every pawn's active
   job. ONE O(pawns) pass: a caller that then checks K targets against it pays
   O(pawns + K), not O(pawns) PER target. Build it once per deliberation PASS
   (sim.think/context) and extend it with `claim` after each assignment: calling
   this per pawn makes the pass quadratic in colony size. The chosen claimant is
   independent of pawn iteration order (the determinism the parallel-job path
   needs)."
  [world]
  (reduce claim {} (entity/pawns world)))

(defn reservable?
  "Claims-map twin of `can-reserve?`: true if `target` is unclaimed in the
   precomputed `claims` map (see `claims`), or already claimed by `pawn-id`. The
   batch path filters candidate targets through this after building `claims` once."
  [claims target pawn-id]
  (let [c (get claims target)]
    (or (nil? c) (= c pawn-id))))
