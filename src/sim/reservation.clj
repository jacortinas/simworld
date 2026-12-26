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

(defn reserved-targets
  "What a job claims (reserves): entity ids and cells. :haul, :eat and :deliver claim the
   stack they go to (:item-id) until they have taken their share of it, and :haul the cell
   it goes to as well, so that two loads never meet on one; :construct claims its
   blueprint (:blueprint-id) so two pawns never build the same site, and :deconstruct its
   building, :open its container; :chop claims its tree (:tree-id) so two pawns never fell the same tree; :research claims its bench and :sleep
   its bed; :go-to claims nothing. A :deliver does NOT claim its sites: many pawns deliver
   to one blueprint, so over-commitment is bounded by what is already on its way
   (sim.think's :deliveries), not by a reservation. New reservable job types extend this.
   Returns a seq or nil."
  [job]
  (case (:type job)
    (:eat :deliver)       (when-let [item-id (:item-id job)] [item-id])
    :haul                 (filterv some? [(:item-id job) (:destination job)])
    :construct            (when-let [bp-id (:blueprint-id job)] [bp-id])
    :deconstruct          [(:building-id job)]
    :open                 [(:container-id job)]
    :chop                 (when-let [tree-id (:tree-id job)] [tree-id])
    ;; :tend claims its PATIENT (a pawn id): one doctor per patient, and the
    ;; tend job's write to the patient's :health stays disjoint under the
    ;; parallel reconcile (reserve what you'll write).
    :tend                 (when-let [patient (:patient-id job)] [patient])
    ;; Both ends of the errand: who, and what for them. The food is claimed only until it
    ;; is in hand (the job forgets the stack then), so others can eat from the rest of it.
    :feed                 (filterv some? [(:patient-id job) (:item-id job)])
    :rescue               [(:patient-id job) (:bed-id job)]
    :downed               (when-let [bed-id (:bed-id job)] [bed-id])   ; none where they fell
    :research             (when-let [bench-id (:bench-id job)] [bench-id])
    :sleep                (when-let [bed-id (:bed-id job)] [bed-id])   ; none on bare ground
    ;; :sow / :mine / :build-roof / :remove-roof reserve their CELL ([x y], not an entity
    ;; id). claimant/claims are value-based (=), so a cell works as a target with no
    ;; special-casing -- one miner per rock cell, one roofer/unroofer per roof cell,
    ;; one sower per cell of a field.
    (:sow :mine :build-roof :remove-roof) (when-let [cell (:cell job)] [cell])
    nil))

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
