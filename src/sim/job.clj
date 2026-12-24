(ns sim.job
  "Job definitions and execution.

   A job is a piece of data describing what a pawn is currently doing.
   Lifecycle: :pending -> :in-progress -> (:complete | :failed).
   The pawn carries its current job in (:job pawn); when done, the slot
   is cleared back to nil by `sim.ai/advance-job-delta`.

   `advance-delta` is the per-tick step function. It returns a DELTA (inert
   sim.tick-delta ops + log entries), NOT a world, so a pawn's per-tick writes
   can be reconciled deterministically (and, later, computed in parallel over a
   fixed snapshot). A job that touches multiple entities (pickup/drop mutate the
   item AND the pawn) emits one delta whose ops apply together. Assignment
   (`assign`) still threads a world: it is deliberation, not execution.

   New job types are added by `defmethod advance-delta :their-type`."
  ;; `deliver` deliberately shadows clojure.core/deliver (the promise fn, unused
  ;; here): the construction job reads as (job/deliver item bp), matching the
  ;; plain-verb constructors (go-to, haul, eat).
  (:refer-clojure :exclude [deliver])
  (:require
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.log         :as log]
   [sim.mood        :as mood]
   [sim.movement    :as movement]
   [sim.pathfinding :as pathfinding]
   [sim.regions     :as regions]
   [sim.research    :as research]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.rng         :as rng]
   [sim.roof        :as roof]
   [sim.schedule    :as schedule]
   [sim.skill       :as skill]
   [sim.tick-delta  :as td]
   [sim.tile        :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Constructors
;; ---------------------------------------------------------------------------

(defn go-to
  "A job that walks the pawn to `target` along an A* path."
  [target]
  {:type       :go-to
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :target     target
   :path       nil
   :path-index 0})

(defn haul
  "A job that picks up `item-id` and brings it to `destination`."
  [item-id destination]
  {:type        :haul
   :state       :pending
   :priority    :normal
   :source      :auto-assigned
   :item-id     item-id
   :destination destination
   :phase       :go-to-item    ; :go-to-item | :pickup | :go-to-dest | :drop
   :path        nil
   :path-index  0})

(defn eat
  "A job that walks the pawn to food item `food-id`, takes a meal's worth of it and eats
   that, refilling the pawn's :food need. Uses :item-id (like haul) so reservations cover
   it, until the meal is in hand: then the rest of the stack is anybody's again."
  [food-id]
  {:type       :eat
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :item-id    food-id
   :phase      :go-to-food    ; :go-to-food | :pickup | :consume
   :ticks      0
   :path       nil
   :path-index 0})

(defn deliver
  "A job that picks up material item `item-id` and DELIVERS it into blueprint
   `blueprint-id`, tallying it on the blueprint's :delivered (rather than dropping
   it on the ground like :haul). A near-clone of :haul reusing :item-id, so the
   carried material is reserved for free; its terminal :deposit phase mirrors
   :eat's :consume (it consumes the item into the target)."
  [item-id blueprint-id]
  {:type         :deliver
   :state        :pending
   :priority     :normal
   :source       :auto-assigned
   :item-id      item-id
   :blueprint-id blueprint-id
   :phase        :go-to-item    ; :go-to-item | :pickup | :go-to-dest | :deposit
   :path         nil
   :path-index   0})

(defn construct
  "A job to BUILD a ready blueprint `blueprint-id` (its material bill already
   delivered). The pawn walks to adjacent cell `stand` (a wall promotes to a path
   blocker, so the builder must work from OUTSIDE the footprint), then accumulates
   construction work until the blueprint promotes into its built form."
  [blueprint-id stand]
  {:type         :construct
   :state        :pending
   :priority     :normal
   :source       :auto-assigned
   :blueprint-id blueprint-id
   :stand        stand
   :phase        :go-to-site    ; :go-to-site | :build
   :path         nil
   :path-index   0})

(defn be-downed
  "The job an incapacitated pawn holds: lie in bed `bed-id`, or with nil where it fell,
   until sim.health's capacities recover (advance self-completes then). Minted by the
   think-tree's downed reflex, or by whoever carries them to bed. Reserves the bed.
   Going down does not put anybody to sleep, hence :awake?."
  [bed-id]
  {:type     :downed
   :state    :pending
   :priority :normal
   :source   :auto-assigned
   :awake?   true
   :bed-id   bed-id})

(defn rescue
  "A job to RESCUE the downed `patient-id`: pick them up and lay them in bed `bed-id`.
   Reserves both."
  [patient-id bed-id]
  {:type       :rescue
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :patient-id patient-id
   :bed-id     bed-id
   :phase      :go-to-patient    ; :go-to-patient | :go-to-bed
   :path       nil
   :path-index 0})

(defn feed
  "A job to FEED the bedridden `patient-id`: take a meal's worth of food `food-id`, bring
   it to the cell `stand` beside them, and feed it to them. Reserves the patient, and the
   food until it is in hand."
  [patient-id food-id stand]
  {:type       :feed
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :patient-id patient-id
   :item-id    food-id
   :stand      stand
   :phase      :go-to-food    ; :go-to-food | :pickup | :go-to-patient | :feed
   :ticks      0
   :path       nil
   :path-index 0})

(defn tend
  "A job to TEND wounded pawn `patient-id`: walk to adjacent passable `stand`,
   accumulate tend work (Medicine-scaled, and it trains Medicine) and dress the
   patient's wounds one at a time, worst first: bleeding stops, healing speeds up.
   Reserves the PATIENT (one doctor per patient; the write to :health stays disjoint)."
  [patient-id stand]
  {:type          :tend
   :state         :pending
   :priority      :normal
   :source        :auto-assigned
   :patient-id    patient-id
   :stand         stand
   :phase         :go-to-patient  ; :go-to-patient | :tend
   :tend-progress 0
   :path          nil
   :path-index    0})

(defn research
  "A job to RESEARCH the colony's current node at bench `bench-id`, from the cell
   `stand` beside it. It ends after one session, so that a researcher looks up now and
   then to eat, sleep or do something more urgent. Reserves the bench."
  [bench-id stand]
  {:type       :research
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :bench-id   bench-id
   :stand      stand
   :phase      :go-to-bench    ; :go-to-bench | :work
   :ticks      0
   :path       nil
   :path-index 0})

(defn sleep
  "A job to SLEEP: walk to bed `bed-id` and lie down on it, or with no bed, lie down
   right here, until rested. Reserves the bed."
  [bed-id]
  {:type       :sleep
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :bed-id     bed-id
   :phase      (if bed-id :go-to-bed :asleep)    ; :go-to-bed | :asleep
   :path       nil
   :path-index 0})

(defn lie-up
  "A job for the wounded: lie down as a sleeper does, but stay down for as long as
   `rest/keeps-to-bed?` says, asleep or :awake?."
  [bed-id]
  (assoc (sleep bed-id) :patient? true :awake? true))

(defn chop
  "A job to FELL tree `tree-id`: walk onto its cell (a tree is passable, so the
   pawn stands ON it like :eat stands on food) and accumulate chop work on the
   TREE (so an interrupted chop never loses progress, RimWorld keeps it on the
   plant) until it is felled into wood. Reserves the tree, so one chopper per tree."
  [tree-id]
  {:type       :chop
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :tree-id    tree-id
   :phase      :go-to-tree    ; :go-to-tree | :chop
   :path       nil
   :path-index 0})

(defn mine
  "A job to MINE rock cell `cell`: walk to adjacent passable `stand` (rock is
   impassable, so the miner works from OUTSIDE the cell), accumulate mine work on
   the JOB, then break the rock into floor (:mine-floor) and a stone stack
   (:yield). Progress banks on the job; mining is uninterruptible today, so it runs
   to completion. Reserves the cell (one miner per cell)."
  [cell stand]
  {:type       :mine
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :cell       cell
   :stand      stand
   :phase      :go-to-rock    ; :go-to-rock | :mine
   :path       nil
   :path-index 0})

(def ^:const roof-work-ticks
  "Ticks of construction labor (at work-speed 1.0) to build one roof tile. Quicker
   than mining a rock (terrain :mine-work ~100): a roof is light overhead work."
  50)

(defn build-roof
  "A job to ROOF cell `cell`: walk ONTO the cell (a passable floor in an enclosed
   room), accumulate construction labor on the JOB, then set the cell's overhead
   layer to :thin. Reserves the cell (one roofer per cell). The roofing twin of
   `mine`, but the pawn stands ON the target (a floor) rather than adjacent to it
   (rock), and it writes the roof grid, not the terrain."
  [cell]
  {:type          :build-roof
   :state         :pending
   :priority      :normal
   :source        :auto-assigned
   :cell          cell
   :phase         :go-to-cell    ; :go-to-cell | :roof
   :roof-progress 0
   :path          nil
   :path-index    0})

(defn remove-roof
  "A job to STRIP the :thin roof off cell `cell` (the teardown twin of build-roof,
   used inside a No-Roof area): walk onto the cell, accumulate labor, then set its
   overhead layer back to nil (open sky). Reserves the cell."
  [cell]
  {:type          :remove-roof
   :state         :pending
   :priority      :normal
   :source        :auto-assigned
   :cell          cell
   :phase         :go-to-cell    ; :go-to-cell | :unroof
   :roof-progress 0
   :path          nil
   :path-index    0})

;; ---------------------------------------------------------------------------
;; Assignment, the ONE path every job assignment routes through (player
;; click, REPL helper, future auto-assignment), so the set-job + log side
;; effects can't drift apart between callers.
;; ---------------------------------------------------------------------------

(def forced-by-player
  "Override map stamping a job as a forced player order (vs auto-assignment).
   Merge it onto a job when assigning from a player command."
  {:priority :forced :source :player})

(defn- assigned-entry
  "Build the :job/assigned log entry from a job map. Type-specific fields
   (:target, :item, :destination) are included when present, so new job types
   log sensibly without touching this."
  [pawn-id job]
  (cond-> {:type     :job/assigned
           :pawn     pawn-id
           :job      (:type job)
           :priority (:priority job)
           :source   (:source job)}
    (:target job)      (assoc :target      (:target job))
    (:item-id job)     (assoc :item        (:item-id job))
    (:destination job) (assoc :destination (:destination job))))

(defn- prime-path
  "Compute a :go-to job's A* path at assignment time, so the route lives in
   world state immediately — drawn by the path overlay the instant the order
   is given, even while the sim is PAUSED (no tick has run yet), and followed
   with no one-tick delay on resume. Computed from the pawn's current pos, which
   is identical to where walk-toward would start on the next tick, so the route
   is unchanged — only its timing moves earlier.

   No-op for non-:go-to jobs (haul recomputes its path per phase via next-phase,
   so priming there would be wrong) or when a path is already set. walk-toward's
   lazy `(nil? path)` branch stays the replanning fallback (future dynamic
   obstacles nil the path to force a free recompute)."
  [world pawn-id]
  (let [{:keys [job pos]} (entity/entity world pawn-id)]
    (if (and (= :go-to (:type job)) (nil? (:path job)))
      (if-let [path (pathfinding/find-path world pos (:target job))]
        (entity/update-entity world pawn-id assoc-in [:job :path] path)
        world)
      world)))

(defn assign
  "Assign `job` to pawn `pawn-id` and log a :job/assigned entry. Pure:
   world -> world. `overrides` (optional) is merged onto the job — pass
   `forced-by-player` for player orders. A :go-to job's A* path is primed here
   (see `prime-path`) so the route shows immediately, even paused. Every
   assignment goes through here.

   Reservation gate: an AUTO (non-forced) job whose reserved targets are already
   claimed by another pawn is refused — logged as :job/blocked, world otherwise
   unchanged. Forced player orders override (player is boss). go-to reserves
   nothing, so it is never blocked. See sim.reservation."
  ([world pawn-id job] (assign world pawn-id job nil))
  ([world pawn-id job overrides]
   (let [job     (merge job overrides)
         forced? (= :forced (:priority job))
         blocked (when-not forced?
                   (seq (remove #(reservation/can-reserve? world % pawn-id)
                                (reservation/reserved-targets job))))]
     (if blocked
       (log/append world {:type     :job/blocked
                          :pawn     pawn-id
                          :job      (:type job)
                          :reserved (vec blocked)})
       (-> world
           (entity/update-entity pawn-id assoc :job job)
           (prime-path pawn-id)
           (log/append (assigned-entry pawn-id job)))))))

;; ---------------------------------------------------------------------------
;; State predicates
;; ---------------------------------------------------------------------------

(defn complete? [job] (= :complete (:state job)))
(defn failed?   [job] (= :failed   (:state job)))
(defn done?     [job] (or (complete? job) (failed? job)))

;; ---------------------------------------------------------------------------
;; Internal helpers: each returns a DELTA (sim.tick-delta {:ops :log}). The
;; defmethods compose them with td/cat-delta. Reads come off the snapshot
;; pawn/world; writes are inert ops the reconcile applies.
;; ---------------------------------------------------------------------------

(defn- mark-state-delta
  "Delta transitioning the pawn's job to `new-state`, auto-logging terminal states
   so every defmethod gets :job/complete and :job/failed for free. Reads the job
   type off the snapshot `pawn` (it never changes mid-job)."
  [pawn new-state]
  (let [pid      (:id pawn)
        job-type (get-in pawn [:job :type])
        ops      [(td/assoc-in-op pid [:job :state] new-state)]]
    (case new-state
      :complete {:ops ops :log [{:type :job/complete :pawn pid :job job-type}]}
      :failed   {:ops ops :log [{:type :job/failed   :pawn pid :job job-type}]}
      {:ops ops :log []})))

(defn- next-phase-delta
  "Delta moving a multi-phase job to `phase`, clearing the path (so it gets
   recomputed) and any in-flight glide. The :move is already nil on arrival;
   clearing it here is defensive against a force-changed phase."
  [pid phase]
  (td/delta [(td/assoc-in-op pid [:job :phase] phase)
             (td/assoc-in-op pid [:job :path] nil)
             (td/assoc-in-op pid [:job :path-index] 0)
             (td/assoc-in-op pid [:job :move] nil)]))

(defn- mark-in-progress-delta
  "Delta flipping the pawn's job to :state :in-progress, but ONLY when it isn't
   already: a walking pawn calls advance every tick, and re-stamping an unchanged
   :state would path-copy :entities for a no-op write (the most frequent per-tick
   allocation at scale). Empty delta when already in progress."
  [pawn]
  (if (= :in-progress (get-in pawn [:job :state]))
    td/empty-delta
    (td/delta [(td/assoc-in-op (:id pawn) [:job :state] :in-progress)])))

(defn- drop-carried-delta
  "Delta returning a carried item to the ground at the pawn's cell (clear the
   pawn's :carrying, restore the item's :pos + :carried-by) with a :job/drop log.
   Empty if not carrying; a bare slot-clear if the carried item is already gone.
   Used on a FAILED transition so a haul/deliver that fails AFTER pickup never
   leaks (loses) the carried material. Reads the snapshot world for item existence."
  [world pawn]
  (let [pid     (:id pawn)
        item-id (:carrying pawn)]
    (cond
      (nil? item-id)                       td/empty-delta
      (nil? (entity/entity world item-id)) (td/delta [(td/update-op pid {:carrying nil})])
      :else
      {:ops [(td/update-op pid {:carrying nil})
             (td/update-op item-id {:carried-by nil :pos (:pos pawn)})]
       :log [{:type :job/drop :pawn pid :item item-id :at (:pos pawn)}]})))

(defn- fail-carrying-delta
  "Delta dropping any carried item, then marking the job :failed: the fail
   transition for any job that may be carrying (haul, deliver), so failure is
   leak-free. Log order is [drop failed]."
  [world pawn]
  (td/cat-delta (drop-carried-delta world pawn)
                (mark-state-delta pawn :failed)))

(defn- chebyshev ^long [[ax ay] [bx by]]
  (max (Math/abs (- (long ax) (long bx)))
       (Math/abs (- (long ay) (long by)))))

(defn- footprint-occupied?
  "Is any pawn standing on building `b`'s footprint? The construct builder stands
   ADJACENT, so this catches OTHER pawns (a deliverer mid-deposit, a passer-by, the
   ghost cell is passable) that a promotion would otherwise seal inside the wall."
  [world b]
  (let [cells (set (entity/footprint b))]
    (boolean (some #(cells (:pos %)) (entity/pawns world)))))

(defn- yield-ops
  "Add-ops dropping a felled tree's wood as STACKS on the tree's cell. For each
   material in the def's :yield, ONE item stack of round(units * :growth) (min 1 so
   a sapling still drops something), so the wood is hauled/delivered in a single
   trip (a stack), not unit-by-unit. The new items are id-less, so they mint
   deterministically when the reconcile applies the ops in id order. Yield scaling
   by :growth is the sustainability incentive: felling saplings wastes."
  [tree]
  (let [growth (double (:growth tree 1.0))
        pos    (:pos tree)
        yield  (:yield (defs/thing (:def tree)) {})]
    (into []
          (map (fn [[material base]]
                 (let [n (max 1 (long (Math/round (* (double base) growth))))]
                   (td/add-op (entity/make-item material pos n)))))
          yield)))

(defn- mine-yield-ops
  "Add-ops dropping a mined rock's stone as a stack on the now-open `cell`. Reads
   the rock terrain def's :yield (material -> units); one stack per material. The
   items are id-less, minted in id order when the reconcile applies the ops."
  [cell tdef]
  (into []
        (map (fn [[material n]] (td/add-op (entity/make-item material cell (long n)))))
        (:yield tdef {})))

;; ---------------------------------------------------------------------------
;; advance-delta: the public dispatch. (world, pawn) -> delta. Each method reads
;; the snapshot world/pawn and returns the pawn's writes for this tick as inert
;; sim.tick-delta ops; sim.tick-delta/reconcile applies them ascending-by-id.
;; ---------------------------------------------------------------------------

(defmulti advance-delta
  (fn [_world pawn] (get-in pawn [:job :type])))

(defmethod advance-delta :default
  [_world _pawn]
  td/empty-delta)

(defmethod advance-delta :go-to
  [world pawn]
  (let [job (:job pawn)]
    (if (done? job)
      td/empty-delta
      (let [[result d] (movement/walk-toward world pawn (:target job))]
        (case result
          :arrived (td/cat-delta d (mark-state-delta pawn :complete))
          :failed  (td/cat-delta d (mark-state-delta pawn :failed))
          :walking (td/cat-delta d (mark-in-progress-delta pawn)))))))

(defmethod advance-delta :haul
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        item-id (:item-id job)
        item    (entity/entity world item-id)]
    (cond
      (done? job) td/empty-delta

      ;; The item disappeared (eaten? despawned?): fail, dropping anything carried.
      (nil? item)
      (fail-carrying-delta world pawn)

      :else
      (case (:phase job)
        :go-to-item
        ;; Item could have been picked up by someone else (Layer 3): fail.
        (if (and (:carried-by item) (not= (:carried-by item) pid))
          (mark-state-delta pawn :failed)
          (let [[result d] (movement/walk-toward world pawn (:pos item))]
            (case result
              :arrived (td/cat-delta d (next-phase-delta pid :pickup))
              :failed  (td/cat-delta d (mark-state-delta pawn :failed))
              :walking (td/cat-delta d (mark-in-progress-delta pawn)))))

        :pickup
        ;; Reservation guard: if another pawn holds the claim (the same-tick race
        ;; where two pawns reach :pickup together), this one loses and fails rather
        ;; than double-grabbing. The lone hauler is its own claimant, so the normal
        ;; path is unaffected. Execution-time half of "reserve what you'll write":
        ;; it keeps pawn writes disjoint.
        (if-not (reservation/can-reserve? world item-id pid)
          (mark-state-delta pawn :failed)
          (td/cat-delta
           {:ops [(td/update-op pid {:carrying item-id})
                  (td/update-op item-id {:carried-by pid :pos nil})]
            :log [{:type     :job/pickup
                   :pawn     pid
                   :item     item-id
                   :material (:material item)
                   :at       (:pos item)}]}
           (next-phase-delta pid :go-to-dest)))

        :go-to-dest
        (let [[result d] (movement/walk-toward world pawn (:destination job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :drop))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking d))

        :drop
        (let [drop-pos (:pos pawn)]
          (td/cat-delta
           {:ops [(td/update-op pid {:carrying nil})
                  (td/update-op item-id {:carried-by nil :pos drop-pos})]
            :log [{:type     :job/drop
                   :pawn     pid
                   :item     item-id
                   :material (:material item)
                   :at       drop-pos}]}
           (mark-state-delta pawn :complete)))))))

;; ---------------------------------------------------------------------------
;; Food. Eating and feeding differ only in whose mouth it is: both walk to a stack, take
;; one meal's worth into their hands, and use it up over the time a meal takes.
;; ---------------------------------------------------------------------------

(def ^:const ^:private meal-ticks 250)       ; about 12 minutes on the colony's clock
(def ^:const ^:private feeding-ticks 375)    ; feeding somebody takes half as long again
(def ^:const ^:private most-at-once 20)      ; units of food in one meal, however small

(defn nutrition
  "How much of a full stomach one unit of `food` fills, 0..1."
  ^double [food]
  (double (:nutrition (defs/thing (:def food)) 1.0)))

(defn- food-level ^double [pawn]
  (double (get-in pawn [:needs :food] 1.0)))

(defn edible?
  "Is `item` food on the ground that `pawn` can reach, and that nobody else is after?
   `claims` is `reservation/claims`."
  [world claims pawn item]
  (and (= :food (:material item))
       (:pos item)
       (reservation/reservable? claims (:id item) (:id pawn))
       (regions/reachable? world (:pos pawn) (:pos item))))

(defn- helping
  "How many units of `food` make a meal for `eater`: what fills them up, at least one."
  [eater food]
  (-> (Math/round (/ (- 1.0 (food-level eater)) (nutrition food)))
      (max 1)
      (min (long most-at-once))))

(defn- fetch-food-delta
  "The first two phases of :eat and :feed: walk to the food, then take a helping for
   `eater` and go on to `next-phase`. The job forgets the stack once the helping is in
   hand, which frees the rest of it for others."
  [world pawn eater next-phase]
  (let [pid  (:id pawn)
        food (entity/entity world (:item-id (:job pawn)))]
    (cond
      ;; Eaten, or carried off, by someone else.
      (nil? (:pos food))
      (mark-state-delta pawn :failed)

      (= :go-to-food (:phase (:job pawn)))
      (let [[result d] (movement/walk-toward world pawn (:pos food))]
        (case result
          :arrived (td/cat-delta d (next-phase-delta pid :pickup))
          :failed  (td/cat-delta d (mark-state-delta pawn :failed))
          :walking (td/cat-delta d (mark-in-progress-delta pawn))))

      ;; :pickup, with the same same-tick reservation guard as :haul.
      (not (reservation/can-reserve? world (:id food) pid))
      (mark-state-delta pawn :failed)

      :else
      (td/cat-delta
       (td/delta [(td/take-op pid (:id food) (helping eater food))
                  (td/assoc-in-op pid [:job :item-id] nil)])
       (next-phase-delta pid next-phase)))))

(defn- eat-up-delta
  "`eater` eats what `pawn` (themself, or whoever feeds them) holds, over `ticks` ticks."
  [world pawn eater ticks]
  (let [pid  (:id pawn)
        food (entity/entity world (:carrying pawn))
        done (inc (long (:ticks (:job pawn) 0)))]
    (cond
      (nil? food)            (mark-state-delta pawn :failed)
      (< done (long ticks))  (td/delta [(td/assoc-in-op pid [:job :ticks] done)])
      :else
      (td/cat-delta
       ;; There are no tables yet. Somebody fed lying down does not miss one.
       {:ops (cond-> [(td/assoc-in-op (:id eater) [:needs :food]
                                      (min 1.0 (+ (food-level eater)
                                                  (* (nutrition food) (long (:count food 1))))))
                      (td/update-op pid {:carrying nil})
                      (td/remove-op (:id food))]
               (= pid (:id eater))
               (conj (td/assoc-in-op pid [:thoughts]
                                     (mood/add-thought (:thoughts pawn) :ate-without-table))))
        :log [(cond-> {:type     :job/eat
                       :pawn     (:id eater)
                       :item     (:id food)
                       :material (:material food)
                       :count    (:count food 1)
                       :at       (:pos eater)}
                (not= pid (:id eater)) (assoc :fed-by pid))]}
       (mark-state-delta pawn :complete)))))

(defmethod advance-delta :eat
  [world pawn]
  (cond
    (done? (:job pawn))                td/empty-delta
    (= :consume (:phase (:job pawn)))  (eat-up-delta world pawn pawn meal-ticks)
    :else                              (fetch-food-delta world pawn pawn :consume)))

(defmethod advance-delta :feed
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        patient (entity/entity world (:patient-id job))]
    (cond
      (done? job) td/empty-delta

      ;; Dead, or up and about: the food stays where it is.
      (not (and patient (rest/bedridden? patient)))
      (fail-carrying-delta world pawn)

      :else
      (case (:phase job)
        (:go-to-food :pickup)
        (fetch-food-delta world pawn patient :go-to-patient)

        :go-to-patient
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :feed))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking d))

        ;; Somebody carried them to another bed meanwhile: go and look again.
        :feed
        (if (> (chebyshev (:pos pawn) (:pos patient)) 1)
          (fail-carrying-delta world pawn)
          (eat-up-delta world pawn patient feeding-ticks))))))

(defmethod advance-delta :deliver
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        item-id (:item-id job)
        bp-id   (:blueprint-id job)
        item    (entity/entity world item-id)
        bp      (entity/entity world bp-id)]
    (cond
      (done? job) td/empty-delta

      ;; The material vanished, or the blueprint was cancelled / already built by
      ;; someone else (now :built, not a blueprint): fail, dropping any carried
      ;; material so it is not lost.
      (or (nil? item) (nil? bp) (not (entity/blueprint? bp)))
      (fail-carrying-delta world pawn)

      :else
      (case (:phase job)
        :go-to-item
        ;; Someone else grabbed the item first (a Layer 3 race): fail.
        (if (and (:carried-by item) (not= (:carried-by item) pid))
          (mark-state-delta pawn :failed)
          (let [[result d] (movement/walk-toward world pawn (:pos item))]
            (case result
              :arrived (td/cat-delta d (next-phase-delta pid :pickup))
              :failed  (td/cat-delta d (mark-state-delta pawn :failed))
              :walking (td/cat-delta d (mark-in-progress-delta pawn)))))

        :pickup
        ;; Same-tick reservation guard as :haul: the loser fails rather than
        ;; double-grab.
        (if-not (reservation/can-reserve? world item-id pid)
          (mark-state-delta pawn :failed)
          (td/cat-delta
           {:ops [(td/update-op pid {:carrying item-id})
                  (td/update-op item-id {:carried-by pid :pos nil})]
            :log [{:type     :job/pickup
                   :pawn     pid
                   :item     item-id
                   :material (:material item)
                   :at       (:pos item)}]}
           (next-phase-delta pid :go-to-dest)))

        :go-to-dest
        ;; Walk to the blueprint's origin cell (passable while ghosted).
        (let [[result d] (movement/walk-toward world pawn (:pos bp))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :deposit))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking d))

        :deposit
        ;; Consume the carried material STACK into the blueprint: remove the item
        ;; and bump the blueprint's :delivered tally for that material by the whole
        ;; stack :count, via the COMMUTATIVE :tally verb (the one un-reserved multi-
        ;; writer field), so a future parallel reconcile merges concurrent deposits
        ;; with no lost update. Depositing the stack is what lets one trip fill a
        ;; wall; an over-deliver (stack > the outstanding bill) just lands :delivered
        ;; above :cost, and material-needs floors the remainder at 0.
        (td/cat-delta
         {:ops [(td/update-op pid {:carrying nil})
                (td/remove-op item-id)
                (td/tally-op bp-id [:delivered (:material item)] (long (:count item 1)))]
          :log [{:type      :job/deliver
                 :pawn      pid
                 :item      item-id
                 :material  (:material item)
                 :blueprint bp-id
                 :at        (:pos bp)}]}
         (mark-state-delta pawn :complete))))))

(defn- work-xp-delta
  "Delta for one work tick of skill xp in the skill governing `work-type` (empty
   when the work is ungoverned or the pawn carries no entry for the skill, e.g. a
   bare template pawn). A level-up logs :skill/level-up, and leveling a PASSION
   skill adds the :passion-leveled mood thought: doing what you love feels good.
   Self-writes only (the working pawn), so the parallel disjoint-write invariant
   holds."
  [pawn work-type]
  (let [sk (skill/governing work-type)
        {:keys [skills leveled? passion]} (when sk (skill/gain-xp (:skills pawn) sk))
        pid (:id pawn)]
    (cond
      (nil? skills) td/empty-delta

      leveled?
      {:ops (cond-> [(td/assoc-in-op pid [:skills] skills)]
              (not= :none passion)
              (conj (td/assoc-in-op pid [:thoughts]
                                    (mood/add-thought (:thoughts pawn) :passion-leveled))))
       :log [{:type  :skill/level-up
              :pawn  pid
              :skill sk
              :level (get-in skills [sk :level])}]}

      :else
      (td/delta [(td/assoc-in-op pid [:skills] skills)]))))

(defmethod advance-delta :construct
  [world pawn]
  (let [job   (:job pawn)
        pid   (:id pawn)
        bp-id (:blueprint-id job)
        bp    (entity/entity world bp-id)]
    (cond
      (done? job) td/empty-delta

      ;; Cancelled, or already built by someone else (its id is gone): fail.
      (or (nil? bp) (not (entity/blueprint? bp)))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-site
        ;; Walk to the adjacent standing cell (NOT onto the footprint: a wall
        ;; promotes to a blocker and would seal the builder inside it).
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :build))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :build
        ;; Accumulate one tick of work; on reaching the def's :work-to-build,
        ;; PROMOTE the blueprint via remove + add (entity/promote-blueprint reuses
        ;; the id, honored by add-entity, so the tick mints nothing yet
        ;; disj-then-conj still changes the (:kinds :building) set so the pathgrid
        ;; memo rebuilds and the finished wall blocks paths). remove-before-add is
        ;; the ops vector order.
        (let [work-to (long (:work-to-build (defs/thing (:def bp)) 1))
              ;; one tick of work scaled by the builder's work speed (trait offsets
              ;; x construction-skill level factor; 1.0 for a bare pawn, so the
              ;; tick count is unchanged); a skilled hard-worker accumulates
              ;; faster. :work-done becomes a double accumulator. Every work tick
              ;; also grants construction xp (work-xp-delta).
              done    (+ (double (:work-done bp 0)) (skill/work-speed pawn :build))]
          (td/cat-delta
           (work-xp-delta pawn :build)
           (cond
             (< done work-to)
             (td/delta [(td/update-op bp-id {:work-done done})])

             ;; Work is done, but a pawn stands on the footprint: hold at the cap
             ;; and re-poll next tick rather than seal it inside the new wall.
             (footprint-occupied? world bp)
             (td/delta [(td/update-op bp-id {:work-done work-to})])

             :else
             (td/cat-delta
              {:ops [(td/remove-op bp-id)
                     (td/add-op (entity/promote-blueprint bp))]
               :log [{:type      :job/built
                      :pawn      pid
                      :blueprint bp-id
                      :building  (:def bp)
                      :at        (:pos bp)}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :chop
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        tree-id (:tree-id job)
        tree    (entity/entity world tree-id)]
    (cond
      (done? job) td/empty-delta

      ;; Tree gone (already felled), or the player cancelled the chop designation
      ;; (:chop? cleared): stop cleanly. A chopper carries nothing, so a plain fail
      ;; suffices (no drop-carried).
      (or (nil? tree) (not (:chop? tree)))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-tree
        ;; Walk onto the tree's cell (passable), exactly like :eat walks to food.
        (let [[result d] (movement/walk-toward world pawn (:pos tree))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :chop))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :chop
        ;; Accumulate one tick of chop labor on the TREE (scaled by the pawn's work
        ;; speed); at :work-to-chop, FELL it: remove the tree and drop its wood
        ;; (yield-ops, scaled by :growth). Progress lives on the reserved tree, so a
        ;; mid-chop interruption (hunger) resumes where it left off.
        (let [work-to (long (:work-to-chop (defs/thing (:def tree)) 1))
              done    (+ (double (:chop-progress tree 0)) (skill/work-speed pawn :chop))]
          (td/cat-delta
           (work-xp-delta pawn :chop)
           (if (< done work-to)
             (td/delta [(td/update-op tree-id {:chop-progress done})])
             (td/cat-delta
              {:ops (into [(td/remove-op tree-id)] (yield-ops tree))
               :log [{:type  :job/chopped
                      :pawn  pid
                      :tree  tree-id
                      :at    (:pos tree)
                      :yield (:yield (defs/thing (:def tree)) {})}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :mine
  [world pawn]
  (let [job   (:job pawn)
        pid   (:id pawn)
        cell  (:cell job)
        [cx cy] cell
        grid  (:grid world)
        terr  (tile/tile-at grid cx cy)]
    (cond
      (done? job) td/empty-delta

      ;; The cell was de-designated (player cancel) or is already broken to floor
      ;; (mined out): stop. A miner carries nothing, so a plain fail suffices.
      (or (not (contains? (:mine-cells world) cell))
          (tile/passable? terr))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-rock
        ;; Walk to the adjacent standing cell (rock is impassable, so NOT onto it).
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :mine))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :mine
        ;; Accumulate one tick of mine labor on the JOB (scaled by work speed); at
        ;; :mine-work, BREAK the rock: set the cell to :mine-floor, drop its stone
        ;; (:yield), and clear it from :mine-cells. The set-terrain op makes a new
        ;; grid, so the pathgrid/region memos rebuild and the opened cell is pathable.
        (let [tdef    (defs/terrain terr)
              work-to (long (:mine-work tdef 100))
              done    (+ (double (:mine-progress job 0)) (skill/work-speed pawn :mine))
              floor   (:mine-floor tdef :gravel)]
          (td/cat-delta
           (work-xp-delta pawn :mine)
           (if (< done work-to)
             (td/delta [(td/assoc-in-op pid [:job :mine-progress] done)])
             (td/cat-delta
              {:ops (into [(td/set-terrain-op cell floor)
                           (td/disj-world-op [:mine-cells] cell)
                           (research/deed-op :rock-mined pid)]
                          (mine-yield-ops cell tdef))
               :log [{:type  :job/mined
                      :pawn  pid
                      :cell  cell
                      :floor floor
                      :yield (:yield tdef {})}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :build-roof
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        cell    (:cell job)
        [cx cy] cell]
    (cond
      (done? job) td/empty-delta

      ;; Already roofed (another pawn finished it, or auto-roof changed): stop. A
      ;; roofer carries nothing, so a plain fail suffices and frees the reservation.
      (roof/roofed? world cx cy)
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-cell
        ;; Walk ONTO the target cell (a passable floor in the enclosed room).
        (let [[result d] (movement/walk-toward world pawn cell)]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :roof))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :roof
        ;; Accumulate one tick of construction labor on the JOB (scaled by work
        ;; speed); at roof-work-ticks, set the cell's overhead layer to :thin. The
        ;; set-roof op makes a new roof grid, so the roof-plan memo rebuilds and the
        ;; cell drops out of the pending set (it is now indoors).
        (let [done (+ (double (:roof-progress job 0)) (skill/work-speed pawn :build))]
          (td/cat-delta
           (work-xp-delta pawn :build)
           (if (< done roof-work-ticks)
             (td/delta [(td/assoc-in-op pid [:job :roof-progress] done)])
             (td/cat-delta
              {:ops [(td/set-roof-op cell :thin)]
               :log [{:type :job/roofed :pawn pid :cell cell}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :remove-roof
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        cell    (:cell job)
        [cx cy] cell]
    (cond
      (done? job) td/empty-delta

      ;; The roof is already gone (someone tore it down, or it was never thin):
      ;; nothing to do. A plain fail frees the reservation.
      (not= :thin (roof/roof-at (:roof-grid world) cx cy))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-cell
        (let [[result d] (movement/walk-toward world pawn cell)]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :unroof))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :unroof
        (let [done (+ (double (:roof-progress job 0)) (skill/work-speed pawn :build))]
          (td/cat-delta
           (work-xp-delta pawn :build)
           (if (< done roof-work-ticks)
             (td/delta [(td/assoc-in-op pid [:job :roof-progress] done)])
             (td/cat-delta
              {:ops [(td/set-roof-op cell nil)]
               :log [{:type :job/unroofed :pawn pid :cell cell}]}
              (mark-state-delta pawn :complete)))))))))

(def ^:private sleep-thoughts #{:slept-on-ground :slept-outside})

(defn- remember-night-ops
  "Once `pawn` has lain in `bed` (nil: on the ground) long enough to call it a night, the
   memory of it, in place of the last one. Renewed every hour, so that however they come to
   get up it is fresh."
  [world pawn bed]
  (let [pid   (:id pawn)
        clock (long (:clock world))
        due   (:remember-at (:job pawn))]
    (cond
      (nil? due)
      [(td/assoc-in-op pid [:job :remember-at] (rest/night-from world pawn))]

      (>= clock (long due))
      [(td/assoc-in-op pid [:job :remember-at] (+ clock (long calendar/ticks-per-hour)))
       (td/assoc-in-op pid [:thoughts]
                       (cond-> (into [] (remove (comp sleep-thoughts :def)) (:thoughts pawn))
                         (nil? bed)                        (mood/add-thought :slept-on-ground)
                         (rest/outside? world (:pos pawn)) (mood/add-thought :slept-outside)))])))

(defn- lie-delta
  "One rare tick of lying in `bed` (nil: on the ground), with `lain` from
   `rest/after-rare-tick`. Waiting awake on the bare ground is no night, so it leaves no
   memory of one."
  [world pawn bed lain]
  (td/cat-delta
   (td/delta (into [(td/assoc-in-op (:id pawn) [:needs :rest] (:rest lain))
                    (td/assoc-in-op (:id pawn) [:job :awake?] (:awake? lain))]
                   (when (or bed (rest/asleep? pawn))
                     (remember-night-ops world pawn bed))))
   (mark-in-progress-delta pawn)))

(defn- rare-due? [world pawn]
  (schedule/due? (long (:clock world)) (long (:rare schedule/bands)) (:id pawn)))

(defmethod advance-delta :downed
  [world pawn]
  ;; Lie where you fell, or where they put you. Self-completes the moment capacities
  ;; recover, so the pawn redeliberates back into normal life. In a bed they sleep as
  ;; anybody does; on the bare ground only once they have no rest left at all
  ;; (sim.simulation/collapse-system).
  (let [bed (some->> (:bed-id (:job pawn)) (entity/entity world))]
    (cond
      (done? (:job pawn))            td/empty-delta
      (not (health/downed? pawn))    (mark-state-delta pawn :complete)
      (and (or (rest/bed? bed) (rest/asleep? pawn))
           (rare-due? world pawn))   (lie-delta world pawn bed (rest/after-rare-tick pawn bed))
      :else                          (mark-in-progress-delta pawn))))

(defmethod advance-delta :rescue
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        patient (entity/entity world (:patient-id job))
        bed     (entity/entity world (:bed-id job))]
    (cond
      (done? job) td/empty-delta

      ;; Dead, on their feet again, or the bed is gone: put them down.
      (not (and patient (health/downed? patient) (rest/bed? bed)))
      (fail-carrying-delta world pawn)

      :else
      (case (:phase job)
        :go-to-patient
        (let [[result d] (movement/walk-toward world pawn (:pos patient))]
          (case result
            :arrived (td/cat-delta
                      d
                      {:ops [(td/update-op pid {:carrying (:id patient)})
                             (td/update-op (:id patient) {:carried-by pid})]
                       :log [{:type :job/lifted :pawn pid :patient (:id patient)}]}
                      (next-phase-delta pid :go-to-bed))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        ;; Unlike an item, somebody carried keeps a :pos, one tick behind the carrier's:
        ;; everything that asks where a colonist is still gets an answer.
        :go-to-bed
        (let [[result d] (movement/walk-toward world pawn (:pos bed))]
          (case result
            :arrived (td/cat-delta
                      d
                      {:ops [(td/update-op pid {:carrying nil})
                             (td/update-op (:id patient) {:carried-by nil
                                                          :pos        (:pos bed)
                                                          :own-bed    (:id bed)
                                                          :job        (be-downed (:id bed))})]
                       :log [{:type :job/rescued :pawn pid :patient (:id patient) :bed (:id bed)}]}
                      (mark-state-delta pawn :complete))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking (if (= (:pos patient) (:pos pawn))
                       d
                       (td/cat-delta d (td/delta [(td/update-op (:id patient)
                                                                {:pos (:pos pawn)})])))))))))

(def ^:const tend-work-ticks
  "Ticks of tend labor (Medicine work-speed scaled) to dress ONE wound: about a quarter of
   an hour on the colony's clock, as in RimWorld."
  300)

(def ^:const tend-xp-every
  "Dressing a wound trains Medicine once per this many ticks of labor, so 25 times: what
   RimWorld gives for a treatment without medicine."
  12)

(defn- tend-quality
  "This treatment's quality, its luck seeded by who treats whom and when."
  [world doctor patient]
  (let [[roll _] (rng/next-double (rng/derive-seed (:rng-seed world 0) (:clock world 0)
                                                   (:id doctor) (:id patient)))]
    (health/tend-quality doctor
                         (get-in doctor [:skills (skill/governing :doctor) :level])
                         roll)))

(defmethod advance-delta :tend
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        patient (entity/entity world (:patient-id job))]
    (cond
      (done? job) td/empty-delta

      ;; Patient gone (died), healed, or already tended by someone else: done.
      (or (nil? patient) (not (health/needs-tending? patient)))
      (mark-state-delta pawn :complete)

      :else
      (case (:phase job)
        :go-to-patient
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :tend))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :tend
        ;; Patient wandered out of arm's reach (they are not always downed):
        ;; fail; the giver re-issues with a fresh stand cell.
        (if (> (chebyshev (:pos pawn) (:pos patient)) 1)
          (mark-state-delta pawn :failed)
          (let [before (double (:tend-progress job 0))
                done   (+ before (skill/work-speed pawn :doctor))]
            (td/cat-delta
             (if (> (quot done tend-xp-every) (quot before tend-xp-every))
               (work-xp-delta pawn :doctor)
               td/empty-delta)
             (if (< done tend-work-ticks)
               (td/delta [(td/assoc-in-op pid [:job :tend-progress] done)])
               ;; One wound dressed. Start on the next: with none left, the check above
               ;; ends the job.
               {:ops [(td/assoc-in-op (:patient-id job) [:health]
                                      (health/tend-worst (:health patient)
                                                         (tend-quality world pawn patient)))
                      (td/assoc-in-op pid [:job :tend-progress] 0.0)]
                :log [{:type :job/tended :pawn pid :patient (:patient-id job)}]}))))))))

(def ^:const research-session-ticks
  "How long one sitting at the bench lasts, about 50 minutes on the colony's clock."
  1000)

(def ^:const research-xp-every
  "Research trains its skill on one tick in this many. Other jobs are short bursts with
   walking between; at a full day of unbroken ticks, a novice would be an expert by
   evening."
  4)

(defmethod advance-delta :research
  [world pawn]
  (let [job   (:job pawn)
        pid   (:id pawn)
        node  (research/current world)
        bench (entity/entity world (:bench-id job))]
    (cond
      (done? job) td/empty-delta

      ;; Learned, or the player stopped it: a good end. The points are in the world,
      ;; so nothing is lost, and a changed mind simply sends the work to the new node.
      (nil? node) (mark-state-delta pawn :complete)

      (not (and bench (research/bench? bench))) (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-bench
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :work))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :work
        (let [ticks (inc (long (:ticks job 0)))]
          (td/cat-delta
           (if (zero? (rem ticks (long research-xp-every)))
             (work-xp-delta pawn :research)
             td/empty-delta)
           (td/delta [(research/work-op node (skill/work-speed pawn :research))
                      (td/assoc-in-op pid [:job :ticks] ticks)])
           (if (< ticks (long research-session-ticks))
             td/empty-delta
             (mark-state-delta pawn :complete))))))))

(def ^:const wake-to-eat-below
  "A sleeper whose :food falls under this gets up to eat, if there is food they can have.
   The wounded in a bed wait to be fed, and get up only once it is gone."
  0.12)

(def ^:const too-tired-to-wake
  "Not even hunger wakes a sleeper with no more rest than this."
  0.14)

(defn- gets-up-to-eat?
  "Is `pawn`, lying down, hungry enough to get up, and is there food for them to get up for?"
  [world pawn rest-level]
  (and (if (rest/bedridden? pawn)
         (<= (food-level pawn) 0.0)
         (< (food-level pawn) (double wake-to-eat-below)))
       (> (double rest-level) (double too-tired-to-wake))
       (let [claims (reservation/claims world)]
         (some #(edible? world claims pawn %) (entity/items world)))))

(defmethod advance-delta :sleep
  [world pawn]
  (let [job (:job pawn)
        pid (:id pawn)
        bed (some->> (:bed-id job) (entity/entity world))]
    (cond
      (done? job) td/empty-delta

      ;; The bed was taken apart.
      (and (:bed-id job) (not (rest/bed? bed))) (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        ;; Onto the bed's own cell: a bed does not block, the sleeper lies on it.
        :go-to-bed
        (let [[result d] (movement/walk-toward world pawn (:pos bed))]
          (case result
            :arrived (td/cat-delta d
                                   (td/delta [(td/update-op pid {:own-bed (:id bed)})])
                                   (next-phase-delta pid :asleep))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        ;; Rest comes back on the pawn's rare tick, the one its needs decay on, so a
        ;; sleeper costs nothing on the other 124.
        :asleep
        (if-not (rare-due? world pawn)
          td/empty-delta
          (let [lain    (rest/after-rare-tick pawn bed)
                enough? (if (:patient? job)
                          (not (rest/keeps-to-bed? world pawn bed))
                          (:awake? lain))]
            (td/cat-delta
             (lie-delta world pawn bed lain)
             (if (or enough? (gets-up-to-eat? world pawn (:rest lain)))
               (td/cat-delta
                (if (or bed (:patient? job))
                  td/empty-delta
                  (td/delta [(research/deed-op :slept-on-ground pid)]))
                (mark-state-delta pawn :complete))
               td/empty-delta))))))))
