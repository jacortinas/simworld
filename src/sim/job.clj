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
   [sim.events      :as events]
   [sim.farming     :as farming]
   [sim.flora       :as flora]
   [sim.health      :as health]
   [sim.log         :as log]
   [sim.movement    :as movement]
   [sim.regions     :as regions]
   [sim.research    :as research]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]
   [sim.rng         :as rng]
   [sim.roof        :as roof]
   [sim.roof-plan   :as roof-plan]
   [sim.schedule    :as schedule]
   [sim.skill       :as skill]
   [sim.terms       :as terms]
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

(defn stroll
  "A go-to for somebody with nothing to do: unhurried, and a pause follows it."
  [target]
  (assoc (go-to target) :urgency :walk))

(defn stroll? [job] (= :walk (:urgency job)))

(defn haul
  "A job that brings as much of the stack `item-id` as `destination` has room for, and the
   pawn can carry, to that cell. Claims the cell too."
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
  "A job that takes material from the stack `item` to building sites, tallying it on each
   blueprint's :delivered rather than putting it on the ground. `sites` are visited in
   order, each {:id blueprint :count units-meant-for-it :stand cell-beside-it}."
  [item sites]
  {:type       :deliver
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :item-id    (:id item)
   :material   (:material item)
   :sites      (vec sites)
   :phase      :go-to-item    ; :go-to-item | :pickup | :go-to-dest | :deposit
   :path       nil
   :path-index 0})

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

(defn deconstruct
  "A job to TAKE DOWN the finished building `building-id`, from the cell `stand` beside it.
   The work done banks on the job, so somebody called away starts over; the building stands
   until it is done, and then part of what it cost lies in its place. Stops when the
   building is no longer marked."
  [building-id stand]
  {:type        :deconstruct
   :state       :pending
   :priority    :normal
   :source      :auto-assigned
   :building-id building-id
   :stand       stand
   :phase       :go-to-site    ; :go-to-site | :deconstruct
   :path        nil
   :path-index  0})

(defn open
  "A job to OPEN the sealed container `container-id` (a crate, a casket) from the cell `stand`
   beside it. What is in it is out once that is done (sim.finds). Stops when it is no longer
   marked."
  [container-id stand]
  {:type         :open
   :state        :pending
   :priority     :normal
   :source       :auto-assigned
   :container-id container-id
   :stand        stand
   :phase        :go-to-container    ; :go-to-container | :open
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
  "A job to FELL tree `tree-id`, or to PICK a bush, from the cell `stand` beside it. The work
   done banks on the JOB, as in RimWorld: somebody called away starts over. It stops when the
   plant is no longer marked, unless the job is `:unasked?`, for a ripe one in a field, or
   `:clears?`, for one in the way of something: that takes a bush away too. Reserves the
   plant, so one worker each."
  [tree-id stand]
  {:type       :chop
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :tree-id    tree-id
   :stand      stand
   :phase      :go-to-tree    ; :go-to-tree | :chop
   :path       nil
   :path-index 0})

(defn sow
  "A job to SOW `crop` on `cell`, from `stand` beside it or on it. The work done banks on the
   JOB, so somebody called away starts over, as in RimWorld. Reserves the cell."
  [crop cell stand]
  {:type       :sow
   :state      :pending
   :priority   :normal
   :source     :auto-assigned
   :crop       crop
   :cell       cell
   :stand      stand
   :phase      :go-to-cell    ; :go-to-cell | :sow
   :path       nil
   :path-index 0})

(defn mine
  "A job to MINE rock cell `cell`: walk to adjacent passable `stand` (rock is
   impassable, so the miner works from OUTSIDE the cell), wear it down (the work done
   stays with the rock, in the world's :mine-progress, so whoever comes next goes on
   from there), then break it into floor (:mine-floor) and perhaps some stone (:yield).
   Reserves the cell (one miner per cell)."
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
  "Ticks of construction labor (at work-speed 1.0) to put up a roof, or take one down."
  19)

(defn build-roof
  "A job to ROOF cell `cell` from `stand`, below it or beside it, and with it all of the
   3x3 around it that wants a roof (sim.roof-plan/patch). The labor adds up on the JOB.
   Reserves the cell alone: two roofers side by side may roof the same cell twice, which
   changes nothing."
  [cell stand]
  {:type          :build-roof
   :state         :pending
   :priority      :normal
   :source        :auto-assigned
   :cell          cell
   :stand         stand
   :phase         :go-to-cell    ; :go-to-cell | :roof
   :roof-progress 0
   :path          nil
   :path-index    0})

(defn remove-roof
  "A job to STRIP the :thin roof off cell `cell` from `stand` (the teardown twin of
   build-roof, used inside a No-Roof area), and off no other. Reserves the cell."
  [cell stand]
  {:type          :remove-roof
   :state         :pending
   :priority      :normal
   :source        :auto-assigned
   :cell          cell
   :stand         stand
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
   world state immediately, drawn by the path overlay the instant the order
   is given, even while the sim is PAUSED (no tick has run yet), and followed
   with no one-tick delay on resume. Computed from the pawn's :pos, which for somebody in
   the middle of a step is the cell they are entering: they finish the step first.

   No-op for non-:go-to jobs (haul recomputes its path per phase via next-phase,
   so priming there would be wrong) or when a path is already set. walk-toward's
   lazy `(nil? path)` branch stays the replanning fallback."
  [world pawn-id]
  (let [{:keys [job] :as pawn} (entity/entity world pawn-id)]
    (if (and (= :go-to (:type job)) (nil? (:path job)))
      (if-let [path (movement/plan world pawn (:target job))]
        (entity/update-entity world pawn-id assoc-in [:job :path] path)
        world)
      world)))

;; ---------------------------------------------------------------------------
;; Breaking off
;; ---------------------------------------------------------------------------

(defn interrupt
  "World in which pawn `id` is no longer doing what they were: they have put down whatever they
   carried for it, goods or a friend, and look for something else in the next pass of :choose. What
   they had reserved is free again by itself. For whoever breaks in on somebody: a blow, a fire, a
   breakdown, an order. This is the ONE way to do that (sim.written-rules-test): written out by
   hand it was a dozen times nearly the same, and once an item was left in the hands of somebody
   who did not know of it any more.

   `also` is what else is to be so on the pawn. {:strolled? false} if their next walk is not to
   wait for the pause that follows a stroll; {:idle-until tick} if they stand about until then."
  ([world id] (interrupt world id nil))
  ([world id also]
   (-> (entity/drop-carried world id)
       (entity/update-entity id merge {:job nil :idle-until nil} also))))

(defn assign
  "Assign `job` to pawn `pawn-id` and log a :job/assigned entry. Pure:
   world -> world. `overrides` (optional) is merged onto the job — pass
   `forced-by-player` for player orders. A :go-to job's A* path is primed here
   (see `prime-path`) so the route shows immediately, even paused. Every
   assignment goes through here.

   Reservation gate: an AUTO (non-forced) job whose reserved targets are already
   claimed by another pawn is refused — logged as :job/blocked, world otherwise
   unchanged. Forced player orders override (player is boss). go-to reserves
   nothing, so it is never blocked. See sim.reservation.

   It may come in the middle of another job, as an order does: whatever the pawn was carrying
   for that, goods or a patient, is put down first."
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
       (-> (entity/drop-carried world pawn-id)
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
;; What a kind of job is made of, here or in a system's file: each returns a DELTA (sim.tick-delta {:ops :log}). The
;; defmethods compose them with td/cat-delta. Reads come off the snapshot
;; pawn/world; writes are inert ops the reconcile applies.
;; ---------------------------------------------------------------------------

(defn mark-state-delta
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

(defn next-phase-delta
  "Delta moving a multi-phase job to `phase`, clearing the path so it gets recomputed."
  [pid phase]
  (td/delta [(td/assoc-in-op pid [:job :phase] phase)
             (td/assoc-in-op pid [:job :path] nil)
             (td/assoc-in-op pid [:job :path-index] 0)]))

(defn mark-in-progress-delta
  "Delta flipping the pawn's job to :state :in-progress, but ONLY when it isn't
   already: a walking pawn calls advance every tick, and re-stamping an unchanged
   :state would path-copy :entities for a no-op write (the most frequent per-tick
   allocation at scale). Empty delta when already in progress."
  [pawn]
  (if (= :in-progress (get-in pawn [:job :state]))
    td/empty-delta
    (td/delta [(td/assoc-in-op (:id pawn) [:job :state] :in-progress)])))

(defn walk-delta
  "One tick of the way of `pawn` to `target`, for a job that fails if there is none; `arrived` is
   the delta that comes on top when they are there."
  [world pawn target arrived]
  (let [[result d] (movement/walk-toward world pawn target)]
    (td/cat-delta d (case result
                      :arrived arrived
                      :failed  (mark-state-delta pawn :failed)
                      :walking (mark-in-progress-delta pawn)))))

(defn- drop-carried-delta
  "Delta putting down what the pawn carries, where they stand, with a :job/drop log.
   Empty if not carrying."
  [world pawn]
  (if-let [item-id (:carrying pawn)]
    {:ops [(td/drop-op (:id pawn))]
     :log [{:type     :job/drop
            :pawn     (:id pawn)
            :item     item-id
            :material (:material (entity/entity world item-id))
            :at       (:pos pawn)}]}
    td/empty-delta))

(defn fail-carrying-delta
  "Delta dropping any carried item, then marking the job :failed: the fail
   transition for any job that may be carrying (haul, deliver), so failure is
   leak-free. Log order is [drop failed]."
  [world pawn]
  (td/cat-delta (drop-carried-delta world pawn)
                (mark-state-delta pawn :failed)))

(defn- chebyshev ^long [[ax ay] [bx by]]
  (max (Math/abs (- (long ax) (long bx)))
       (Math/abs (- (long ay) (long by)))))

(defn- standing-on
  "The pawns on building `b`'s footprint."
  [world b]
  (let [cells (set (entity/footprint b))]
    (filter #(cells (:pos %)) (entity/pawns world))))

(defn- footprint-occupied?
  "Is any pawn standing on building `b`'s footprint? The construct builder stands
   ADJACENT, so this catches OTHER pawns (a deliverer mid-deposit, a passer-by, the
   ghost cell is passable) that a promotion would otherwise seal inside the wall."
  [world b]
  (boolean (seq (standing-on world b))))

(defn- roll
  "A seeded number in [0,1) for what `pawn` does this tick to the target at `coords`."
  [world pawn & coords]
  (first (rng/next-double (apply rng/for-game world (:clock world 0) (:id pawn) coords))))

(defn- whole
  "`x` as a whole number: up or down by `luck` (0..1), so that it comes out at `x` on
   average."
  ^long [^double x ^double luck]
  (long (Math/floor (+ x luck))))

(defn- some-of
  "`share` of `yield`, material -> units, in whole ones and without those that come to none."
  [yield share luck]
  (into {}
        (keep (fn [[material base]]
                (let [n (whole (* (double base) (double share)) luck)]
                  (when (pos? n) [material n]))))
        yield))

(defn- harvest
  "What `pawn` gets from `plant` this tick, material -> units: all of its :yield when full
   grown, down to half of it when only just ripe, and nothing before. Skilled hands get some
   more, and clumsy ones can spoil all there is on a :delicate? one. All of it by the terms of the
   game."
  [world pawn plant]
  (let [{:keys [yield delicate?]} (defs/thing (:def plant))
        skill (skill/success pawn :plants)
        share (* (max 1.0 skill) (+ 0.5 (* 0.5 (flora/ripeness plant)))
                 (double (terms/value world :harvest)))
        luck  (double (roll world pawn (:id plant)))]
    (if (or (not (flora/ripe? plant))
            (and delicate? (<= skill (double (roll world pawn (:id plant) 1)))))
      {}
      (some-of yield share luck))))

(defn- dug-out
  "What comes out of the rock at `cell` when `pawn` breaks it, material -> units: its `yield`, in one
   cell out of so many (`chance`), by the terms of the game."
  [world pawn [x y] yield chance]
  (if (< (double (roll world pawn x y)) (double chance))
    (some-of yield (terms/value world :mining) (roll world pawn x y 1))
    {}))

(defn- place-ops
  "Ops putting `units` (material -> how many) on the ground at `cell`."
  [units cell]
  (for [[material n] units]
    (td/place-op (entity/make-item material cell n) cell)))

;; ---------------------------------------------------------------------------
;; advance-delta: the public dispatch. (world, pawn) -> delta. Each method reads
;; the snapshot world/pawn and returns the pawn's writes for this tick as inert
;; sim.tick-delta ops; sim.tick-delta/reconcile applies them ascending-by-id.
;; ---------------------------------------------------------------------------

(defmulti advance-delta
  (fn [_world pawn] (get-in pawn [:job :type])))

(defmethod advance-delta :default
  ;; A job that nobody knows any more: the mod that brought it is gone from an old colony, or a
  ;; giver has a slip in it. It fails and is cleared away at once, so that whoever has it puts down
  ;; what they carry and thinks again in this very tick, and does not stand there for ever.
  [world {:keys [id job] :as pawn}]
  (if (or (nil? job) (done? job))
    td/empty-delta
    (td/cat-delta (fail-carrying-delta world pawn)
                  (td/delta [(td/update-op id {:job nil :idle-until nil})]))))

(defmethod advance-delta :go-to
  [world pawn]
  (let [job (:job pawn)]
    (if (done? job)
      td/empty-delta
      (walk-delta world pawn (:target job) (mark-state-delta pawn :complete)))))

(def ^:const ^:private carrying-capacity
  "Units somebody with two good hands carries in one go."
  75)

(defn carry-limit
  "How many units of `item` `pawn` can carry: a full stack, or less with hurt hands."
  ^long [pawn item]
  (-> (Math/round (* (double carrying-capacity) (health/capacity pawn :manipulation)))
      (min (entity/stack-limit item))
      (max 1)))

(defn fetch-delta
  "The first two phases of :haul, :deliver and whatever else brings things somewhere: walk to the stack, then take `(units item)`
   of it and go on to the next phase. The job forgets the stack once its share is in hand,
   which frees the rest of it for others."
  [world pawn units]
  (let [pid  (:id pawn)
        item (entity/entity world (:item-id (:job pawn)))]
    (cond
      ;; Gone, or in somebody else's hands.
      (nil? (:pos item))
      (mark-state-delta pawn :failed)

      (= :go-to-item (:phase (:job pawn)))
      (walk-delta world pawn (:pos item) (next-phase-delta pid :pickup))

      :else
      (let [n (min (long (units item)) (carry-limit pawn item) (long (:count item 1)))]
        ;; Reservation guard: if another pawn holds the claim (the same-tick race where two
        ;; pawns reach :pickup together), this one fails rather than double-grabbing. The
        ;; lone hauler is its own claimant. Execution-time half of "reserve what you'll
        ;; write": it keeps pawn writes disjoint.
        (if-not (and (pos? n) (reservation/can-reserve? world (:id item) pid))
          (mark-state-delta pawn :failed)
          (td/cat-delta
           {:ops [(td/take-op pid (:id item) n)
                  (td/assoc-in-op pid [:job :item-id] nil)]
            :log [{:type     :job/pickup
                   :pawn     pid
                   :item     (:id item)
                   :material (:material item)
                   :count    n
                   :at       (:pos item)}]}
           (next-phase-delta pid :go-to-dest)))))))

(defmethod advance-delta :haul
  [world pawn]
  (let [job  (:job pawn)
        dest (:destination job)]
    (if (done? job)
      td/empty-delta
      (case (:phase job)
        (:go-to-item :pickup)
        (fetch-delta world pawn #(entity/room (entity/ground world) % dest))

        :go-to-dest
        (let [[result d] (movement/walk-toward world pawn dest)]
          (case result
            :arrived (td/cat-delta d (next-phase-delta (:id pawn) :drop))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking d))

        :drop
        (td/cat-delta (drop-carried-delta world pawn)
                      (mark-state-delta pawn :complete))))))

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

(defn food?
  "Can one eat `item`?"
  [item]
  (some? (:nutrition (defs/thing (:def item)))))

(defn edible?
  "Is `item` food on the ground that `pawn` can reach, and that nobody else is after?
   `claims` is `reservation/claims`."
  [world claims pawn item]
  (and (food? item)
       (:pos item)
       (reservation/reservable? claims (:id item) (:id pawn))
       (regions/goes-to? world (:pos pawn) (:pos item))))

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
      (walk-delta world pawn (:pos food) (next-phase-delta pid :pickup))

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
        done (inc (long (:ticks (:job pawn) 0)))
        self? (= pid (:id eater))
        after (:after-eating (defs/thing (:def food)))]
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
               (or self? after)
               (conj (td/think-op (:id eater) (cond-> []
                                                self? (conj :ate-without-table)
                                                after (conj after)))))
        :log [(cond-> {:type     :job/eat
                       :pawn     (:id eater)
                       :item     (:id food)
                       :material (:material food)
                       :count    (:count food 1)
                       :at       (:pos eater)}
                (not self?) (assoc :fed-by pid))]}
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

(defn material-needs
  "What blueprint `b` still wants: material -> units (cost - delivered), positive entries
   only. Reads :cost from the def."
  [b]
  (let [delivered (:delivered b {})]
    (into {} (keep (fn [[m n]]
                     (let [r (- (long n) (long (get delivered m 0)))]
                       (when (pos? r) [m r]))))
          (:cost (defs/thing (:def b)) {}))))

(defn- wanted-at
  "How much of its share of `material` a delivery's `site` still wants: nothing once the
   blueprint is cancelled, built, or filled by somebody else."
  ^long [world material {:keys [id count]}]
  (let [b (entity/entity world id)]
    (if (and b (entity/blueprint? b))
      (min (long count) (long (get (material-needs b) material 0)))
      0)))

(defn- next-site-delta
  "Delta crossing off a deliverer's first site: on to the next one, if the load is in hand."
  [pawn]
  (let [{:keys [phase sites]} (:job pawn)]
    (td/cat-delta (td/delta [(td/assoc-in-op (:id pawn) [:job :sites] (subvec sites 1))])
                  (next-phase-delta (:id pawn) (if (= :deposit phase) :go-to-dest phase)))))

(defmethod advance-delta :deliver
  [world pawn]
  (let [{:keys [material sites phase] :as job} (:job pawn)
        pid    (:id pawn)
        site   (first sites)
        wanted (if site (wanted-at world material site) 0)]
    (cond
      (done? job)     td/empty-delta
      (nil? site)     (fail-carrying-delta world pawn)      ; nobody wants it any more
      (zero? wanted)  (next-site-delta pawn)

      :else
      (case phase
        (:go-to-item :pickup)
        (fetch-delta world pawn (fn [_] (reduce + (map #(wanted-at world material %) sites))))

        :go-to-dest
        (let [[result d] (movement/walk-toward world pawn (:stand site))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :deposit))
            :failed  (td/cat-delta d (fail-carrying-delta world pawn))
            :walking d))

        ;; Hand over what the site wants, and no more. :tally commutes (it is the one
        ;; un-reserved multi-writer field), so deposits by several pawns in one tick add up.
        :deposit
        (let [item (entity/entity world (:carrying pawn))
              have (long (:count item 0))
              n    (min wanted have)
              left (- have n)]
          (if (zero? n)
            (fail-carrying-delta world pawn)
            (td/cat-delta
             {:ops (into [(td/tally-op (:id site) [:delivered material] n)]
                         (if (pos? left)
                           [(td/update-op (:id item) {:count left})]
                           [(td/update-op pid {:carrying nil})
                            (td/remove-op (:id item))]))
              :log [{:type      :job/deliver
                     :pawn      pid
                     :item      (:id item)
                     :material  material
                     :count     n
                     :blueprint (:id site)
                     :at        (:pos (entity/entity world (:id site)))}]}
             (cond
               (zero? left)       (mark-state-delta pawn :complete)
               (next sites)       (next-site-delta pawn)
               :else              (td/cat-delta (drop-carried-delta world pawn)
                                                (mark-state-delta pawn :complete))))))))))

(defn work-xp-delta
  "Delta for one work tick of skill xp in the skill governing `work-type` (empty
   when the work is ungoverned or the pawn carries no entry for the skill, e.g. a
   bare template pawn). A level-up logs :skill/level-up.
   Self-writes only (the working pawn), so the parallel disjoint-write invariant
   holds."
  [pawn work-type]
  (let [sk (skill/governing work-type)
        {:keys [skills leveled?]} (when sk (skill/gain-xp (:skills pawn) sk))
        pid (:id pawn)]
    (cond
      (nil? skills) td/empty-delta

      leveled?
      {:ops [(td/assoc-in-op pid [:skills] skills)]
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
        bp    (entity/entity world bp-id)
        speed (skill/work-speed world pawn :build)]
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
        ;; Accumulate one tick of work, scaled by the builder's work speed; on reaching
        ;; the def's :work-to-build, PROMOTE the blueprint via remove + add
        ;; (entity/promote-blueprint reuses the id, honored by add-entity, so the tick
        ;; mints nothing yet disj-then-conj still changes the (:kinds :building) set so
        ;; the pathgrid memo rebuilds and the finished wall blocks paths).
        ;; remove-before-add is the ops vector order.
        (let [work-to (long (:work-to-build (defs/thing (:def bp)) 1))
              before  (double (:work-done bp 0))
              done    (+ before speed)
              ;; the chance to finish, spread evenly over the work
              safe    (Math/pow (min 1.0 (skill/success pawn :construction)) (/ speed (double work-to)))]
          (td/cat-delta
           (work-xp-delta pawn :build)
           (cond
             ;; Botched: all of the work is lost and about half of the material, the rest
             ;; lies beside the site.
             (and (< before work-to) (>= (double (roll world pawn bp-id)) safe))
             (let [luck (roll world pawn bp-id 1)
                   left (update-vals (:delivered bp {}) #(max 1 (whole (* 0.5 (double %)) luck)))]
               (td/cat-delta
                {:ops (into [(td/update-op bp-id {:work-done 0 :delivered {}})]
                            (place-ops left (:pos pawn)))
                 :log [{:type      :job/botched
                        :pawn      pid
                        :blueprint bp-id
                        :building  (:def bp)
                        :lost      (merge-with - (:delivered bp {}) left)
                        :at        (:pos bp)}]}
                (mark-state-delta pawn :failed)))

             (< done work-to)
             (td/delta [(td/update-op bp-id {:work-done done})])

             ;; Work is done, but a pawn stands on the footprint: hold at the cap
             ;; and re-poll next tick rather than seal it inside the new wall. Somebody
             ;; lying there may stay for days, so then there are better things to do.
             (footprint-occupied? world bp)
             (cond-> (td/delta [(td/update-op bp-id {:work-done work-to})])
               (some health/lying? (standing-on world bp))
               (td/cat-delta (mark-state-delta pawn :failed)))

             :else
             (let [built (entity/promote-blueprint bp)]
               (td/cat-delta
                {:ops (into [(td/remove-op bp-id)
                             (td/add-op built)]
                            ;; whatever fell on the site meanwhile must not end up in the wall
                            (when (:blocks-path? built)
                              (for [i     (entity/items world)
                                    :when (and (:pos i) (entity/building-covers? built (:pos i)))]
                                (td/place-op i (:pos i)))))
                 :log [{:type      :job/built
                        :pawn      pid
                        :blueprint bp-id
                        :building  (:def bp)
                        :at        (:pos bp)}]}
                (mark-state-delta pawn :complete))))))))))

(defmethod advance-delta :deconstruct
  [world pawn]
  (let [job (:job pawn)
        pid (:id pawn)
        b   (entity/entity world (:building-id job))]
    (cond
      (done? job)                  td/empty-delta
      (not (:deconstruct? b))      (mark-state-delta pawn :failed)

      (= :go-to-site (:phase job))
      (let [[result d] (movement/walk-toward world pawn (:stand job))]
        (case result
          :arrived (td/cat-delta d (next-phase-delta pid :deconstruct))
          :failed  (td/cat-delta d (mark-state-delta pawn :failed))
          :walking (td/cat-delta d (mark-in-progress-delta pawn))))

      :else
      (let [{:keys [cost refund work-to-build work-to-deconstruct]
             :or   {refund 0.5 work-to-build 1}} (defs/thing (:def b))
            done (+ (double (:work-done job 0)) (skill/work-speed world pawn :build))]
        (td/cat-delta
         (work-xp-delta pawn :build)
         (if (< done (double (or work-to-deconstruct work-to-build)))
           (td/delta [(td/assoc-in-op pid [:job :work-done] done)])
           (let [luck (roll world pawn (:id b))
                 back (update-vals cost #(whole (* (double refund) (double %)) luck))]
             (td/cat-delta
              {:ops (cond-> (into [(td/remove-op (:id b))] (place-ops back (:pos b)))
                      (:holds-roof? (defs/thing (:def b))) (conj (td/holder-gone-op (:pos b) pid)))
               :log [{:type     :job/deconstructed
                      :pawn     pid
                      :building (:def b)
                      :refund   back
                      :at       (:pos b)}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :open
  [world pawn]
  (let [job (:job pawn)
        pid (:id pawn)
        id  (:container-id job)
        c   (entity/entity world id)]
    (cond
      (done? job)                                    td/empty-delta
      (not (and (:open? c) (entity/sealed? c)))      (mark-state-delta pawn :failed)

      (= :go-to-container (:phase job))
      (let [[result d] (movement/walk-toward world pawn (:stand job))]
        (case result
          :arrived (td/cat-delta d (next-phase-delta pid :open))
          :failed  (td/cat-delta d (mark-state-delta pawn :failed))
          :walking (td/cat-delta d (mark-in-progress-delta pawn))))

      ;; no skill makes a lid come off sooner
      :else
      (let [done (inc (long (:work-done job 0)))]
        (if (< done (long (:open-work (defs/thing (:def c)) 1)))
          (td/delta [(td/assoc-in-op pid [:job :work-done] done)])
          (td/cat-delta
           {:ops [(td/update-op id {:open? false})
                  (td/event-op (events/event :opened {:id id :pawn pid}))]
            :log [{:type :job/opened :pawn pid :container (:def c) :at (:pos c)}]}
           (mark-state-delta pawn :complete)))))))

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
      (or (nil? tree) (not (or (:chop? tree) (:unasked? job) (:clears? job))))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-tree
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :chop))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        ;; One tick of chop labor, scaled by the pawn's work speed. A thin young stem goes
        ;; quicker, up to 3.3 times for a sprout. At :work-to-chop what the plant gives lies
        ;; where the worker stands, and the plant is gone, or, if it was only picked, has some
        ;; growing to do. One too young to give anything teaches nothing.
        :chop
        (let [{:keys [work-to-chop regrows-from]} (defs/thing (:def tree))
              work-to (long (or work-to-chop 1))
              picked? (and regrows-from (not (:clears? job)))
              done    (+ (double (:chop-progress job 0))
                         (* (skill/work-speed world pawn :chop)
                            (- 3.3 (* 2.3 (double (:growth tree 1.0))))))]
          (td/cat-delta
           (if (flora/ripe? tree) (work-xp-delta pawn :chop) td/empty-delta)
           (if (< done work-to)
             (td/delta [(td/assoc-in-op pid [:job :chop-progress] done)])
             (let [units (harvest world pawn tree)]
               (td/cat-delta
                {:ops (-> (if picked?
                            [(td/update-op tree-id {:growth regrows-from :chop? false})
                             (research/deed-op :bush-picked pid)]
                            [(td/remove-op tree-id)])
                          (into (place-ops units (:pos pawn))))
                 :log [{:type  (if picked? :job/picked :job/chopped)
                        :pawn  pid
                        :tree  tree-id
                        :at    (:pos tree)
                        :yield units}]}
                (mark-state-delta pawn :complete))))))))))

(def ^:private site-check-ticks
  "How often a sower looks whether something is to be built there, which takes a look at
   every building."
  50)

(defmethod advance-delta :sow
  [world pawn]
  (let [job  (:job pawn)
        pid  (:id pawn)
        {:keys [crop cell]} job]
    (cond
      (done? job) td/empty-delta

      ;; Another crop is wanted by now, or none, or something has come up there, or somebody
      ;; has planned a building.
      (or (not (farming/wants? world crop cell))
          (and (schedule/due? (long (:clock world)) (long site-check-ticks) (long pid))
               (entity/building-at world cell)))
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-cell
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :sow))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :sow
        (let [done (+ (double (:sow-progress job 0)) (skill/work-speed world pawn :grow))]
          (td/cat-delta
           (work-xp-delta pawn :grow)
           (cond
             (< done (double (:sow-work (defs/thing crop))))
             (td/delta [(td/assoc-in-op pid [:job :sow-progress] done)])

             ;; Since the last look.
             (entity/building-at world cell)
             (mark-state-delta pawn :failed)

             :else
             (td/cat-delta
              {:ops [(td/add-op (entity/make-flora crop cell 0.0))]
               :log [{:type :job/sowed :pawn pid :crop crop :at cell}]}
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
      (not (and (contains? (:mine-cells world) cell) (tile/mineable? terr)))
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
        ;; Wear the rock down by one tick of labor (scaled by work speed); at :mine-work,
        ;; BREAK it: set the cell to :mine-floor, drop its stone if this one has any, and
        ;; clear it from :mine-cells. The set-terrain op makes a new grid, so the
        ;; pathgrid/region memos rebuild and the opened cell is pathable.
        (let [{:keys [mine-work mine-floor yield drop-chance]
               :or   {mine-floor :rough-stone drop-chance 1.0}} (defs/terrain terr)
              speed (skill/work-speed world pawn :mine)
              found (dug-out world pawn cell yield drop-chance)]
          (td/cat-delta
           (work-xp-delta pawn :mine)
           (if (< (+ (double (get-in world [:mine-progress cell] 0)) speed) (double mine-work))
             (td/delta [(td/tally-world-op [:mine-progress cell] speed)])
             (td/cat-delta
              {:ops (into [(td/set-terrain-op cell mine-floor)
                           (td/holder-gone-op cell pid)
                           (td/disj-world-op [:mine-cells] cell)
                           (td/dissoc-world-op [:mine-progress] cell)
                           (research/deed-op :rock-mined pid)]
                          (place-ops found cell))
               :log [{:type  :job/mined
                      :pawn  pid
                      :cell  cell
                      :floor mine-floor
                      :yield found}]}
              (mark-state-delta pawn :complete)))))))))

(defmethod advance-delta :build-roof
  [world pawn]
  (let [job     (:job pawn)
        pid     (:id pawn)
        cell    (:cell job)
        [cx cy] cell]
    (cond
      (done? job) td/empty-delta

      ;; Somebody roofed it along with a cell nearby. A roofer carries nothing, so there
      ;; is nothing to clean up.
      (roof/roofed? world cx cy)
      (mark-state-delta pawn :failed)

      :else
      (case (:phase job)
        :go-to-cell
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :roof))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :roof
        ;; Construction decides how fast it goes, but roofing teaches nothing.
        (let [done (+ (double (:roof-progress job 0)) (skill/work-speed world pawn :build))]
          (if (< done roof-work-ticks)
            (td/delta [(td/assoc-in-op pid [:job :roof-progress] done)])
            (let [cells (roof-plan/patch world cell (flora/blocking-roofs world))]
              (td/cat-delta
               {:ops (mapv #(td/set-roof-op % :thin) cells)
                :log [{:type :job/roofed :pawn pid :cell cell :cells (count cells)}]}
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
        (let [[result d] (movement/walk-toward world pawn (:stand job))]
          (case result
            :arrived (td/cat-delta d (next-phase-delta pid :unroof))
            :failed  (td/cat-delta d (mark-state-delta pawn :failed))
            :walking (td/cat-delta d (mark-in-progress-delta pawn))))

        :unroof
        (let [done (+ (double (:roof-progress job 0)) (skill/work-speed world pawn :build))]
          (if (< done roof-work-ticks)
            (td/delta [(td/assoc-in-op pid [:job :roof-progress] done)])
            (td/cat-delta
             {:ops [(td/unroof-op cell pid)]
              :log [{:type :job/unroofed :pawn pid :cell cell}]}
             (mark-state-delta pawn :complete))))))))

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
       (td/think-op pid
                    (cond-> []
                      (nil? bed)                        (conj :slept-on-ground)
                      (rest/outside? world (:pos pawn)) (conj :slept-outside))
                    sleep-thoughts)
       (td/event-op (events/event :slept {:pawn pid :at (:pos pawn)}))])))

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
                                                          :job        (be-downed (:id bed))})
                             (td/event-op (events/event :rescued {:pawn pid :patient (:id patient)}))]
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
  "Dressing a wound trains Medicine once per this many ticks of labor: 25 steps of 10 xp,
   what RimWorld gives for a treatment without medicine."
  12)

(defn- tend-quality
  "This treatment's quality, its luck seeded by who treats whom and when."
  [world doctor patient]
  (let [[roll _] (rng/next-double (rng/for-game world (:clock world 0)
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
                done   (+ before (skill/work-speed world pawn :doctor))]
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
                      (td/assoc-in-op pid [:job :tend-progress] 0.0)
                      (td/event-op (events/event :tended {:pawn pid :patient (:patient-id job)}))]
                :log [{:type :job/tended :pawn pid :patient (:patient-id job)}]}))))))))

(def ^:const research-session-ticks
  "How long one sitting at the bench lasts, about an hour and a half on the colony's clock."
  2000)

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
           (work-xp-delta pawn :research)
           (td/delta (conj (research/work-ops node (* (skill/work-speed world pawn :research) (double (terms/value world :research))) pid)
                           (td/assoc-in-op pid [:job :ticks] ticks)))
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
  "Is `pawn`, lying down, hungry enough to get up, and is there food for them to get up for?
   Not while they are bleeding to death: then they wait for the doctor."
  [world pawn rest-level]
  (and (not (health/bleeding-out? pawn))
       (if (rest/bedridden? pawn)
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
                (if (or bed (:patient? job) (not (entity/ours? pawn)))   ; a stranger teaches us nothing
                  td/empty-delta
                  (td/delta [(research/deed-op :slept-on-ground pid)]))
                (mark-state-delta pawn :complete))
               td/empty-delta))))))))
