(ns sim.ai
  "Pawn decision-making, split into the two cadences the scheduler drives:
   `advance-job-delta` (job execution, runs every tick) and `redeliberate` (idle
   choice, sub-throttled by the caller to the rare band).

   advance-job-delta returns a sim.tick-delta DELTA (the pawn's writes for this
   tick), not a world, so per-pawn deltas reconcile deterministically and, later,
   in parallel over a fixed snapshot. redeliberate stays (world, pawn) -> world:
   it is assignment (through job/assign's reservation gate + path priming + log),
   not execution, and is reshaped to a delta in a later increment."
  (:require
   [sim.health     :as health]
   [sim.job        :as job]
   [sim.rest       :as rest]
   [sim.think      :as think]
   [sim.tick-delta :as td]))

(set! *warn-on-reflection* true)

(defn advance-job-delta
  "Job-execution step for one pawn, runs every tick, returns a DELTA. Clears a
   finished job (pawn goes idle this tick); otherwise delegates to
   job/advance-delta. There is NO speed gate: move speed lives in
   sim.movement/segment-cost (ticks per cell), so the glide accumulates one tick
   at a time. (The old 15-tick gate complected walk speed with the scheduler's
   deliberation cadence, two unrelated concerns.)"
  [world pawn]
  (cond
    ;; A downed pawn cannot act: interrupt whatever it was doing (drop any
    ;; carried item where it falls, clear the job; the released reservation is
    ;; a non-event). The think-tree's downed reflex parks it in the :downed job
    ;; at the next redeliberation; somebody already in bed keeps it, so that nobody
    ;; else claims the bed from under them meanwhile. Guarded so an already-parked
    ;; pawn does not re-emit the interrupt every tick; health/downed? is one keyword
    ;; lookup on the healthy majority.
    (and (health/downed? pawn)
         (or (:carrying pawn)
             (and (:job pawn) (not= :downed (:type (:job pawn))))))
    (td/delta (cond-> []
                (:carrying pawn)
                (conj (td/update-op (:carrying pawn) {:carried-by nil :pos (:pos pawn)}))
                true
                (conj (td/update-op (:id pawn) {:job      (some-> (rest/bed-of pawn) job/be-downed)
                                                :carrying nil}))))

    ;; Clean up a finished job: pawn is idle starting this tick.
    (and (:job pawn) (job/done? (:job pawn)))
    (td/delta [(td/update-op (:id pawn) {:job nil})])

    (:job pawn)
    (job/advance-delta world pawn)

    :else td/empty-delta))

(defn redeliberate
  "Idle-pawn deliberation: walk the think-tree (sim.think) to pick a behavior,
   then assign the resulting job through the one chokepoint. The assignment is
   AUTO (not forced), so the reservation gate applies: a pawn won't be handed a
   target another pawn already claims. No job yielded -> the pawn stays idle this
   pass. The CALLER sub-throttles this to the rare band. Pure: (world,pawn)->world.
   A caller looping over pawns passes a shared think/context as `ctx` and owns
   keeping it current (think/note-assigned); the 2-arity builds a fresh one."
  ([world pawn]
   (if (:job pawn)
     world
     (redeliberate world pawn (think/context world))))
  ([world pawn ctx]
   (if (:job pawn)
     world
     (if-let [job (think/deliberate world pawn ctx)]
       (job/assign world (:id pawn) job)
       world))))
