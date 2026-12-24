(ns sim.ai
  "Pawn decision-making, split in two: `advance-job-delta` (job execution, runs every
   tick) and `redeliberate` (what to do next, for a pawn with no job).

   advance-job-delta returns a sim.tick-delta DELTA (the pawn's writes for this
   tick), not a world, so per-pawn deltas reconcile deterministically and in
   parallel over a fixed snapshot. redeliberate stays (world, pawn) -> world:
   it is assignment (through job/assign's reservation gate + path priming + log),
   not execution.

   A pawn whose job ends looks for the next one the same tick. One that finds nothing, or
   whose job failed, stands idle until its :idle-until tick, so that a job nobody can do
   is not tried again every tick."
  (:require
   [sim.entity     :as entity]
   [sim.health     :as health]
   [sim.job        :as job]
   [sim.movement   :as movement]
   [sim.rest       :as rest]
   [sim.schedule   :as schedule]
   [sim.think      :as think]
   [sim.tick-delta :as td]))

(set! *warn-on-reflection* true)

(def ^:const ^:private blocked-wait
  "Ticks a pawn stands before trying anything else when there was no way to get there."
  125)

(defn- rare-turn
  "The tick on which pawn `id`'s next rare turn comes round."
  [world id]
  (schedule/next-due (:clock world 0) (:rare schedule/bands) id))

(defn- clear-done-op
  "Take the pawn's finished job away. After one that failed, the pawn waits a while."
  [world {:keys [id job]}]
  (td/update-op id {:job        nil
                    :strolled?  (job/stroll? job)
                    :idle-until (cond
                                  (:no-path? job)   (+ (long (:clock world 0)) blocked-wait)
                                  (job/failed? job) (rare-turn world id))}))

(defn advance-job-delta
  "Job-execution step for one pawn, runs every tick, returns a DELTA. Clears a
   finished job; otherwise delegates to job/advance-delta. There is NO speed gate: how
   long a step takes lives in sim.movement."
  [world pawn]
  (let [{:keys [job]} pawn
        walking?   (and (pos? (long (:path-index job 0))) (not (job/done? job)))
        ;; a step this job did not begin, because the last one ended half way through it,
        ;; is finished before anything else
        [pawn ops] (if walking? [pawn []] (movement/glide pawn))
        d (cond
            ;; A downed pawn cannot act: interrupt whatever it was doing (drop any
            ;; carried item where it falls, clear the job; the released reservation is
            ;; a non-event). The think-tree's downed reflex parks it in the :downed job
            ;; at the next redeliberation; somebody already in bed keeps it, so that nobody
            ;; else claims the bed from under them meanwhile. Guarded so an already-parked
            ;; pawn does not re-emit the interrupt every tick; health/downed? is one keyword
            ;; lookup on the healthy majority.
            (and (health/downed? pawn)
                 (or (:carrying pawn)
                     (and job (not= :downed (:type job)))))
            (td/delta (cond-> []
                        (:carrying pawn)
                        (conj (td/update-op (:carrying pawn) {:carried-by nil :pos (:pos pawn)}))
                        true
                        (conj (td/update-op (:id pawn) {:job      (some-> (rest/bed-of pawn) job/be-downed)
                                                        :carrying nil}))))

            (job/done? job)
            (td/delta [(clear-done-op world pawn)])

            (and job (or walking? (nil? (:move pawn))))
            (job/advance-delta world pawn)

            :else td/empty-delta)]
    (cond-> d (seq ops) (update :ops #(into ops %)))))

(defn idle?
  "Is it time for `pawn` to look for something to do? Somebody who just went down does not
   wait for it: they have to be laid down."
  [world pawn]
  (and (nil? (:job pawn))
       (or (<= (long (or (:idle-until pawn) 0)) (long (:clock world 0)))
           (health/downed? pawn))))

(defn redeliberate
  "Idle-pawn deliberation: walk the think-tree (sim.think) to pick a behavior,
   then assign the resulting job through the one chokepoint. The assignment is
   AUTO (not forced), so the reservation gate applies: a pawn won't be handed a
   target another pawn already claims. With nothing to do, the pawn stands about: for a
   short while between two strolls, else until its rare turn. Pure: (world,pawn)->world.
   A caller looping over pawns passes a shared think/context as `ctx` and owns
   keeping it current (think/note-assigned); the 2-arity builds a fresh one."
  ([world pawn]
   (if (:job pawn)
     world
     (redeliberate world pawn (think/context world))))
  ([world {:keys [id] :as pawn} ctx]
   (if (:job pawn)
     world
     (let [job   (think/deliberate world pawn ctx)
           world (cond-> world job (job/assign id job))]
       (if (:job (entity/entity world id))
         world
         (entity/update-entity world id assoc
                               :strolled?  false
                               :idle-until (if (:strolled? pawn)
                                             (think/stroll-pause world pawn)
                                             (rare-turn world id))))))))
