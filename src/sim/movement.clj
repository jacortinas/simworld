(ns sim.movement
  "Grid-faithful gliding movement: advance a pawn ONE TICK along its job's A*
   path. This is the shared movement core every walk-to-target job reuses
   (:go-to, haul's two walk phases, eat's walk phase), so it lives apart from any
   single job type (sim.job dispatches the FSMs and calls walk-toward here).

   RimWorld's model: a pawn always LOGICALLY occupies an integer cell; the smooth
   glide is a render lie (sim.render.interp lerps :from -> :pos). Three load-
   bearing rules:
     1. :pos flips to the destination cell when a segment STARTS (the pawn
        occupies the cell it is ENTERING: reservation/collision honesty).
     2. Speed is in TICKS, never wall-clock: segment-cost = base move-ticks x the
        unified traversal-cost A* minimizes, so the route chosen is the fastest
        to walk.
     3. The progress float lives only in render; the sim stays integer-tick, so
        same-seed runs are bit-identical.

   walk-toward returns [result delta]: result is :arrived | :walking | :failed,
   and delta is the pawn's WRITES for this tick as inert sim.tick-delta ops (no
   world threading), so the caller composes them into the job's delta and the
   reconcile applies them. Progress lives in (:job pawn): :path / :path-index,
   plus a :move record {:from :to :elapsed :cost} for the segment in flight."
  (:require
   [sim.door        :as door]
   [sim.entity      :as entity]
   [sim.pathfinding :as pathfinding]
   [sim.pathgrid    :as pathgrid]
   [sim.stats       :as stats]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

(defn segment-cost
  "Ticks for a pawn with `move-ticks` base speed to cross from `from` into the
   adjacent cell `to`: base x the unified traversal-cost (terrain move-cost, x sqrt2
   for a diagonal), rounded, clamped to a 1-tick minimum. The same currency
   sim.pathfinding minimizes, so the route A* prefers is the fastest to walk."
  [grid move-ticks from to]
  (max 1 (Math/round (* (double move-ticks)
                        (pathfinding/traversal-cost grid from to)))))

(def ^:const ^:private carrying-somebody 0.6)

(defn- speed
  "How fast `pawn` walks, as a share of the base: their own :move-speed, and barely more
   than half of it with somebody in their arms."
  ^double [world pawn]
  (cond-> (double (stats/stat pawn :move-speed))
    (= :pawn (:kind (entity/entity world (:carrying pawn)))) (* (double carrying-somebody))))

(defn- start-segment-ops
  "Ops to begin gliding from the pawn's current cell into path cell `next-i`:
   flip :pos to that cell (the pawn now occupies the cell it is ENTERING,
   decision D2) and record the from/to/cost it must glide across. Pure: reads the
   snapshot pawn map + grid, emits ops."
  [world pawn next-i]
  (let [pid       (:id pawn)
        from      (:pos pawn)
        to        ((get-in pawn [:job :path]) next-i)
        ;; Effective move-ticks: base / move-speed, so a faster pawn crosses a cell
        ;; in fewer ticks. A trait-less pawn has move-speed 1.0, leaving base
        ;; unchanged (so existing movement timing is bit-identical).
        eff-ticks (/ (double (:move-ticks pawn)) (speed world pawn))
        cost      (segment-cost (:grid world) eff-ticks from to)]
    [(td/assoc-in-op pid [:pos] to)
     (td/assoc-in-op pid [:job :path-index] next-i)
     (td/assoc-in-op pid [:job :move] {:from from :to to :elapsed 0 :cost cost})]))

(defn- step-open?
  "Can the pawn still step into path cell `next-i` in `world`'s current PathGrid?
   The cell must be passable, and a diagonal step also needs both cells it passes
   between open: the corner rule sim.pathfinding planned the path with. A wall
   built since then turns this false."
  [world pawn next-i]
  (let [pg      (pathgrid/for-world world)
        [px py] (:pos pawn)
        [nx ny] ((get-in pawn [:job :path]) next-i)]
    (and (pathgrid/passable? pg nx ny)
         (or (= px nx) (= py ny)
             (and (pathgrid/passable? pg nx py)
                  (pathgrid/passable? pg px ny))))))

(defn- step-or-replan
  "Begin gliding into path cell `next-i`, as a [result delta]. Three outcomes:
   - a WALL now blocks the cell, or a corner the step would cut: nil the path so
     walk-toward's (nil? path) branch replans for free (a runtime wall on the route);
   - a not-yet-open DOOR holds the cell: STALL (empty delta). The pawn stays
     settled one cell away and re-polls next tick; sim.door's system, seeing this
     pawn waiting, swings the door open. Determinism is preserved: the wait is
     exactly the door's :open-ticks, all in integer ticks;
   - otherwise start the glide.
   Order matters: a door is PASSABLE in the PathGrid, so the wall check never
   fires on it; the door gate is the second cond."
  [world pawn next-i]
  (let [cell ((get-in pawn [:job :path]) next-i)
        pid  (:id pawn)]
    (cond
      (not (step-open? world pawn next-i))
      [:walking (td/delta [(td/assoc-in-op pid [:job :path] nil)
                           (td/assoc-in-op pid [:job :path-index] 0)
                           (td/assoc-in-op pid [:job :move] nil)])]

      (door/blocking? world cell)
      [:walking td/empty-delta]

      :else
      [:walking (td/delta (start-segment-ops world pawn next-i))])))

(defn walk-toward
  "Advance the pawn ONE TICK toward `target`, gliding sub-cell. Returns
   `[result delta]`:
     :arrived  pawn has reached and finished gliding into target
     :walking  path computed, a segment started, or a glide advanced
     :failed   no path exists
   delta is the pawn's writes for this tick as inert ops. Progress lives in
   (:job pawn): :path / :path-index, plus a :move record for the segment in
   flight. :pos flips to the destination cell when a segment STARTS (D2); the
   glide to :cost ticks is just how long the DRAWN position takes to catch up."
  [world pawn target]
  (let [job   (:job pawn)
        path  (:path job)
        pid   (:id pawn)
        last? (fn [i] (>= (long i) (dec (count path))))]
    (cond
      ;; First call: compute the path. Don't move yet.
      (nil? path)
      (if-let [new-path (pathfinding/find-path world (:pos pawn) target)]
        [:walking (td/delta [(td/assoc-in-op pid [:job :path] new-path)
                             (td/assoc-in-op pid [:job :path-index] 0)
                             (td/assoc-in-op pid [:job :move] nil)])]
        [:failed td/empty-delta])

      ;; Gliding across a cell: spend one tick on the segment in flight.
      (:move job)
      (let [{:keys [elapsed cost]} (:move job)
            elapsed' (inc (long elapsed))]
        (if (< elapsed' (long cost))
          [:walking (td/delta [(td/assoc-in-op pid [:job :move :elapsed] elapsed')])]
          ;; Segment finished this tick. The pawn already sits on :move's :to
          ;; (= :pos). ALWAYS emit the completed segment's :move clear, then arrive
          ;; or roll straight into the next segment in the SAME tick (no dead
          ;; settle-tick between cells). The clear is PREPENDED so the door-stall
          ;; sub-case (which proposes no ops) still persists it; the start-segment
          ;; and wall sub-cases re-set :move, so the clear is superseded and the
          ;; result stays value-equal to the old world-threading code. The cleared
          ;; pawn is computed LOCALLY because reconcile can't re-fetch an applied
          ;; intermediate (step-or-replan never reads :move, so this is exact).
          (let [clear-op (td/assoc-in-op pid [:job :move] nil)
                idx      (:path-index job)]
            (if (last? idx)
              [:arrived (td/delta [clear-op])]
              (let [cleared-pawn (update-in pawn [:job] dissoc :move)
                    [res d]      (step-or-replan world cleared-pawn (inc idx))]
                [res (td/prepend-op d clear-op)])))))

      ;; Settled with no glide in flight: at the goal, or kick off the next cell.
      (last? (:path-index job))
      [:arrived td/empty-delta]

      :else
      (step-or-replan world pawn (inc (:path-index job))))))
