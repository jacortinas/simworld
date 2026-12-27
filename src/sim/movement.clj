(ns sim.movement
  "Grid-faithful gliding movement: advance a pawn ONE TICK along its job's A*
   path. This is the shared movement core every walk-to-target job reuses, so it lives
   apart from any single job type (sim.job dispatches the FSMs and calls walk-toward
   here).

   RimWorld's model: a pawn always LOGICALLY occupies an integer cell; the smooth
   glide is a render lie (sim.render.interp lerps :from -> :pos). The load-bearing
   rules:
     1. :pos flips to the destination cell when a step STARTS (the pawn occupies the
        cell it is ENTERING: reservation/collision honesty).
     2. Speed is in TICKS, never wall-clock: a step takes the walker's own pace, longer
        for a diagonal and slower for the hurt, PLUS the path cost of the cell entered,
        which is the same for everybody. What is left of the tick a step ends in goes to
        the next one, so a speed is not rounded to whole ticks per cell.
     3. The step in flight, :move {:from :to :elapsed :cost}, belongs to the PAWN, not to
        the job: whoever changes their mind mid-step finishes the step first.

   walk-toward returns [result delta]: result is :arrived | :walking | :failed,
   and delta is the pawn's WRITES for this tick as inert sim.tick-delta ops (no
   world threading), so the caller composes them into the job's delta and the
   reconcile applies them. The route is the job's: :path / :path-index."
  (:require
   [sim.door        :as door]
   [sim.entity      :as entity]
   [sim.pathfinding :as pathfinding]
   [sim.pathgrid    :as pathgrid]
   [sim.plug        :as plug]
   [sim.stats       :as stats]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

(defn stepped?
  "Has `pawn` begun a step in this very tick, and so entered the cell they are in? Asked after
   the jobs. A step begins with the part of a tick that the last one left over, and every tick
   after that adds a whole one."
  [{:keys [move carried-by]}]
  (boolean (and move (nil? carried-by) (< (double (:elapsed move)) 1.0))))

(defn walkers
  "Everybody who has begun a step in this very tick, by id. For the point :step, which asks
   once for all; a system does not ask again."
  [world]
  (into [] (filter stepped?) (entity/pawns world)))

(def ^:const ^:private carrying-somebody 0.6)

(defn- pace
  "Ticks `pawn` takes for a straight step on bare floor: their :move-ticks at their own
   :move-speed, and barely more than half that speed with somebody in their arms."
  ^double [world pawn]
  (/ (double (:move-ticks pawn))
     (cond-> (double (stats/stat-now world pawn :move-speed))
       (= :pawn (:kind (entity/entity world (:carrying pawn)))) (* (double carrying-somebody)))))

(def ^:const ^:private slowest-stroll
  "The fewest ticks a step takes somebody who is in no hurry."
  25.0)

(defn footing
  "The ticks that what lies on `cell` (point :underfoot) adds to a step there."
  ^double [world cell]
  (transduce (map #(double ((:ticks %) world cell))) max 0.0 (plug/entries :underfoot)))

(defn step-cost
  "Ticks it takes `pawn` to step from `from` into the adjacent cell `to`. A stroll (a job
   with :urgency :walk) takes twice as long as a purposeful walk."
  ^double [world pawn from to]
  (let [ticks (+ (* (pace world pawn) (pathfinding/stride from to))
                 (max (pathgrid/walk-cost world from to) (footing world to)))]
    (if (= :walk (:urgency (:job pawn)))
      (max slowest-stroll (* 2.0 ticks))
      ticks)))

(defn- dares?
  "Does `pawn` go where nobody goes of their own accord? On an order, or with a job that says so."
  [{:keys [job]}]
  (or (= :forced (:priority job)) (:dares? job)))

(defn plan
  "The route for `pawn` from where it stands to `target`, or nil: a vector of cells, both
   ends included. Planned at the pawn's own pace."
  [world pawn target]
  (pathfinding/find-path world (:pos pawn) target (pace world pawn) (dares? pawn)))

(defn glide
  "One tick of the step `pawn` is in the middle of, as [pawn' ops]. When the step ends,
   :move is gone and :spare is the part of the tick it did not need. Nothing happens to a
   pawn that stands still."
  [pawn]
  (if-let [{:keys [elapsed cost]} (:move pawn)]
    (let [pid     (:id pawn)
          elapsed (inc (double elapsed))
          spare   (- elapsed (double cost))]
      (if (neg? spare)
        [(assoc-in pawn [:move :elapsed] elapsed) [(td/assoc-in-op pid [:move :elapsed] elapsed)]]
        [(assoc pawn :move nil :spare spare) [(td/assoc-in-op pid [:move] nil)]]))
    [pawn []]))

(defn- start-step-ops
  "Ops to begin gliding from the pawn's current cell into path cell `next-i`: flip :pos to
   that cell (the pawn now occupies the cell it is ENTERING), record the step it must
   glide through, and count it (:steps, whose noise sim.simulation spreads)."
  [world pawn next-i]
  (let [pid  (:id pawn)
        from (:pos pawn)
        to   ((get-in pawn [:job :path]) next-i)]
    [(td/assoc-in-op pid [:job :path-index] next-i)
     (td/update-op pid {:pos   to
                        :steps (inc (long (:steps pawn 0)))
                        :move  {:from from :to to :elapsed (:spare pawn 0.0)
                                :cost (step-cost world pawn from to)}})]))

(def ^:const ^:private look-ahead
  "How many cells of the route ahead a walker checks before each step."
  20)

(defn- way-open?
  "Is the route still open from the pawn's cell through path cell `next-i` and the ones
   after it, as far as a walker looks? A wall built since it was planned turns this false, and
   so does a fire."
  [world pawn next-i]
  (let [pg   (pathgrid/for-world world)
        ok?  (if (or (dares? pawn) (nil? (pathgrid/shunned world)))
               (constantly true)
               #(not (pathgrid/shuns? world %)))
        path (get-in pawn [:job :path])
        end  (min (count path) (+ (long next-i) look-ahead))]
    (loop [i (long next-i) [x y] (:pos pawn)]
      (or (>= i end)
          (let [[nx ny :as cell] (nth path i)]
            (and (pathgrid/step-open? pg x y nx ny)
                 (ok? cell)
                 (recur (inc i) cell)))))))

(defn- step-or-replan
  "Begin gliding into path cell `next-i`, as a [result delta]. Three outcomes:
   - something now blocks the way ahead: nil the path so walk-toward's (nil? path) branch
     replans for free;
   - a not-yet-open DOOR holds the cell: STALL (empty delta). The pawn stays settled one
     cell away and re-polls next tick; sim.door's system, seeing this pawn waiting, swings
     the door open;
   - otherwise start the glide.
   Order matters: a door is PASSABLE in the PathGrid, so the first check never fires on it;
   the door gate is the second cond."
  [world pawn next-i]
  (cond
    (not (way-open? world pawn next-i))
    [:walking (td/delta [(td/assoc-in-op (:id pawn) [:job :path] nil)
                         (td/assoc-in-op (:id pawn) [:job :path-index] 0)])]

    (door/blocking? world ((get-in pawn [:job :path]) next-i))
    [:walking td/empty-delta]

    :else
    [:walking (td/delta (start-step-ops world pawn next-i))]))

(defn walk-toward
  "Advance the pawn ONE TICK toward `target`, gliding sub-cell. Returns
   `[result delta]`:
     :arrived  pawn has reached and finished gliding into target
     :walking  path computed, a step started, or a glide advanced
     :failed   no path exists; the job is marked :no-path?
   delta is the pawn's writes for this tick as inert ops. A step that ends rolls straight
   into the next one in the SAME tick."
  [world pawn target]
  (let [pid        (:id pawn)
        [pawn ops] (glide pawn)
        {:keys [path path-index]} (:job pawn)
        [result d] (cond
                     (:move pawn)
                     [:walking td/empty-delta]

                     ;; First call, or the way was blocked: plan. Don't move yet.
                     (nil? path)
                     (if-let [new-path (plan world pawn target)]
                       [:walking (td/delta [(td/assoc-in-op pid [:job :path] new-path)
                                            (td/assoc-in-op pid [:job :path-index] 0)])]
                       [:failed (td/delta [(td/assoc-in-op pid [:job :no-path?] true)])])

                     (>= (long path-index) (dec (count path)))
                     [:arrived td/empty-delta]

                     :else
                     (step-or-replan world pawn (inc (long path-index))))]
    [result (update d :ops #(into ops %))]))
