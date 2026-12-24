(ns sim.door
  "Timed doors: a door opens before a pawn can step through, RimWorld's
   plan-estimate vs execute-wait split (see docs/rimworld-engine-internals.md).

   The door's open amount lives ENTIRELY in mutable world state (`:open`, an
   integer 0 = closed .. `:open-ticks` = fully open), NEVER in the PathGrid. For
   PLANNING a door is always a passable portal cell that costs its opening time
   (sim.pathgrid/sim.regions), so regions/rooms/reachability never thrash as a door
   opens and closes. The
   open-state is purely an EXECUTION gate: sim.movement won't step a pawn into a
   door cell until it is fully open, and until then the pawn stalls one cell away.

   Two halves, one-way dependency:
     - WRITE (here): `tick-doors-system`, a normal-band system, is the sole writer
       of `:open` and `:close-in`. Each tick it opens every WANTED door by one; one
       nobody wants stands open until :close-in runs out, so a second person can
       follow the first through, and then drifts closed. A door is wanted when a pawn
       is in its cell or stepping out of it, or is settled one step away with the door
       as its next path cell (waiting to enter). Deterministic and tick-counted:
       same-seed runs stay identical, and idle doors allocate nothing.
     - READ (sim.movement): `blocking?` gates a step. Movement only reads doors;
       this ns never imports movement, so the graph stays acyclic.

   Depends on sim.entity (queries) + sim.pathgrid (the O(1) portal? pre-check)."
  (:require
   [sim.entity   :as entity]
   [sim.pathgrid :as pathgrid]))

(set! *warn-on-reflection* true)

(defn doors
  "All door entities (buildings flagged :portal?), ascending by id."
  [world]
  (filter :portal? (entity/buildings world)))

(defn open?
  "Is this door fully open (a pawn may step through without waiting)?"
  [door]
  (>= (long (:open door 0)) (long (:open-ticks door 0))))

(defn open-fraction
  "How far open this door is, in [0.0, 1.0]: :open / :open-ticks (0.0 closed,
   1.0 fully open). The render reads this to draw the door retracting; the sim
   gate (blocking?/open?) only cares about fully open, but the view wants the
   in-between."
  ^double [door]
  (let [mx (long (:open-ticks door 0))]
    (if (pos? mx)
      (min 1.0 (/ (double (:open door 0)) (double mx)))
      0.0)))

(defn- orientation-from-walls
  "Orientation of a 1x1 door at `cell` from its flanking walls (a cell is
   wall-like when impassable: a building blocker or impassable terrain, NOT
   another door, which is passable): walls E and W -> :horizontal, walls N and S
   -> :vertical, ambiguous -> :horizontal. Pure read of the world's PathGrid."
  [world [x y]]
  (let [pg    (pathgrid/for-world world)
        wall? (fn [cx cy] (not (pathgrid/passable? pg cx cy)))]
    (cond
      (and (wall? (dec x) y) (wall? (inc x) y)) :horizontal
      (and (wall? x (dec y)) (wall? x (inc y))) :vertical
      :else                                     :horizontal)))

(defn orientation
  "Which way `door` faces (drives the open-retract axis and sprite facing):
     :horizontal  drawn face-on, slides along X;
     :vertical    drawn edge-on as a strip, slides along Y.
   A MULTI-CELL door reads its :size (wider -> :horizontal, taller -> :vertical),
   which is unambiguous. A 1x1 door has no size to go on, so it reads the flanking
   walls (orientation-from-walls), defaulting to :horizontal."
  [world door]
  (let [[w h] (:size door [1 1])]
    (cond
      (> (long w) (long h)) :horizontal
      (> (long h) (long w)) :vertical
      :else                 (orientation-from-walls world (:pos door)))))

;; ---------------------------------------------------------------------------
;; WRITE half: the tick system that animates every door toward open/closed.
;; ---------------------------------------------------------------------------

(def ^:const ^:private stays-open
  "Ticks a door stands open after the last person who wanted it is through."
  55)

(defn- swing
  "What becomes of `door` this tick: its next :open and :close-in. A wanted one swings open.
   Afterwards it stands open for a while, as long as anything lies in it, and then swings
   shut as fast as it opened."
  [{:keys [open open-ticks close-in] :or {open 0 open-ticks 0 close-in 0}} wanted? blocked?]
  (let [open     (long open)
        wider    (min (long open-ticks) (inc open))
        close-in (long close-in)]
    (cond
      (or wanted? (and blocked? (pos? close-in))) {:open wider :close-in stays-open}
      (pos? close-in)                             {:open wider :close-in (dec close-in)}
      :else                                       {:open (max 0 (dec open)) :close-in 0})))

(defn- next-cell
  "The cell a SETTLED walking pawn is about to enter (its path cell after the
   current one), or nil. A pawn mid-glide (:move in flight) has no pending next
   cell here, it is already committed to its current step."
  [pawn]
  (let [{:keys [path path-index]} (:job pawn)]
    (when (and path (nil? (:move pawn)))
      (let [ni (inc (long (or path-index 0)))]
        (when (< ni (count path)) (nth path ni))))))

(defn- wanted-cells
  "Set of door cells that a pawn currently wants open: any it stands in or is still
   stepping out of (so it must not close on them), plus any settled pawn's NEXT path cell
   (waiting to enter). One O(pawns) pass; `door-cells` is the precomputed set of door
   positions."
  [world door-cells]
  (into #{}
        (comp (mapcat (fn [pawn] [(:pos pawn) (:from (:move pawn)) (next-cell pawn)]))
              (filter door-cells))
        (entity/pawns world)))

(defn tick-doors-system
  "Normal-band system: advance every door by one tick. The SOLE writer of door :open and
   :close-in. No-op when there are no doors; an unchanged door is left untouched (idle
   doors allocate nothing)."
  [world _due]
  (let [ds (doors world)]
    (if (empty? ds)
      world
      (let [door-cells (into #{} (mapcat entity/footprint) ds)   ; every cell of every door
            wanted     (wanted-cells world door-cells)]
        (reduce (fn [w door]
                  ;; a multi-cell door opens as a UNIT, for any of its cells
                  (let [cells (entity/footprint door)
                        door' (merge door (swing door
                                                 (some wanted cells)
                                                 (some #(seq (get-in w [:item-cells %])) cells)))]
                    (if (= door door')
                      w
                      (entity/update-entity w (:id door) (constantly door')))))
                world
                ds)))))

;; ---------------------------------------------------------------------------
;; READ half: the movement gate. Called by sim.movement before a step.
;; ---------------------------------------------------------------------------

(defn- door-at
  "The door entity whose footprint covers cell [x y], or nil. Footprint-aware so
   a multi-cell door is found from any of its cells."
  [world cell]
  (first (filter #(entity/building-covers? % cell) (doors world))))

(defn blocking?
  "Is a NOT-yet-open door standing in cell [x y]? A pawn must wait rather than
   step in. The O(1) pathgrid/portal? pre-check means non-door cells (the common
   case) never pay the door-entity lookup."
  [world [x y]]
  (and (pathgrid/portal? (pathgrid/for-world world) x y)
       (when-let [d (door-at world [x y])]
         (not (open? d)))))
