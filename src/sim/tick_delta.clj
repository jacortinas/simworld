(ns sim.tick-delta
  "Delta-shaped tick execution: the propose -> reconcile substrate.

   A pawn's per-tick job step PROPOSES a DELTA (inert data) instead of threading a
   world. A delta is {:ops [op ...] :log [entry ...]}: an ordered vector of write
   ops plus log entries. `reconcile` drives every pawn ascending-by-id, applying
   each delta to the world-so-far BEFORE the next pawn proposes, so the sequential
   result is bit-identical to the old (reduce advance world pawns) threading.

   Why data ops, not closures: the codebase ethos is pure data (the think-tree,
   the tools registry, jobs themselves are data). Inert op maps are printable,
   diffable, and property-testable AS VALUES; a closure delta could only be tested
   by applying it and diffing worlds. The op vector is also the future parallel
   path's reconcile half unchanged: only the propose loop changes (increment 5
   fans `advance-fn` out over a frozen snapshot), so the same apply-op/apply-delta
   serve both.

   Ten closed verbs cover every entity write in the job defmethods:
     :update   merge fields onto an entity          -> update-entity merge
     :assoc-in set one nested path                  -> update-entity assoc-in
     :tally    add to a nested numeric path (COMMUTATIVE: the one un-reserved
               multi-writer field, a blueprint's :delivered) -> update-in (fnil + 0)
     :think    add memories to a pawn, which whoever feeds them may do in the same tick
               as they do                           -> mood/add-thought
     :harm     damage a thing, or mend it           -> damage/harm (adds, so it commutes)
     :remove   delete an entity                     -> remove-entity
     :add      insert an entity                     -> add-entity (honors an
               existing :id, so construct-promotion's id reuse works)
     :take     pick up part of a stack              -> pick-up
     :drop     put down all that a pawn carries     -> drop-carried
     :place    put a stack on or near a cell        -> place
               (these three may split or join stacks, and where there is room is only
               known once everybody before has put theirs down, so no pawn can propose
               the writes themselves)
   Plus WORLD-LEVEL verbs for grid-mutating jobs (:mine, :build-roof):
     :set-terrain set a grid cell's terrain          -> tile/set-tile (new grid id,
                  so the pathgrid/region memos rebuild and a mined cell turns pathable)
     :set-roof    set a cell's overhead-layer value   -> roof/set-roof (new roof grid,
                  so the roof-plan memo rebuilds; does NOT touch the pathgrid)
     :unroof      take a cell's roof down, and what it alone was holding
                  -> roof-support/take-down
     :holder-gone what held a roof on a cell was taken away by this pawn. Like :unroof it is for
                  the record, should one come down for it -> record.hands/took
     :disj-world  drop a value from a world-level set -> update-in disj (clears a
                  mined cell from :mine-cells)
     :dissoc-world drop a key from a world-level map  -> update-in dissoc (and the
                  work done on it from :mine-progress)
     :tally-world add to a world-level number         -> update-in (fnil + 0). Like
                  :tally it is COMMUTATIVE, so pawns need no reservation to add to
                  the same one (research points, counted deeds)
     :pour        elements come down on some cells    -> elements/pour
     :event       queue an event for the next tick    -> events/enqueue, for what a job
                  sets off that is not its own to write

   Three rules: (1) the DELTA's ops VECTOR is the atomic unit (a pawn's whole
   delta applies before the next pawn's), so a two-entity write lands together
   without a transaction primitive; (2) ops apply IN VECTOR ORDER, so
   remove-before-add (promotion id reuse) and same-id sequencing need no sort;
   (3) every op routes through the sim.entity chokepoint, so :kinds/:schedule stay
   coherent and a stale id degrades to a no-op (never an NPE)."
  (:require
   [clojure.core.reducers :as r]
   [sim.damage :as damage]
   [sim.elements :as elements]
   [sim.entity :as entity]
   [sim.events :as events]
   [sim.log    :as log]
   [sim.mood   :as mood]
   [sim.record.hands :as hands]
   [sim.roof   :as roof]
   [sim.roof-support :as roof-support]
   [sim.tile   :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Op constructors and delta combinators. Plain data; named so callers can't
;; typo an op key.
;; ---------------------------------------------------------------------------

(defn update-op   [id fields]     {:op :update   :id id :fields fields})
(defn assoc-in-op [id path value] {:op :assoc-in :id id :path path :value value})
(defn tally-op    [id path by]    {:op :tally    :id id :path path :by by})
(defn think-op
  "Pawn `id` gets the memories `thoughts` (def ids), after losing those in the set `forget`."
  ([id thoughts] (think-op id thoughts #{}))
  ([id thoughts forget] {:op :think :id id :thoughts thoughts :forget forget}))
(defn harm-op     [id amount]     {:op :harm     :id id :by amount})
(defn remove-op   [id]            {:op :remove   :id id})
(defn add-op      [entity]        {:op :add      :entity entity})
(defn take-op     [id item-id n]  {:op :take     :id id :item item-id :by n})
(defn drop-op     [id]            {:op :drop     :id id})
(defn place-op    [item cell]     {:op :place    :item item :cell cell})
;; World-level ops (not entity-keyed), for terrain-mutating jobs like :mine. They
;; write the grid / a world-level collection rather than an entity, but apply in the
;; same vector order and reconcile sequentially, so disjoint cells stay order-free.
(defn set-terrain-op [cell terrain] {:op :set-terrain :cell cell :terrain terrain})
(defn disj-world-op  [path value]   {:op :disj-world  :path path  :value value})
(defn dissoc-world-op [path k]     {:op :dissoc-world :path path :value k})
(defn tally-world-op [path by]      {:op :tally-world :path path  :by by})
;; Roof write (the :build-roof job): set a cell's overhead-layer value (nil/:thin/
;; :thick). A new roof grid (roof/set-roof), so the roof-plan memo rebuilds and the
;; cell drops out of the pending-roof set; does NOT touch the pathgrid (roofs do
;; not block movement).
(defn pour-op        [cells amounts] {:op :pour :cells cells :amounts amounts})
(defn event-op       [event]        {:op :event :event event})
(defn set-roof-op    [cell v]       {:op :set-roof    :cell cell :roof v})
(defn unroof-op      [cell by]      {:op :unroof      :cell cell :by by})
(defn holder-gone-op [cell by]      {:op :holder-gone :cell cell :by by})

(def empty-delta {:ops [] :log []})

(defn delta
  "A delta carrying `ops` and no log."
  [ops]
  {:ops (vec ops) :log []})

(defn cat-delta
  "Concatenate deltas in order into one delta (ops then ops, log then log)."
  [& deltas]
  {:ops (into [] (mapcat :ops) deltas)
   :log (into [] (mapcat :log) deltas)})

;; ---------------------------------------------------------------------------
;; Application.
;; ---------------------------------------------------------------------------

(defn apply-op
  "Apply one op to the world. Entity ops route through the sim.entity chokepoint (a
   stale id is a no-op, never an NPE); world-level ops (:set-terrain, :disj-world...)
   write the grid / a world collection directly. A terrain write makes a NEW grid
   (tile/set-tile), so the identity-keyed pathgrid/region memos rebuild and a mined-
   out cell becomes pathable for free."
  [world {:keys [op id fields path value by entity item cell terrain roof thoughts forget event cells amounts]}]
  (case op
    :update      (entity/update-entity world id merge fields)
    :assoc-in    (entity/update-entity world id assoc-in path value)
    :tally       (entity/update-entity world id update-in path (fnil + 0) by)
    :think       (entity/update-entity world id update :thoughts
                                       #(reduce mood/add-thought
                                                (into [] (remove (comp forget :def)) %)
                                                thoughts))
    :harm        (damage/harm world id by)
    :remove      (entity/remove-entity world id)
    :add         (entity/add-entity world entity)
    :take        (entity/pick-up world id item by)
    :drop        (entity/drop-carried world id)
    :place       (entity/place world item cell)
    :set-terrain (update world :grid tile/set-tile (first cell) (second cell) terrain)
    :set-roof    (update world :roof-grid roof/set-roof (first cell) (second cell) roof)
    :unroof      (hands/took (roof-support/take-down world cell) (into [:roof] cell) by)
    :holder-gone (hands/took world (into [:holder] cell) by)
    :disj-world  (update-in world path (fnil disj #{}) value)
    :dissoc-world (update-in world path dissoc value)
    :tally-world (update-in world path (fnil + 0) by)
    :pour        (elements/pour world cells amounts)
    :event       (events/enqueue world event)))

(defn apply-delta
  "Apply ONE pawn's delta: its ops IN VECTOR ORDER, then its log entries in order."
  [world {:keys [ops log]}]
  (as-> world w
    (reduce apply-op w (or ops []))
    (reduce log/append w (or log []))))

(defn reconcile-sequential
  "Drive every pawn ascending-by-id, applying each delta to the THREADED
   world-so-far before the next pawn proposes. `(advance-fn world pawn) -> delta`.
   Each pawn observes earlier pawns' same-tick writes, so this is the REFERENCE
   semantics (bit-identical to the old reduce-threading). Re-fetches each pawn from
   the world-so-far (an earlier delta may have changed it); a pawn removed
   mid-reconcile is skipped."
  [world advance-fn]
  (reduce (fn [w stale]
            (if-let [pawn (entity/entity w (:id stale))]
              (apply-delta w (advance-fn w pawn))
              w))
          world
          (entity/pawns world)))

(defn- raises-building?
  "Does this delta put a building on the map? Such a delta was only valid if nobody
   stood on the site, a fact about OTHER pawns that a frozen snapshot can get wrong."
  [{:keys [ops]}]
  (boolean (some #(and (= :add (:op %)) (= :building (:kind (:entity %)))) ops)))

(defn reconcile-parallel
  "PROPOSE in parallel over a FROZEN snapshot, then apply the deltas in
   ascending-id order. Every pawn reads the SAME snapshot (start-of-tick state),
   not the world-so-far, so this is RimWorld's model: pawns act on the world as it
   was when the tick began.

   Correctness rests on DISJOINT WRITE-SETS. Reservations give one claimant per
   target (lowest id), and a guard-loser (a contested pickup) writes only itself,
   so no two pawns' deltas touch the same entity. With disjoint writes the
   per-entity result is order-independent, and the fixed ascending-id apply order
   pins the log order, so the result is deterministic. Execution is RNG-free (the
   only in-tick RNG, wander, lives in redeliberate, which stays sequential on the
   rare band), so no per-worker substreams are needed. pmap preserves input order,
   so the deltas arrive id-ascending.

   The memoized pathgrid/regions caches a parallel propose reads (sim.derived) are
   made idempotently: a concurrent miss works out the SAME value, so a worker
   always gets a correct grid and determinism holds (at worst a one-off redundant
   rebuild on the first tick after a grid change).

   ONE EXCEPTION to acting on the snapshot: a pawn about to finish a building. Its
   empty-site check read start-of-tick positions, and another pawn may step onto
   the site this same tick, which would seal it inside the wall. So those few
   deltas are thrown away, and their pawns propose again after everyone else has
   been applied, ascending by id against the world-so-far (the sequential path).

   INVARIANT: if a future job ever writes a target it did not reserve, two deltas
   could touch one entity and the later-applied (higher-id) write would clobber the
   earlier; parallel would then diverge from sequential (though it stays
   deterministic). reconcile-parallel-equals-sequential guards this in the suite.

   Fan-out is a CHUNKED fork-join (r/foldcat over a pawn vector, ~512 pawns per
   task), NOT pmap: per-pawn advance is cheap (a primed go-to is a glide step, no
   A*), so per-element futures would cost more coordination than they parallelize.
   r/foldcat preserves order, so the deltas stay id-ascending for a deterministic
   apply."
  [world advance-fn]
  (let [pawns  (vec (entity/pawns world))
        deltas (r/foldcat (r/map (fn [pawn] (let [d (advance-fn world pawn)]
                                              (if (raises-building? d) (:id pawn) d)))
                                 pawns))
        ;; a bare id marks a builder to re-propose last
        world' (reduce (fn [w d] (if (map? d) (apply-delta w d) w)) world deltas)]
    (reduce (fn [w id]
              (if-let [pawn (entity/entity w id)]
                (apply-delta w (advance-fn w pawn))
                w))
            world'
            (remove map? deltas))))

(def ^:const parallel-threshold
  "Pawn count at or above which `reconcile` fans out in parallel. Set to r/fold's
   chunk size: below it the fork-join would not split anyway, so the sequential
   path is both faster (no wrapper overhead) and the reference semantics, keeping
   small-world ticks (every test, ordinary colonies) bit-identical. Microbench
   (10 cores): parallel is ~1.5x on a cheap 10k-pawn glide tick and ~2.5x on a
   heavy 10k-pawn re-path tick, so the win grows with per-pawn work (the regime
   Phase 2/3 health + combat create). Revisit as per-pawn cost changes."
  512)

(defn reconcile
  "Drive every pawn's advance for one tick. Dispatches on pawn count: sequential
   (threaded, reference semantics) below parallel-threshold, parallel (frozen
   snapshot, propose then apply) at or above it. advance-jobs-system calls this."
  [world advance-fn]
  (if (< (count (get-in world [:kinds :pawn] #{})) (long parallel-threshold))
    (reconcile-sequential world advance-fn)
    (reconcile-parallel world advance-fn)))
