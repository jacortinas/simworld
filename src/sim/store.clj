(ns sim.store
  "Columnar bulk access over entity storage: the SoA seam.

   Entities are stored AoS as {id entity-map} in (:entities world). This
   namespace exposes a COLUMNAR view (one field across many entities) so the hot
   per-tick numeric systems (needs decay now; health capacities and mood later)
   iterate a single field in bulk. The backing is the AoS map today, so this is
   pure seam: no behavior change, no perf change. The point is that systems speak
   COLUMNS, so a future array-backed column can swap in underneath them without
   touching any system code (the 'stable API, swap the implementation' play
   sim.entity's docstring already anticipates).

   Kind-scoped reads use the derived :kinds index (a per-kind sorted set of ids),
   so (column world :pawn :needs) is O(pawns), not O(all-entities), and iterates
   ASCENDING BY ID. That ordering is the determinism precondition for the future
   propose-reconcile parallel tick: every worker and the reconcile pass see
   entities in the same order.

   assoc-column writes NON-INDEX fields only. A :kind / :ticker-type / :id change
   must route through sim.entity's add/remove chokepoint to keep the :kinds and
   :schedule indexes in sync; ordinary field writes (:needs, later :health,
   :mood) touch neither index, so a direct bulk assoc is correct and cheap.

   No domain requires: this is a LOW namespace (it resolves ids via get-in), so
   nothing here can create a cycle with sim.entity, which will sit above it.")

(set! *warn-on-reflection* true)

(defn- kind-ids
  "Ascending id seq for `kind` from the derived :kinds index (a sorted set), or
   an empty seq if the kind/index is absent."
  [world kind]
  (get-in world [:kinds kind] #{}))

(defn reduce-column
  "Fold `f` over [id value] of `field` for every `kind` entity that HAS that
   field, ascending by id. (f acc id value) -> acc. Entities missing `field` (or
   missing from :entities) are skipped, so the fold sees only real column cells."
  [world kind field f init]
  (reduce (fn [acc id]
            (let [e (get-in world [:entities id])]
              (if (and e (contains? e field))
                (f acc id (get e field))
                acc)))
          init
          (kind-ids world kind)))

(defn column
  "The {id value} map of `field` across `kind` entities that have it. Insertion
   order follows the ascending-id fold; callers that need order should treat the
   result as the seq (reduce-column) rather than relying on map ordering."
  [world kind field]
  (reduce-column world kind field (fn [m id v] (assoc m id v)) {}))

(defn assoc-column
  "Bulk-write `field` for many ids from `id->val` (a map {id newval}) in a single
   pass over :entities. NON-INDEX fields only (see ns doc). Ids absent from
   :entities are skipped (an entity removed this tick can't be written). Returns
   the updated world."
  [world field id->val]
  (update world :entities
          (fn [es]
            (reduce-kv (fn [es id v]
                         (if (contains? es id)
                           (assoc-in es [id field] v)
                           es))
                       es
                       id->val))))
