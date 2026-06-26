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

   Five closed verbs cover every write in the six job defmethods:
     :update   merge fields onto an entity          -> update-entity merge
     :assoc-in set one nested path                  -> update-entity assoc-in
     :tally    add to a nested numeric path (COMMUTATIVE: the one un-reserved
               multi-writer field, a blueprint's :delivered) -> update-in (fnil + 0)
     :remove   delete an entity                     -> remove-entity
     :add      insert an entity                     -> add-entity (honors an
               existing :id, so construct-promotion's id reuse works)

   Three rules: (1) the DELTA's ops VECTOR is the atomic unit (a pawn's whole
   delta applies before the next pawn's), so a two-entity write lands together
   without a transaction primitive; (2) ops apply IN VECTOR ORDER, so
   remove-before-add (promotion id reuse) and same-id sequencing need no sort;
   (3) every op routes through the sim.entity chokepoint, so :kinds/:schedule stay
   coherent and a stale id degrades to a no-op (never an NPE)."
  (:require
   [sim.entity :as entity]
   [sim.log    :as log]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Op constructors and delta combinators. Plain data; named so callers can't
;; typo an op key.
;; ---------------------------------------------------------------------------

(defn update-op   [id fields]     {:op :update   :id id :fields fields})
(defn assoc-in-op [id path value] {:op :assoc-in :id id :path path :value value})
(defn tally-op    [id path by]    {:op :tally    :id id :path path :by by})
(defn remove-op   [id]            {:op :remove   :id id})
(defn add-op      [entity]        {:op :add      :entity entity})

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

(defn prepend-op
  "Prepend `op` to delta `d`'s ops (used by the movement roll branch to force the
   completed-segment :move clear ahead of whatever the next step proposes)."
  [d op]
  (update d :ops #(into [op] %)))

;; ---------------------------------------------------------------------------
;; Application.
;; ---------------------------------------------------------------------------

(defn apply-op
  "Apply one op to the world through the entity chokepoint. A stale id is a no-op
   (update-entity/remove-entity guard on presence), never an NPE."
  [world {:keys [op id fields path value by entity]}]
  (case op
    :update   (entity/update-entity world id merge fields)
    :assoc-in (entity/update-entity world id assoc-in path value)
    :tally    (entity/update-entity world id update-in path (fnil + 0) by)
    :remove   (entity/remove-entity world id)
    :add      (entity/add-entity world entity)))

(defn apply-delta
  "Apply ONE pawn's delta: its ops IN VECTOR ORDER, then its log entries in order."
  [world {:keys [ops log]}]
  (as-> world w
    (reduce apply-op w (or ops []))
    (reduce log/append w (or log []))))

(defn reconcile
  "Drive every pawn ascending-by-id, applying each delta to the THREADED
   world-so-far before the next pawn proposes. `(advance-fn world pawn) -> delta`.
   Sequential and threaded, so each pawn observes earlier pawns' same-tick writes
   exactly as the old reduce-threading did => bit-identical. Re-fetches each pawn
   from the world-so-far (an earlier delta may have changed it); a pawn removed
   mid-reconcile is skipped."
  [world advance-fn]
  (reduce (fn [w stale]
            (if-let [pawn (entity/entity w (:id stale))]
              (apply-delta w (advance-fn w pawn))
              w))
          world
          (entity/pawns world)))
