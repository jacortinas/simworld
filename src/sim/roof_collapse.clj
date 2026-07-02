(ns sim.roof-collapse
  "Roof collapse: the cave-in. When a holder is removed (a wall deconstructed, rock
   mined out), any roof tile that loses support (sim.roof-support) falls. Because a
   pawn never BUILDS unsupportable roof (sim.roof-plan intersects pending with the
   supported set), collapse fires ONLY on removal, so in steady state this is a
   no-op.

   A collapsing tile: drops to open sky (roof -> nil), dumps a stone-chunk rubble
   pile, and rattles any pawn standing under it with a `:roof-collapse` memory
   thought (a mood hit) plus CRUSH DAMAGE (sim.health/apply-damage: a seeded
   coverage-weighted body part takes a :crush hediff; a brain hit kills).

   A normal-band system, self-throttled to every `check-interval` ticks: the
   support field it reads is memoized on PathGrid identity, so a tick with no holder
   change is cheap, and a real cave-in lands within ~1 s of the dig. PURE
   (world -> world); deterministic (doomed cells processed in sorted order, rubble
   ids mint in that order, and the crush part-pick derives from
   (rng-seed, clock, cell, pawn-id), so same-seed runs wound identically)."
  (:require
   [sim.entity       :as entity]
   [sim.health       :as health]
   [sim.log          :as log]
   [sim.mood         :as mood]
   [sim.rng          :as rng]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]))

(set! *warn-on-reflection* true)

(def ^:const ^:private check-interval 30)   ; ~1 s; collapse is a no-op unless a holder changed
(def ^:const ^:private rubble-yield 5)      ; stone chunks a collapsed tile leaves
(def ^:const ^:private crush-severity 12.0) ; hediff severity a falling roof deals

(defn collapse-cell
  "Cave in roof tile `cell`: clear its roof, drop rubble, log it, and give any
   pawn standing on it the `:roof-collapse` thought plus :crush damage to a
   seeded body part (the Phase 2 hook; a vital hit kills on the spot, in which
   case the thought is moot, apply-damage's kill removed the pawn). Returns
   world'."
  [world [cx cy :as cell]]
  (let [crushed (filterv #(= cell (:pos %)) (entity/pawns world))
        world'  (-> world
                    (roof/set-roof-in cx cy nil)
                    (entity/add-entity (entity/make-item :stone cell rubble-yield))
                    (log/append {:type :roof/collapse :cell cell
                                 :crushed (mapv :id crushed)}))]
    (reduce (fn [w p]
              (-> w
                  (entity/update-entity (:id p) update :thoughts mood/add-thought :roof-collapse)
                  (health/apply-damage (:id p) :crush crush-severity
                                       (rng/derive-seed (:rng-seed w 0) (:clock w 0)
                                                        cx cy (:id p)))))
            world'
            crushed)))

(defn roof-collapse-system
  "Normal + self-throttled (every check-interval ticks): cave in every roof tile
   that has lost support. Sorted order keeps the rubble-id mint deterministic."
  [world _due]
  (if (zero? (mod (long (:clock world)) (long check-interval)))
    (reduce collapse-cell world (sort (roof-support/unsupported-roof-cells world)))
    world))
