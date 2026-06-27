(ns sim.mood
  "Derived pawn mood: a PURE 0..1 aggregate, recomputed on read, never stored
   (the same discipline as sim.stats). Higher is happier.

       mood = clamp01(base + Sum(active situational offsets) + trait shift)

   SITUATIONAL thoughts are code detectors over (world, pawn) (hungry today; tired/
   bored/in-darkness/cramped-room as their remedies arrive), each a labelled mood
   nudge. MEMORY thoughts (stored on the pawn, decaying) layer in next; this first
   slice carries NO new pawn state, so it is immediately live for every existing
   pawn. Trait shift reuses the `:mood-offset` already on the optimist/pessimist
   trait defs (resources/defs/traits.edn).

   Only mental breaks consume mood (next sub-increment); the inspect panel shows it
   so the player can SEE why a colonist is unhappy (the apophenia hook). Depends only
   on sim.defs, like sim.stats."
  (:require [sim.defs :as defs]))

(set! *warn-on-reflection* true)

(def ^:private ^:const mood-base
  "Neutral midpoint a trait-less, well-kept colonist sits at. Situational thoughts
   and traits nudge around it; tune in play."
  0.5)

(defn- need
  "Pawn's `k` need in 0..1; a missing need reads as full (1.0), so a bare pawn is
   never spuriously unhappy."
  ^double [pawn k]
  (double (get-in pawn [:needs k] 1.0)))

(def situational
  "Situational thought registry (mirrors sim.stats' code-side bases): each is
   {:id :label :offset :when (fn [world pawn] -> bool)}. The detector reads the
   world (forward-compat: most future thoughts need it) and the magnitude is the
   mood nudge. Bands are exclusive where they stack (Starving vs Hungry) so only one
   fires. Memory thoughts (thoughts.edn) extend this next."
  [{:id :starving :label "Starving" :offset -0.30 :when (fn [_w p] (< (need p :food) 0.10))}
   {:id :hungry   :label "Hungry"   :offset -0.12 :when (fn [_w p] (<= 0.10 (need p :food) 0.30))}])

(defn active-thoughts
  "Situational thoughts currently affecting `pawn`, each {:id :label :offset}.
   Pure; the order follows the `situational` registry (highest-severity first)."
  [world pawn]
  (filterv (fn [t] ((:when t) world pawn)) situational))

(defn- trait-shift
  "Summed `:mood-offset` across the pawn's traits (0.0 if none). Traits are bare
   keywords on the pawn (the shape sim.stats/sim.inspect already assume)."
  ^double [pawn]
  (reduce (fn [^double acc t] (+ acc (double (:mood-offset (defs/trait t) 0.0))))
          0.0
          (:traits pawn)))

(defn mood
  "Pawn mood in 0..1: clamp(base + Sum(active situational offsets) + trait shift).
   Pure, derived, never stored. Mental breaks gate on this next sub-increment."
  ^double [world pawn]
  (let [offs (reduce (fn [^double a t] (+ a (double (:offset t))))
                     0.0
                     (active-thoughts world pawn))]
    (-> (+ (double mood-base) offs (trait-shift pawn))
        (max 0.0)
        (min 1.0))))
