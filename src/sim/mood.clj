(ns sim.mood
  "Derived pawn mood: a PURE 0..1 aggregate, recomputed on read, never stored
   (the same discipline as sim.stats). Higher is happier.

       mood = clamp01(base + Sum(active situational offsets) + trait shift)

   SITUATIONAL thoughts are code detectors over (world, pawn) (hungry, tired;
   bored/in-darkness/cramped-room as their remedies arrive), each a labelled mood
   nudge. MEMORY thoughts (stored on the pawn as {:def :age}, decaying) come from
   PAST events (a meal, post-break catharsis), resolved against thoughts.edn, aged
   on the rare band, dropped at their :duration. Trait shift reuses the `:mood-offset`
   already on the optimist/pessimist trait defs (resources/defs/traits.edn).

   Only mental breaks consume mood (next sub-increment); the inspect panel shows it
   so the player can SEE why a colonist is unhappy (the apophenia hook). Depends on
   sim.defs (content) and sim.roof (the cold's shelter signal)."
  (:require [sim.defs   :as defs]
            [sim.health :as health]
            [sim.roof   :as roof]))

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

(def ^:const ^:private cold-sets-in
  "Ticks a cold snap takes to reach its worst, and to ease off again at its end."
  6000)

(defn- chill
  "How cold `pawn` is, :chilly, :cold or :freezing: under the open sky in a cold snap,
   by how far it has set in. nil otherwise. (The snap is read straight from the world's
   :active-incidents, so mood stays decoupled from sim.storyteller.)

   RimWorld goes by degrees below comfort: a snap takes 20 off, and the stages lie 10
   apart. Without temperatures this takes the middle of the season a snap can come in."
  [world pawn]
  (let [clock (long (:clock world 0))
        snap  (some (fn [{:keys [def until] :as active}]
                      (when (and (= :cold-snap def) (< clock (long until))) active))
                    (:active-incidents world))
        [x y] (:pos pawn)]
    (when (and snap x (roof/outdoors? world x y))
      (let [set-in (min (- clock (long (:since snap 0))) (- (long (:until snap)) clock))
            depth  (/ (double set-in) (double cold-sets-in))]
        (cond (< depth 0.08) :chilly
              (< depth 0.58) :cold
              :else          :freezing)))))

(def situational
  "Situational thought registry (mirrors sim.stats' code-side bases): each is
   {:id :label :offset :when (fn [world pawn] -> bool)}. The detector reads the
   world (forward-compat: most future thoughts need it) and the magnitude is the
   mood nudge. Bands are exclusive where they stack (Starving vs Hungry) so only one
   fires. Memory thoughts (thoughts.edn) extend this next. The cold is the shelter
   payoff: a cold snap only bites pawns with open sky overhead."
  [{:id :starving :label "Starving" :offset -0.30 :when (fn [_w p] (< (need p :food) 0.10))}
   {:id :hungry   :label "Hungry"   :offset -0.12 :when (fn [_w p] (<= 0.10 (need p :food) 0.30))}
   {:id :chilly   :label "Chilly"   :offset -0.04 :when (fn [w p] (= :chilly (chill w p)))}
   {:id :cold     :label "Cold"     :offset -0.08 :when (fn [w p] (= :cold (chill w p)))}
   {:id :freezing :label "Freezing" :offset -0.12 :when (fn [w p] (= :freezing (chill w p)))}
   {:id :exhausted :label "Exhausted" :offset -0.08 :when (fn [_w p] (< (need p :rest) 0.10))}
   {:id :tired     :label "Tired"     :offset -0.03 :when (fn [_w p] (<= 0.10 (need p :rest) 0.30))}
   ;; Pain bands (exclusive, like Starving vs Hungry): sim.health/pain is 0 for
   ;; a pristine pawn, so these cost one keyword lookup on the healthy majority.
   {:id :severe-pain :label "In severe pain" :offset -0.20
    :when (fn [_w p] (>= (health/pain p) 0.4))}
   {:id :in-pain     :label "In pain"        :offset -0.08
    :when (fn [_w p] (< 0.0 (health/pain p) 0.4))}])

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

;; --- memory thoughts (stored on the pawn as {:def :age}, decaying) --------

(defn add-thought
  "Pure: add memory thought `def-id` to `thoughts` (a vector of {:def :age} maps).
   If one of the same def is already present, REFRESH its age to 0 (re-triggering a
   thought renews it rather than stacking unbounded); else append a fresh {:def
   :age 0}. The single thought-writer helper: sim.job (eating) and sim.mental (post-
   break catharsis) both call it, so the thought shape lives in one place."
  [thoughts def-id]
  (let [v (vec thoughts)]
    (if (some #(= def-id (:def %)) v)
      (mapv (fn [t] (if (= def-id (:def t)) (assoc t :age 0) t)) v)
      (conj v {:def def-id :age 0}))))

(defn memory-thoughts
  "The pawn's active memory thoughts as {:def :age :label :offset}, each stored
   {:def :age} resolved against thoughts.edn. An unknown def is dropped (graceful).
   Pure; the inspect pane and the mood aggregate both read it."
  [pawn]
  (keep (fn [{:keys [def age]}]
          (when-let [d (defs/thought def)]
            {:def def :age age :label (:label d) :offset (double (:mood-offset d 0.0))}))
        (:thoughts pawn)))

(defn- memory-offset
  "Summed mood-offset across the pawn's active memory thoughts (0.0 if none)."
  ^double [pawn]
  (reduce (fn [^double a t] (+ a (double (:offset t)))) 0.0 (memory-thoughts pawn)))

(defn age-thoughts
  "Pure: age `pawn`'s memory thoughts by `by` ticks, dropping any that reached their
   def's :duration. Returns the new :thoughts vector (possibly empty). A def without
   a :duration never expires."
  [pawn by]
  (->> (:thoughts pawn)
       (keep (fn [{:keys [def age] :as t}]
               (let [age' (+ (long age) (long by))
                     dur  (:duration (defs/thought def))]
                 (when (or (nil? dur) (< age' (long dur)))
                   (assoc t :age age')))))
       vec))

(defn mood
  "Pawn mood in 0..1: clamp(base + situational offsets + memory-thought offsets +
   trait shift). Pure, derived, never stored. Mental breaks gate on this."
  ^double [world pawn]
  (let [offs (reduce (fn [^double a t] (+ a (double (:offset t))))
                     0.0
                     (active-thoughts world pawn))]
    (-> (+ (double mood-base) offs (memory-offset pawn) (trait-shift pawn))
        (max 0.0)
        (min 1.0))))
