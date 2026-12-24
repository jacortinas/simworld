(ns sim.mood
  "Pawn mood, 0..1, higher is happier. RimWorld's rules and numbers.

   Two numbers. The TARGET is what a colonist's life is worth right now, pure and
   recomputed on read:

       target = clamp01(base + situational thoughts + memories + traits)

   The MOOD is where they are on the way there: stored on the pawn as :mood, one step
   closer each rare tick (`drift`). So a shock takes hours to sink in and a feast does not
   cure a bad week at once. Breakdowns and the UI read the mood; a pawn that has none yet
   is taken to be at its target.

   SITUATIONAL thoughts are code detectors over (world, pawn): hungry, tired, in pain.
   MEMORIES come from PAST events (a death, the calm after a breakdown): stored on the pawn
   as {:def :age}, resolved against thoughts.edn, aged on the rare band and dropped after
   their :duration. A trait's :mood-offset is for life."
  (:require [sim.defs   :as defs]
            [sim.health :as health]
            [sim.rooms  :as rooms]
            [sim.skill  :as skill]))

(set! *warn-on-reflection* true)

(def ^:private ^:const mood-base
  "The mood of somebody with no thoughts and no traits."
  0.32)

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
    (when (and snap x (not (rooms/indoors? world x y)))
      (let [set-in (min (- clock (long (:since snap 0))) (- (long (:until snap)) clock))
            depth  (/ (double set-in) (double cold-sets-in))]
        (cond (< depth 0.08) :chilly
              (< depth 0.58) :cold
              :else          :freezing)))))

(def ^:private skilled-work
  "Job type -> [the phase in which the hands are at work, the work type it is]. Walking to
   the work is not doing it. A new kind of job that trains a skill belongs here."
  {:construct   [:build :build]
   :build-roof  [:roof :build]
   :remove-roof [:unroof :build]
   :chop        [:chop :chop]
   :mine        [:mine :mine]
   :tend        [:tend :doctor]
   :research    [:work :research]})

(defn- passion-at-work
  "The passion `pawn` has for what their hands are doing right now; nil when idle."
  [pawn]
  (let [{:keys [type phase]}   (:job pawn)
        [work-phase work-type] (skilled-work type)]
    (when (and work-phase (= phase work-phase))
      (get-in pawn [:skills (skill/governing work-type) :passion]))))

(defn- starving?
  "Has `pawn` no food left in them, with malnutrition at stage `n`?"
  [pawn n]
  (and (health/starving? pawn) (= (long n) (health/malnutrition-stage pawn))))

(def situational
  "Situational thought registry (mirrors sim.stats' code-side bases): each is
   {:id :label :offset :when (fn [world pawn] -> bool)}. Bands of one need are exclusive,
   so only one of them fires. People go to eat at 30% food and to bed before 28% rest, so a
   colony with enough of both never sees those. The cold is the shelter payoff: a cold
   snap only bites pawns with open sky overhead."
  [;; one id, whatever the stage: sim.alerts goes by it
   {:id :starving :label "Dying of hunger"     :offset -0.44 :when (fn [_w p] (starving? p 4))}
   {:id :starving :label "Wasting away"        :offset -0.38 :when (fn [_w p] (starving? p 3))}
   {:id :starving :label "Weak from hunger"    :offset -0.32 :when (fn [_w p] (starving? p 2))}
   {:id :starving :label "Starving badly"      :offset -0.26 :when (fn [_w p] (starving? p 1))}
   {:id :starving :label "Starving"            :offset -0.20 :when (fn [_w p] (starving? p 0))}
   {:id :ravenous :label "Ravenously hungry" :offset -0.12 :when (fn [_w p] (< 0.0 (need p :food) 0.12))}
   {:id :hungry   :label "Hungry"            :offset -0.06
    :when (fn [_w p] (let [f (need p :food)] (and (<= 0.12 f) (< f 0.24))))}
   {:id :chilly   :label "Chilly"   :offset -0.04 :when (fn [w p] (= :chilly (chill w p)))}
   {:id :cold     :label "Cold"     :offset -0.08 :when (fn [w p] (= :cold (chill w p)))}
   {:id :freezing :label "Freezing" :offset -0.12 :when (fn [w p] (= :freezing (chill w p)))}
   {:id :exhausted :label "Exhausted" :offset -0.18 :when (fn [_w p] (< (need p :rest) 0.01))}
   {:id :tired     :label "Tired"     :offset -0.12
    :when (fn [_w p] (let [r (need p :rest)] (and (<= 0.01 r) (< r 0.14))))}
   {:id :drowsy    :label "Drowsy"    :offset -0.06
    :when (fn [_w p] (let [r (need p :rest)] (and (<= 0.14 r) (< r 0.28))))}
   ;; sim.health/pain is 0 for a pristine pawn, so these cost one keyword lookup each on
   ;; the healthy majority.
   {:id :mind-shattering-pain :label "Mind-shattering pain" :offset -0.20
    :when (fn [_w p] (<= 0.8 (health/pain p)))}
   {:id :intense-pain :label "Intense pain" :offset -0.15
    :when (fn [_w p] (let [x (health/pain p)] (and (<= 0.4 x) (< x 0.8))))}
   {:id :serious-pain :label "Serious pain" :offset -0.10
    :when (fn [_w p] (let [x (health/pain p)] (and (<= 0.15 x) (< x 0.4))))}
   {:id :minor-pain   :label "Minor pain"   :offset -0.05
    :when (fn [_w p] (< 0.0 (health/pain p) 0.15))}
   {:id :loved-work :label "Doing work they love" :offset 0.14
    :when (fn [_w p] (= :major (passion-at-work p)))}
   {:id :liked-work :label "Doing work they like" :offset 0.08
    :when (fn [_w p] (= :minor (passion-at-work p)))}
   ;; What a poor colony expects of life. RimWorld lowers this as the colony gets rich,
   ;; which needs a measure of wealth.
   {:id :expectations :label "Extremely low expectations" :offset 0.30
    :when (constantly true)}])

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
  "Pure: add memory thought `def-id` to `thoughts` (a vector of {:def :age} maps). Up to
   the def's :stack-limit (1 unless it says otherwise) each is a memory of its own; at the
   limit the oldest starts afresh instead. The single thought-writer helper, so the
   thought shape lives in one place."
  [thoughts def-id]
  (let [v    (vec thoughts)
        same (filterv #(= def-id (:def (v %))) (range (count v)))]
    (if (< (count same) (long (:stack-limit (defs/thought def-id) 1)))
      (conj v {:def def-id :age 0})
      (assoc-in v [(apply max-key #(long (:age (v %))) same) :age] 0))))

(def ^:const ^:private stack-falloff 0.75)

(defn- stacked
  "What `n` copies of a memory weigh against one: each counts for 3/4 of the one before."
  ^double [n]
  (/ (- 1.0 (Math/pow stack-falloff (double n))) (- 1.0 stack-falloff)))

(defn memory-thoughts
  "The pawn's memories resolved against thoughts.edn, one {:def :label :offset} per kind:
   several of a kind are one line (\"Colonist died x2\") with their joint offset. An
   unknown def is dropped (graceful). Pure; the details pane and the mood both read it."
  [pawn]
  (let [copies (frequencies (map :def (:thoughts pawn)))]
    (keep (fn [id]
            (when-let [d (defs/thought id)]
              (let [n (long (copies id))]
                {:def    id
                 :label  (cond-> (:label d) (< 1 n) (str " x" n))
                 :offset (* (double (:mood-offset d 0.0)) (stacked n))})))
          (distinct (map :def (:thoughts pawn))))))

(defn- memory-offset
  "Summed mood-offset across the pawn's active memory thoughts (0.0 if none)."
  ^double [pawn]
  (reduce (fn [^double a t] (+ a (double (:offset t)))) 0.0 (memory-thoughts pawn)))

(defn age-thoughts
  "Pure: age `pawn`'s memory thoughts by `by` ticks, dropping any now older than their
   def's :duration. Returns the new :thoughts vector (possibly empty). A def without
   a :duration never expires."
  [pawn by]
  (->> (:thoughts pawn)
       (keep (fn [{:keys [def age] :as t}]
               (let [age' (+ (long age) (long by))
                     dur  (:duration (defs/thought def))]
                 (when (or (nil? dur) (<= age' (long dur)))
                   (assoc t :age age')))))
       vec))

;; --- the two numbers ------------------------------------------------------

(defn target
  "The mood `pawn` is heading for, 0..1: base + situational thoughts + memories + traits.
   Pure, derived, never stored."
  ^double [world pawn]
  (let [offs (reduce (fn [^double a t] (+ a (double (:offset t))))
                     0.0
                     (active-thoughts world pawn))]
    (-> (+ (double mood-base) offs (memory-offset pawn) (trait-shift pawn))
        (max 0.0)
        (min 1.0))))

(defn mood
  "Pawn mood in 0..1, as it is now: what breakdowns and the UI read."
  ^double [world pawn]
  (double (or (:mood pawn) (target world pawn))))

;; Per rare tick, ten of which make an hour: spirits rise 12 points an hour and sink 8.
(def ^:const ^:private rise 0.012)
(def ^:const ^:private sink 0.008)

(defn drift
  "The mood `pawn` has one rare tick from now: a step toward the target, never past it."
  ^double [world pawn]
  (let [now  (mood world pawn)
        goal (target world pawn)]
    (if (< now goal)
      (min goal (+ now rise))
      (max goal (- now sink)))))
