(ns sim.mood
  "Pawn mood, 0..1, higher is happier. RimWorld's rules and numbers.

   Two numbers. The TARGET is what a colonist's life is worth right now, pure and
   recomputed on read:

       target = clamp01(base + situational thoughts + memories + traits + the terms of the game)

   The MOOD is where they are on the way there: stored on the pawn as :mood, one step
   closer each rare tick (`drift`). So a shock takes hours to sink in and a feast does not
   cure a bad week at once. Breakdowns and the UI read the mood; a pawn that has none yet
   is taken to be at its target.

   SITUATIONAL thoughts are what holds right now: hungry, tired, in pain. Each system says
   what it weighs on people at the point :mood; the body's own are here.
   MEMORIES come from PAST events (a death, the calm after a breakdown): stored on the pawn
   as {:def :age}, resolved against thoughts.edn, aged on the rare band and dropped after
   their :duration. A trait's :mood-offset is for life."
  (:require [sim.defs   :as defs]
            [sim.health :as health]
            [sim.plug   :as plug]
            [sim.record :as record]
            [sim.skill  :as skill]
            [sim.terms  :as terms]))

(set! *warn-on-reflection* true)

(def ^:private ^:const mood-base
  "The mood of somebody with no thoughts and no traits."
  0.32)

(defn- need
  "Pawn's `k` need in 0..1; a missing need reads as full (1.0), so a bare pawn is
   never spuriously unhappy."
  ^double [pawn k]
  (double (get-in pawn [:needs k] 1.0)))

;; Job type, the phase in which the hands are at work, and the work type it is. Walking to the
;; work is not doing it.
(plug/add-all! :work/skilled
  [{:id :construct   :phase :build  :work :build}
   {:id :build-roof  :phase :roof   :work :build}
   {:id :remove-roof :phase :unroof :work :build}
   {:id :chop        :phase :chop   :work :chop}
   {:id :sow         :phase :sow    :work :grow}
   {:id :mine        :phase :mine   :work :mine}
   {:id :tend        :phase :tend   :work :doctor}
   {:id :research    :phase :work   :work :research}])

(defn- passion-at-work
  "The passion `pawn` has for what their hands are doing right now; nil when idle."
  [pawn]
  (let [{:keys [type phase]} (:job pawn)
        skilled              (when type (plug/entry :work/skilled type))]
    (when (and skilled (= phase (:phase skilled)))
      (get-in pawn [:skills (skill/governing (:work skilled)) :passion]))))

(defn- starving?
  "Has `pawn` no food left in them, with malnutrition at stage `n`?"
  [pawn n]
  (and (health/starving? pawn) (= (long n) (health/malnutrition-stage pawn))))

(defn- worst-wound
  "The fact that `pawn`'s worst wound is from, if most of what hurts them is wounds, and not the cold."
  [_world pawn]
  (when (< (* 2.0 (health/pain (dissoc pawn :health))) (health/pain pawn))
    (:from (first (health/worst-first pawn)))))

(defn- no-food "The fact that `pawn` has been without food for so long." [world pawn]
  (record/now world [:hungry (:id pawn)]))

(def ^:private of-the-body
  "Situational thoughts, each {:id :label :offset :when (fn [world pawn] -> bool)}. Bands of one need are exclusive,
   so only one of them fires. :says is what the player is told about it, with links as in
   topics.edn, and :from finds the fact in the record that it comes from (`because-of`). People go
   to eat at 30% food and to bed before 28% rest, so a colony with enough of both never sees those."
  [;; one id, whatever the stage: sim.alerts goes by it
   {:id :starving :label "Dying of hunger" :offset -0.44 :says "There is no [food](food) they can get to."
    :from no-food :when (fn [_w p] (starving? p 4))}
   {:id :starving :label "Wasting away" :offset -0.38 :says "There is no [food](food) they can get to."
    :from no-food :when (fn [_w p] (starving? p 3))}
   {:id :starving :label "Weak from hunger" :offset -0.32 :says "There is no [food](food) they can get to."
    :from no-food :when (fn [_w p] (starving? p 2))}
   {:id :starving :label "Starving badly" :offset -0.26 :says "There is no [food](food) they can get to."
    :from no-food :when (fn [_w p] (starving? p 1))}
   {:id :starving :label "Starving" :offset -0.20 :says "There is no [food](food) they can get to."
    :from no-food :when (fn [_w p] (starving? p 0))}
   {:id :ravenous :label "Ravenously hungry" :offset -0.12 :says "They go to eat under 30. Is there [food](food)?"
    :when (fn [_w p] (< 0.0 (need p :food) 0.12))}
   {:id :hungry   :label "Hungry" :offset -0.06
    :says "They go to eat under 30. Is there [food](food)?"
    :when (fn [_w p] (let [f (need p :food)] (and (<= 0.12 f) (< f 0.24))))}
   {:id :exhausted :label "Exhausted" :offset -0.18 :says "They need to [sleep](free-bed)."
    :when (fn [_w p] (< (need p :rest) 0.01))}
   {:id :tired     :label "Tired" :offset -0.12
    :says "They need to [sleep](free-bed)."
    :when (fn [_w p] (let [r (need p :rest)] (and (<= 0.01 r) (< r 0.14))))}
   {:id :drowsy    :label "Drowsy" :offset -0.06
    :says "They need to [sleep](free-bed)."
    :when (fn [_w p] (let [r (need p :rest)] (and (<= 0.14 r) (< r 0.28))))}
   ;; sim.health/pain is 0 for a pristine pawn, so these cost one keyword lookup each on
   ;; the healthy majority.
   {:id :mind-shattering-pain :label "Mind-shattering pain" :offset -0.20
    :says "From their wounds. [Treatment](treatment) helps them close."
    :from worst-wound :when (fn [_w p] (<= 0.8 (health/pain p)))}
   {:id :intense-pain :label "Intense pain" :offset -0.15
    :says "From their wounds. [Treatment](treatment) helps them close."
    :from worst-wound :when (fn [_w p] (let [x (health/pain p)] (and (<= 0.4 x) (< x 0.8))))}
   {:id :serious-pain :label "Serious pain" :offset -0.10
    :says "From their wounds. [Treatment](treatment) helps them close."
    :from worst-wound :when (fn [_w p] (let [x (health/pain p)] (and (<= 0.15 x) (< x 0.4))))}
   {:id :minor-pain   :label "Minor pain" :offset -0.05
    :says "From their wounds. [Treatment](treatment) helps them close."
    :from worst-wound :when (fn [_w p] (< 0.0 (health/pain p) 0.15))}
   {:id :loved-work :label "Doing work they love" :offset 0.14
    :says "Only while they are at it. See [who does what](work)."
    :when (fn [_w p] (= :major (passion-at-work p)))}
   {:id :liked-work :label "Doing work they like" :offset 0.08
    :says "Only while they are at it. See [who does what](work)."
    :when (fn [_w p] (= :minor (passion-at-work p)))}])

(plug/add! :mood {:id       :body
                  :order    10
                  :thoughts (fn [world pawn]
                              (filterv (fn [t] ((:when t) world pawn)) of-the-body))})

;; What a poor colony expects of life. RimWorld lowers this as the colony gets rich, which needs a
;; measure of wealth: whoever has one plugs in before this.
(plug/add! :expects {:id :poor-colony :order 1000000
                     :expects (constantly {:label "Extremely low expectations" :offset 0.30
                                           :says "A poor colony, and nobody expects more of it."})})

(defn- expectations
  "What `pawn` expects of life here, as a thought: the first answer there is."
  [world pawn]
  (when-let [thought (some (fn [{:keys [expects]}] (expects world pawn)) (plug/entries :expects))]
    [(assoc thought :id :expectations :always? true)]))

(plug/add! :mood {:id :expectations :order 12 :thoughts expectations})

(def ^:private of-the-body-by-id (group-by :id of-the-body))

(defn feels?
  "Does thought `id` of the body (`of-the-body`) weigh on `pawn` now? Like looking for it among
   the `active-thoughts`, without working out all the others."
  [world pawn id]
  (boolean (some (fn [t] ((:when t) world pawn)) (of-the-body-by-id id))))

(defn active-thoughts
  "Situational thoughts currently affecting `pawn`, each {:id :label :offset}, from every
   system that has some."
  [world pawn]
  (into [] (mapcat (fn [{:keys [thoughts]}] (thoughts world pawn))) (plug/entries :mood)))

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
   limit the oldest starts afresh instead. `from` is the id of the fact it is of, if there is one
   (sim.record). The single thought-writer helper, so the thought shape lives in one place."
  [thoughts def-id & [from]]
  (let [v    (vec thoughts)
        new  (cond-> {:def def-id :age 0} from (assoc :from from))
        same (filterv #(= def-id (:def (v %))) (range (count v)))]
    (if (< (count same) (long (:stack-limit (defs/thought def-id) 1)))
      (conj v new)
      (assoc v (apply max-key #(long (:age (v %))) same) new))))

(defn- stacked
  "What `n` copies of a memory weigh against one, when each counts for `falloff` of the one
   before."
  ^double [^long n ^double falloff]
  (reduce + 0.0 (take n (iterate #(* falloff (double %)) 1.0))))

(defn memory-thoughts
  "The pawn's memories resolved against thoughts.edn, one {:def :label :offset} per kind:
   several of a kind are one line (\"Colonist died x2\") with their joint offset; :left is how many
   ticks the last of them has still to go, :from the facts they are of. An
   unknown def is dropped (graceful). Pure; the pane of a colonist and the mood both read it."
  [pawn]
  (let [copies (frequencies (map :def (:thoughts pawn)))]
    (keep (fn [id]
            (when-let [d (defs/thought id)]
              (let [n (long (copies id))]
                {:def    id
                 :label  (cond-> (:label d) (< 1 n) (str " x" n))
                 :says   (:says d)
                 :from   (keep #(when (= id (:def %)) (:from %)) (:thoughts pawn))
                 :left   (when-let [lasts (:duration d)]
                           (- (long lasts) (long (reduce min (keep #(when (= id (:def %)) (:age %)) (:thoughts pawn))))))
                 :offset (* (double (:mood-offset d 0.0)) (stacked n (:stack-falloff d 0.75)))})))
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

(defn- by-the-terms
  "What the terms of the game give everybody in the colony, or take from them (sim.terms)."
  ^double [world pawn]
  (if (:faction pawn) 0.0 (double (terms/value world :mood))))

(defn target
  "The mood `pawn` is heading for, 0..1: base + situational thoughts + memories + traits + the terms.
   Pure, derived, never stored."
  ^double [world pawn]
  (let [offs (reduce (fn [^double a t] (+ a (double (:offset t))))
                     0.0
                     (active-thoughts world pawn))]
    (-> (+ (double mood-base) offs (memory-offset pawn) (trait-shift pawn) (by-the-terms world pawn))
        (max 0.0)
        (min 1.0))))

(defn mood
  "Pawn mood in 0..1, as it is now: what breakdowns and the UI read."
  ^double [world pawn]
  (double (or (:mood pawn) (target world pawn))))

(defn reasons
  "All that `target` is made of, [{:label :offset :says :left} ...]: what weighs on `pawn` first, the
   heaviest of it at the top, then what cheers them. It adds up, but for the ends of the scale. What
   is there whatever happens to them is :always?."
  [world pawn]
  (->> (concat (active-thoughts world pawn)
               (memory-thoughts pawn)
               (keep #(let [{:keys [label mood-offset]} (defs/trait %)]
                        (when mood-offset {:label label :offset mood-offset :always? true :says "It is how they are."}))
                     (sort (:traits pawn)))
               [{:label "To begin with" :offset mood-base :always? true :says "Everybody starts from here."}
                {:label "Difficulty" :offset (by-the-terms world pawn) :always? true :says "It was chosen, and can be chosen again in the menu."}])
       (remove #(zero? (double (:offset %))))
       (sort-by (fn [{:keys [offset label]}]
                  (let [o (double offset)] [(if (neg? o) 0 1) (- (Math/abs o)) label])))))

(defn burdens
  "What weighs most on `pawn` of all that has happened to them, three of the `reasons` at most."
  [world pawn]
  (into [] (comp (take-while #(neg? (double (:offset %)))) (remove :always?) (take 3)) (reasons world pawn)))

(defn because-of
  "The ids of the facts that `reason`, one of the `reasons` why `pawn` feels as they do, comes from."
  [world pawn {:keys [from]}]
  (cond (fn? from)         (remove nil? [(from world pawn)])
        (sequential? from) from
        from               [from]))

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
