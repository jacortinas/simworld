(ns sim.pawngen
  "Deterministic pawn generation: name, gender, age, backstory, traits, skills.
   Pure and seedable (rng-state in, [value state'] out), so a seeded colony
   reproduces, the same SplitMix64 discipline the rest of sim-time randomness
   follows (sim.rng). Content (name pools, traits, skills, backstories) lives in
   sim.defs; this namespace only rolls dice over it.

   The generated identity is INSTANCE state on the pawn (it overwrites the
   colonist def's empty :traits/:skills templates); the content it draws from is
   immutable defs. That keeps the content/state split: defs never enter the world,
   the rolled result does.

   DETERMINISM NOTE: every draw is over a SORTED id seq (map key order is
   unspecified), so a same-seed roll is reproducible regardless of registry
   iteration order, the same reason reservations sort by id."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.look :as look]
   [sim.rng    :as rng]))

(set! *warn-on-reflection* true)

(def ^:private ^:const min-age 19)
(def ^:private ^:const max-age 65)
(def ^:private ^:const max-traits 3)
(def ^:private ^:const skill-cap 20)

;; Passion weights by repetition: ~60% none, ~30% minor, ~10% major.
(def ^:private passions
  [:none :none :none :none :none :none :minor :minor :minor :major])

(defn- sorted-ids
  "Sorted vector of ids in def `category` (deterministic order before a seeded pick)."
  [category]
  (vec (sort (keys (defs/all category)))))

(defn- roll-gender [state] (rng/pick state [:male :female]))

(defn- roll-name
  "First name from the gendered pool + a family name, joined."
  [state gender]
  (let [[first  s1] (rng/pick state  (:names (defs/name-pool gender)))
        [family s2] (rng/pick s1     (:names (defs/name-pool :family)))]
    [(str first " " family) s2]))

(defn- roll-age [state]
  (let [[n s'] (rng/next-int state (inc (- max-age min-age)))]
    [(+ min-age n) s']))

(defn- slot-ids
  "Sorted backstory ids for `slot` (:childhood / :adulthood)."
  [slot]
  (->> (defs/all :backstory)
       (keep (fn [[id e]] (when (= slot (:slot e)) id)))
       sort
       vec))

(defn- roll-backstory [state]
  (let [[c s1] (rng/pick state (slot-ids :childhood))
        [a s2] (rng/pick s1    (slot-ids :adulthood))]
    [{:childhood c :adulthood a} s2]))

(defn- roll-traits
  "Pick 1..max-traits distinct, non-conflicting trait ids (a set)."
  [state]
  (let [ids    (sorted-ids :trait)
        [n0 s0] (rng/next-int state max-traits)
        target  (inc n0)]                       ; 1..max-traits
    (loop [chosen #{} blocked #{} s s0 tries 0]
      (if (or (>= (count chosen) target) (>= tries (* 4 max-traits)))
        [chosen s]
        (let [[tid s'] (rng/pick s ids)]
          (if (or (chosen tid) (blocked tid))
            (recur chosen blocked s' (inc tries))
            (recur (conj chosen tid)
                   (into blocked (:conflicts (defs/trait tid)))
                   s' (inc tries))))))))

(defn- backstory-gains
  "Summed :skill-gains across a pawn's childhood + adulthood backstories."
  [backstory]
  (merge-with +
              (:skill-gains (defs/backstory (:childhood backstory)))
              (:skill-gains (defs/backstory (:adulthood backstory)))))

(defn- roll-skills
  "Roll every skill: base 0..6 + the backstory gain for that skill, clamped to
   0..skill-cap, plus a passion. Returns [skills-map state'] where each value is
   {:level int :passion kw :xp 0.0}."
  [state backstory]
  (let [gains (backstory-gains backstory)]
    (reduce (fn [[m s] sk]
              (let [[base s1] (rng/next-int s 7)            ; 0..6
                    [pass s2] (rng/pick s1 passions)
                    level     (min skill-cap (+ base (long (get gains sk 0))))]
                [(assoc m sk {:level level :passion pass :xp 0.0}) s2]))
            [{} state]
            (sorted-ids :skill))))

(defn generate
  "Generate pawn identity FIELDS from rng `state`. Returns [fields state'] where
   fields = {:name :gender :age :backstory :traits :skills}. Pure + deterministic:
   the same state yields the same colonist."
  [state]
  (let [[gender s1] (roll-gender state)
        [bs     s2] (roll-backstory s1)
        [nm     s3] (roll-name s2 gender)
        [age    s4] (roll-age s3)
        [traits s5] (roll-traits s4)
        [skills s6] (roll-skills s5 bs)]
    [{:name nm :gender gender :age age :backstory bs :traits traits :skills skills} s6]))

(defn- starting-needs
  "How fed, rested and amused the colonist `fields` arrives: each need with a :start range
   (needs.edn) rolled from who they are, so that a new colony does not tire in step."
  [fields]
  (let [seed (look/identity-seed fields)]
    (into {}
          (for [k     (defs/ids :need)
                :let  [[lo hi] (:start (defs/need k))]
                :when lo]
            [k (+ (double lo)
                  (* (- (double hi) (double lo))
                     (double (first (rng/next-double (rng/derive-seed seed (hash k)))))))]))))

(defn pawn
  "Generate a fully-realized colonist entity (id-less, mint-at-add) at `pos` from
   rng `state`. Returns [pawn-entity state']. The generated identity overwrites the
   colonist def's empty :traits/:skills templates. The look and the starting needs come
   from the identity, not from `state`, so tuning them never changes who is generated."
  [state pos]
  (let [[fields s'] (generate state)]
    [(-> (merge (entity/make-pawn (:name fields) pos) fields)
         (assoc :look (look/roll fields))
         (update :needs merge (starting-needs fields)))
     s']))
