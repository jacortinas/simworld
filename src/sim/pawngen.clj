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

   The rules are RimWorld's: most colonists are of working age and nobody is under 14,
   skill comes from the past they had and grows with the years, and passions go to what
   somebody is good at.

   DETERMINISM NOTE: every draw is over a SORTED id seq (map key order is
   unspecified), so a same-seed roll is reproducible regardless of registry
   iteration order, the same reason reservations sort by id."
  (:require
   [clojure.string :as str]
   [sim.curve  :as curve]
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.look :as look]
   [sim.rng    :as rng]))

(set! *warn-on-reflection* true)

(def ^:private ^:const max-traits 3)
(def ^:private ^:const skill-cap 20)
(def ^:private ^:const adult-from 20)   ; the age from which somebody has a grown-up past too

(def ^:private age-weight
  "How likely each age is."
  [[14 0] [16 100] [50 100] [60 30] [70 18] [80 10] [90 3] [100 0]])

(def ^:private child-share
  "How much of a skill somebody not yet grown up has of it."
  [[3 0.2] [18 1.0]])

(def ^:private age-reach
  "The most that the years can multiply a skill by."
  [[10 0.7] [35 1.0] [60 1.6]])

(def ^:private squeeze
  "Rolled skill -> level: past 10, each further level takes more."
  [[0 0] [10 10] [20 16] [27 20]])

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

(defn- free-name
  "`full`, a name out of the pool of `gender`; but if its first name is in the set `taken`, the next
   one of the pool that is not, or after those the first of the longer list that is kept for this.
   No dice are rolled for it. When there is none left at all, a clash is better than nobody."
  [full gender taken]
  (let [[given family] (str/split full #" " 2)]
    (if-not (contains? taken given)
      full
      (let [pool   (:names (defs/name-pool gender))
            longer (:names (defs/name-pool ({:male :male-more :female :female-more} gender)))
            free   (remove taken (concat (rest (drop-while #(not= given %) pool)) pool longer))]
        (str (or (first free) given) " " family)))))

(defn- roll-age [state]
  (rng/pick-weighted state (range 14 100) #(curve/at age-weight (+ 0.5 (double %)))))

(defn- slot-ids
  "Sorted backstory ids for `slot` (:childhood / :adulthood)."
  [slot]
  (->> (defs/all :backstory)
       (keep (fn [[id e]] (when (= slot (:slot e)) id)))
       sort
       vec))

(defn- roll-backstory
  "A childhood, and an adulthood for those old enough to have had one."
  [state age]
  (let [[c s1] (rng/pick state (slot-ids :childhood))]
    (if (< (long age) adult-from)
      [{:childhood c} s1]
      (let [[a s2] (rng/pick s1 (slot-ids :adulthood))]
        [{:childhood c :adulthood a} s2]))))

(defn- roll-traits
  "Pick 1..max-traits trait ids (a set) by :weight, never two from one :scale."
  [state]
  (let [scale  (fn [tid] (:scale (defs/trait tid) tid))
        [n s0] (rng/next-int state max-traits)]
    (loop [left (inc (long n)), pool (sorted-ids :trait), chosen #{}, s s0]
      (if (or (zero? left) (empty? pool))
        [chosen s]
        (let [[tid s'] (rng/pick-weighted s pool #(:weight (defs/trait %)))]
          (recur (dec left)
                 (remove #(= (scale tid) (scale %)) pool)
                 (conj chosen tid)
                 s'))))))

(defn- between
  "A number from `lo` to `hi` (in either order) plus the advanced state."
  [state lo hi]
  (let [[r s'] (rng/next-double state)]
    [(+ (double lo) (* (double r) (- (double hi) (double lo)))) s']))

(defn- roll-level
  "Level of one skill: 0..4 for everybody, plus what each part of their past taught them,
   and then what the years made of it."
  [state skill-id backstory age]
  (let [[base s] (rng/next-int state 5)
        [x s]    (reduce (fn [[x s] story]
                           (if-let [gain (get-in (defs/backstory story) [:skill-gains skill-id])]
                             (let [[f s'] (between s 1.0 1.4)]
                               [(+ (double x) (* (double gain) (double f))) s'])
                             [x s]))
                         [(double base) s]
                         (keep backstory [:childhood :adulthood]))
        [f s]    (between s 1.0 (curve/at age-reach age))
        x        (* (double x) (double f) (curve/at child-share age))]
    [(-> (Math/round (curve/at squeeze x)) (max 0) (min (long skill-cap))) s]))

(defn- bell
  "A draw from the bell curve (mean 0, spread 1) plus the advanced state."
  [state]
  (let [[u s1] (rng/next-double state)
        [v s2] (rng/next-double s1)]
    [(* (Math/sqrt (* -2.0 (Math/log (- 1.0 (double u)))))
        (Math/cos (* 2.0 Math/PI (double v))))
     s2]))

(defn- roll-passions
  "How many skills somebody burns for and how many they like, as [major minor]: about 5
   points to spend, a major costing 1.5 and a minor 1, on the flip of a coin."
  [state]
  (let [[b s0] (bell state)]
    (loop [points (+ 5.0 (-> (double b) (max -4.0) (min 4.0))), major 0, minor 0, s s0]
      (if (< points 1.0)
        [[major minor] s]
        (let [[coin s'] (rng/next-int s 2)]
          (if (and (<= 1.5 points) (zero? (long coin)))
            (recur (- points 1.5) (inc major) minor s')
            (recur (- points 1.0) major (inc minor) s')))))))

(defn- roll-skills
  "Roll every skill's level, then hand the passions to the best of them, the burning ones
   first. Returns [skills-map state'], each value {:level int :passion kw :xp 0.0}."
  [state backstory age]
  (let [[levels s1] (reduce (fn [[m s] sk]
                              (let [[level s'] (roll-level s sk backstory age)]
                                [(assoc m sk level) s']))
                            [{} state]
                            (sorted-ids :skill))
        [[major minor] s2] (roll-passions s1)
        passions (concat (repeat major :major) (repeat minor :minor) (repeat :none))]
    [(into {} (map (fn [[sk level] passion] [sk {:level level :passion passion :xp 0.0}])
                   (sort-by (fn [[sk level]] [(- (long level)) sk]) levels)
                   passions))
     s2]))

(defn generate
  "Generate pawn identity FIELDS from rng `state`. Returns [fields state'] where
   fields = {:name :gender :age :backstory :traits :skills}. Pure + deterministic:
   the same state yields the same colonist."
  [state]
  (let [[gender s1] (roll-gender state)
        [age    s2] (roll-age s1)
        [bs     s3] (roll-backstory s2 age)
        [nm     s4] (roll-name s3 gender)
        [traits s5] (roll-traits s4)
        [skills s6] (roll-skills s5 bs age)]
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
   colonist def's empty :traits/:skills templates. A newcomer's mood starts in the middle.
   The look and the starting needs come from the identity, not from `state`, so tuning them
   never changes who is generated. Somebody whose first name is in the set `taken` gets another
   (see `free-name`), and all else about them stays as it was rolled."
  [state pos & [taken]]
  (let [[fields s'] (generate state)]
    [(-> (merge (entity/make-pawn (:name fields) pos) fields)
         (assoc :name (free-name (:name fields) (:gender fields) taken) :mood 0.5 :look (look/roll fields))
         (update :needs merge (starting-needs fields)))
     s']))
