(ns sim.skill
  "Skill XP and skill-scaled work speed: pure math over the pawn's :skills map
   (the {:level :passion :xp} entries sim.pawngen rolls), same discipline as
   sim.stats and sim.mood: nothing derived is stored, plain state saves for free.

   Working a governed job grants xp to its skill each work tick; xp crossing the
   level threshold raises the level (remainder carries); passion multiplies the
   gain. The level feeds work speed back through `work-speed`, so a career miner
   visibly out-digs a novice and improves by doing. From level 10 up a skill fades,
   if the terms of the game have it so (sim.terms). The levels, the xp and the speeds are
   RimWorld's.

   Which skill a job trains is CONTENT: skills.edn's :governs (skill -> work
   types) inverted at read by `governing`, so job sites name only their work type
   and re-tuning governance stays an EDN edit. A pawn without a skill entry (the
   bare :colonist template's :skills {}) neither gains xp nor deviates from a
   1.0 speed factor, so trait-less test pawns stay bit-identical."
  (:require [sim.defs   :as defs]
            [sim.health :as health]
            [sim.plug   :as plug]
            [sim.stats  :as stats]))

(set! *warn-on-reflection* true)

(def ^:const max-level
  "Skill level cap. A skill here still banks xp, which holds off its fading."
  20)

(def passion-xp-mult
  "Passion -> xp-gain multiplier (RimWorld's values): indifference learns slowly,
   passion learns fast."
  {:none 0.35 :minor 1.0 :major 1.5})

(def ^:const ^:private full-day-xp
  "Learn more than this in one skill in a day, and the rest of the day teaches a fifth."
  4000.0)

(def ^:const ^:private saturated 0.2)

(defn xp-to-level
  "XP needed to advance FROM `level` to the next: 1000 more each level up to 10, then
   2000 more, up to 30000."
  ^double [level]
  (let [level (long level)]
    (if (< level 10)
      (* 1000.0 (inc level))
      (min 30000.0 (+ 10000.0 (* 2000.0 (- level 9)))))))

(defonce ^:private governed (atom nil))    ; {:skills their defs :by-work {work type -> skill}}

(defn governing
  "The skill (id) whose :governs set contains `work-type`, nil when ungoverned
   (hauling trains nothing). Asked for everybody at work in every tick, so :governs is turned
   round once, and again when the skills are loaded anew (reload-defs!)."
  [work-type]
  (let [skills  (defs/all :skill)
        c       @governed
        by-work (if (and c (identical? skills (:skills c)))
                  (:by-work c)
                  (let [m (into {} (for [[id {:keys [governs]}] skills, work governs] [work id]))]
                    (reset! governed {:skills skills :by-work m})
                    m))]
    (get by-work work-type)))

(def ^:const ^:private slowest
  "Nobody works slower than this, however unskilled or hurt."
  0.1)

(defn level-factor
  "Work-speed factor from the pawn's `skill-id` level, on that skill's own line (:speed
   in skills.edn). A pawn with no entry for the skill (or a nil skill-id) is neutral
   1.0, so ungoverned work and bare template pawns are unaffected."
  ^double [pawn skill-id]
  (let [entry        (and skill-id (get-in pawn [:skills skill-id]))
        [base per-l] (when entry (:speed (defs/skill skill-id)))]
    (if base
      (max (double slowest) (+ (double base) (* (double per-l) (double (:level entry 0)))))
      1.0)))

(defn- body-factor
  "What `pawn`'s injuries leave of an ability that hangs on `capacities` (capacity ->
   weight): at weight 1 it falls with the capacity, at 0.5 half as fast."
  ^double [pawn capacities]
  (reduce-kv (fn [^double acc capacity weight]
               (* acc (+ 1.0 (* (double weight) (- (health/capacity pawn capacity) 1.0)))))
             1.0 capacities))

(defn work-speed
  "Effective work speed for `work-type` work: the :work-speed-global stat (base +
   trait offsets) scaled by the governing skill's level and by the hands and eyes that
   work needs, where `pawn` is in `world`. The value every work-accumulating job adds per
   tick."
  ^double [world pawn work-type]
  (let [skill-id (governing work-type)]
    (max (double slowest)
         (* (stats/stat-now world pawn :work-speed-global)
            (level-factor pawn skill-id)
            (body-factor pawn (:capacities (defs/skill skill-id)))))))

(defn success
  "The chance that `pawn` gets something done without spoiling it: a building finished, a
   bush picked. Past 1, who works with plants gets that much more out of them. Nobody
   without the skill (a bare template pawn) ever fails."
  ^double [pawn skill-id]
  (if-let [entry (get-in pawn [:skills skill-id])]
    (let [{:keys [by-level capacities]} (:success (defs/skill skill-id))]
      (* (double (get by-level (:level entry 0) (peek by-level)))
         (body-factor pawn capacities)))
    1.0))

(defn- learn
  "Skill `entry` with `xp` more in it: a level up when it crosses the line."
  [{:keys [level] :as entry} xp]
  (let [level (long level)
        xp    (double xp)
        xp'   (+ (double (:xp entry 0.0)) xp)
        need  (xp-to-level level)
        entry (assoc entry :xp-today (+ (double (:xp-today entry 0.0)) xp))]
    (cond
      (>= level (long max-level)) (assoc entry :xp (min xp' (dec need)))
      (>= xp' need)               (assoc entry :level (inc level) :xp (- xp' need))
      :else                       (assoc entry :xp xp'))))

(defn gain-xp
  "Pure: the :skills of `pawn` after one work tick in `skill-id`, or after `xp`
   points for something that is done all at once. Passion, a full day and whatever else makes them learn
   more or less (point :learns) count either way.
   Returns {:skills skills' :leveled? bool :passion kw}, or nil when they have no entry
   for the skill (bare pawns don't train)."
  ([pawn skill-id]
   (gain-xp pawn skill-id (:xp (defs/skill skill-id) 0.0)))
  ([{:keys [skills] :as pawn} skill-id xp]
   (when-let [{:keys [level passion] :as entry} (get skills skill-id)]
     (let [entry' (learn entry (* (double xp)
                                  (double (passion-xp-mult passion 1.0))
                                  (reduce (fn ^double [^double a {:keys [factor]}] (* a (double (factor pawn skill-id)))) 1.0 (plug/entries :learns))
                                  (if (> (double (:xp-today entry 0.0)) (double full-day-xp))
                                    (double saturated)
                                    1.0)))]
       {:skills   (assoc skills skill-id entry')
        :leveled? (> (long (:level entry')) (long level))
        :passion  passion}))))

(defn- forget
  "Skill `entry` with `xp` less in it. The level is lost with it once that is as far below zero as
   `level-lost-at`; if there is no such line, the xp goes no lower than zero."
  [{:keys [level] :as entry} xp level-lost-at]
  (let [had   (double (:xp entry 0.0))
        xp    (double xp)
        left  (- had xp)
        entry (assoc entry :xp-today (- (double (:xp-today entry 0.0)) xp))]
    (cond
      (nil? level-lost-at)              (assoc entry :xp (max left (min had 0.0)))
      (<= left (double level-lost-at))  (assoc entry :level (dec (long level)) :xp (+ left (xp-to-level (dec (long level)))))
      :else                             (assoc entry :xp left))))

(defn fade
  "Pure: `skills` after `days` (a fraction of one) more, whatever the pawn did with it, by the
   rules of `fading` (terms.edn): each skill from level :from up loses a little xp, and in the
   end the level. At midnight (`new-day?`) every skill learns at full speed again."
  [skills days new-day? {:keys [from per-day level-lost-at]}]
  (reduce-kv (fn [m id entry]
               (let [a-day   (get per-day (- (long (:level entry 0)) (long from)))
                     entry'  (cond-> entry
                               a-day                           (forget (* (double days) (double a-day)) level-lost-at)
                               (and new-day? (:xp-today entry)) (dissoc :xp-today))]
                 (if (identical? entry entry') m (assoc m id entry'))))
             skills skills))
