(ns sim.skill
  "Skill XP and skill-scaled work speed: pure math over the pawn's :skills map
   (the {:level :passion :xp} entries sim.pawngen rolls), same discipline as
   sim.stats and sim.mood: nothing derived is stored, plain state saves for free.

   Working a governed job grants xp to its skill each work tick; xp crossing the
   level threshold raises the level (remainder carries); passion multiplies the
   gain. The level feeds work speed back through `work-speed`, so a career miner
   visibly out-digs a novice and improves by doing.

   Which skill a job trains is CONTENT: skills.edn's :governs (skill -> work
   types) inverted at read by `governing`, so job sites name only their work type
   and re-tuning governance stays an EDN edit. A pawn without a skill entry (the
   bare :colonist template's :skills {}) neither gains xp nor deviates from a
   1.0 speed factor, so trait-less test pawns stay bit-identical."
  (:require [sim.defs  :as defs]
            [sim.stats :as stats]))

(set! *warn-on-reflection* true)

(def ^:const max-level
  "Skill level cap; xp stops accruing here."
  20)

(def ^:private ^:const xp-per-work-tick
  "Base xp granted per work tick, before the passion multiplier."
  1.0)

(def passion-xp-mult
  "Passion -> xp-gain multiplier (RimWorld's values): indifference learns slowly,
   passion learns fast."
  {:none 0.35 :minor 1.0 :major 1.5})

(defn xp-to-level
  "XP needed to advance FROM `level` to the next: a linear ramp, so early levels
   come quickly and mastery is earned. In work ticks: level 0->1 is ~100 ticks of
   minor-passion work (about three walls), 19->20 is 2000."
  ^double [level]
  (* 100.0 (inc (long level))))

(defn governing
  "The skill (id) whose :governs set contains `work-type`, nil when ungoverned
   (hauling trains nothing). A linear scan of the ~10 skill defs: trivially cheap
   per work tick, and never stale under (reload-defs!)."
  [work-type]
  (some (fn [id] (when (contains? (:governs (defs/skill id)) work-type) id))
        (defs/ids :skill)))

(defn level-factor
  "Work-speed factor from the pawn's `skill-id` level: 0.5 at level 0, 1.0 at 10,
   1.5 at 20. A pawn with no entry for the skill (or a nil skill-id) is neutral
   1.0, so ungoverned work and bare template pawns are unaffected."
  ^double [pawn skill-id]
  (if-let [entry (and skill-id (get-in pawn [:skills skill-id]))]
    (+ 0.5 (* 0.05 (double (:level entry 0))))
    1.0))

(defn work-speed
  "Effective work speed for `work-type` work: the :work-speed-global stat (base +
   trait offsets) scaled by the governing skill's level factor. The value every
   work-accumulating job adds per tick."
  ^double [pawn work-type]
  (* (stats/stat pawn :work-speed-global)
     (level-factor pawn (governing work-type))))

(defn gain-xp
  "Pure: one work tick of xp in `skill-id` against `skills` (a pawn's :skills
   map). Returns {:skills skills' :leveled? bool :passion kw}, or nil when the
   map has no entry for the skill (bare pawns don't train) or the skill is at
   cap. XP crossing `xp-to-level` raises the level and carries the remainder."
  [skills skill-id]
  (when-let [{:keys [level passion xp] :as entry} (get skills skill-id)]
    (when (< (long level) (long max-level))
      (let [xp'  (+ (double xp)
                    (* xp-per-work-tick (double (passion-xp-mult passion 1.0))))
            need (xp-to-level level)]
        (if (>= xp' need)
          {:skills   (assoc skills skill-id
                            (assoc entry :level (inc (long level)) :xp (- xp' need)))
           :leveled? true
           :passion  passion}
          {:skills   (assoc skills skill-id (assoc entry :xp xp'))
           :leveled? false
           :passion  passion})))))
