(ns sim.stats
  "Derived pawn stats: a stat is a PURE function of the pawn, recomputed on read,
   never stored (so there is nothing to keep in sync and nothing to save). A stat
   is `base + Sum(applicable offsets)`, floored to a small positive value. Bases
   live in a tiny registry; the offset SOURCES are code that reads the pawn (its
   traits today, its health capacities + apparel in later phases) via sim.defs.

   Three consumers: :move-speed feeds sim.movement (the walker's own part of a step takes
   :move-ticks / move-speed, so a higher speed crosses a cell in fewer ticks),
   :work-speed-global feeds construction, and :mental-break-threshold is the mood under
   which breakdowns.breakdowns lets somebody break down. Grow the registry only as a stat
   gains a real consumer, the value-per-cost rule: do not pre-build a stat nothing
   reads.

   The two speeds are 1.0-centered: multipliers on their consumer, so 1.0 is 'no change' and
   a trait-less pawn is unaffected (every existing movement/construction test stays
   bit-identical). Trait :stat-offsets nudge around 1.0. Health capacities (Phase 2)
   MULTIPLY in: moving scales :move-speed, so a shot leg is a slow pawn with no extra
   wiring; a pristine pawn's capacity short-circuits to 1.0. What hurt hands and eyes do
   to work depends on the work, so that is sim.skill/work-speed's.

   `stat` is what somebody is capable of, `stat-now` what is left of it where they are: a
   system slows people down or hurries them at the point :stat."
  (:require [sim.defs   :as defs]
            [sim.health :as health]
            [sim.plug   :as plug]))

(set! *warn-on-reflection* true)

(def ^:private stat-bases
  "Stat -> base value (1.0 = neutral multiplier)."
  {:move-speed        1.0
   :work-speed-global 1.0
   :mental-break-threshold 0.35})

(def ^:private stat-floors
  "Lower clamp so stacked negative offsets can't drive a stat to zero or negative
   (which would divide-by-zero in the move-ticks consumer)."
  {:move-speed        0.1
   :work-speed-global 0.3})

(defn- trait-offsets
  "Summed :stat-offsets for `stat-key` across the pawn's traits (0.0 if none)."
  ^double [pawn stat-key]
  (reduce (fn [^double acc t]
            (+ acc (double (get-in (defs/trait t) [:stat-offsets stat-key] 0.0))))
          0.0
          (:traits pawn)))

(def ^:private capacity-factor
  "Stat -> the health capacity that multiplies it (sim.health/capacity)."
  {:move-speed :moving})

(defn stat
  "Derived value of `stat-key` for `pawn`: (base + Sum(trait offsets)) x its
   health-capacity factor, floored. Pure. An unknown stat-key defaults to a base
   of 1.0 (a neutral multiplier); an unimpaired pawn's capacity is 1.0."
  ^double [pawn stat-key]
  (max (double (stat-floors stat-key 0.1))
       (* (+ (double (get stat-bases stat-key 1.0))
             (trait-offsets pawn stat-key))
          (if-let [tag (capacity-factor stat-key)]
            (health/capacity pawn tag)
            1.0))))

(defn stat-now
  "`stat`, times what every system makes of it at the place where `pawn` is. A nil `world`
   is nowhere in particular."
  ^double [world pawn stat-key]
  (let [s (stat pawn stat-key)]
    (if (nil? world)
      s
      (max (double (stat-floors stat-key 0.1))
           (reduce (fn [^double s {:keys [stats factor]}]
                     (if (contains? stats stat-key) (* s (double (factor world pawn))) s))
                   s (plug/entries :stat))))))
