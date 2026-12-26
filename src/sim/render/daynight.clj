(ns sim.render.daynight
  "The day/night color curve: a pure day-fraction -> overlay color, plus the
   darkness scalar the glow pass fades lights by.

   BLEND CHOICE. This is an ALPHA-BLENDED overlay, not a true multiply. A
   multiply would need setBlendFunction(GL_DST_COLOR, GL_ZERO) and a matching
   restore around a quad that is already dark, while an alpha overlay is a lerp
   toward the night color, which is what a STYLIZED night actually wants: it
   preserves silhouette contrast where multiply crushes darks to black. It is
   also the technique the fog, roof and zone layers already use, so blend juggling
   stays confined to the one place that truly needs it (the additive glow pass).

   NIGHT LEGIBILITY. The night alpha is biased LOW on purpose. A tint dark enough
   to feel physically like night makes pawns and items unreadable, which is a
   gameplay regression dressed up as atmosphere; RimWorld's own night is far
   lighter than a real one. The contrast is sold by the glows, not by the dark.

   Pure and headless-tested, like sim.render.ground and sim.render.zsort. The
   phase comes from sim.calendar (sim time), so the sky freezes while paused."
  (:require
   [sim.calendar :as calendar]))

(set! *warn-on-reflection* true)

(def keyframes
  "[day-fraction [r g b a]] overlay colors, ascending by fraction and WRAPPING at
   1.0 (the last frame lerps back into the first). 0.0 is midnight. Dawn and dusk
   are warm and low-alpha so the transitions read as light temperature rather than
   as the screen simply getting dimmer; the whole working day is fully clear, so
   daytime costs zero draws."
  [[0.00 [0.06 0.09 0.26 0.50]]     ; deep night: cool blue
   [0.22 [0.50 0.26 0.18 0.28]]     ; dawn: warm, thin
   [0.30 [1.00 1.00 1.00 0.00]]     ; morning: clear
   [0.72 [1.00 1.00 1.00 0.00]]     ; afternoon: clear
   [0.80 [0.55 0.24 0.12 0.30]]     ; dusk: warm, thin
   [0.90 [0.06 0.09 0.26 0.50]]])   ; night falls

(def ^:const night-alpha
  "The curve's maximum alpha (deep night). glow-scale normalizes against it, so
   the lights bloom exactly as the tint deepens. Chosen by eye against a bright
   grass map: enough to desaturate the world into dusk-blue, not enough to lose a
   white pawn against the ground (checked at 0.42, 0.50 and 0.52 in .context/snaps)."
  0.50)

(defn- lerp ^double [^double a ^double b ^double t]
  (+ a (* (- b a) t)))

(defn tint-at
  "Overlay [r g b a] at day-fraction `f` (0..1, 0 = midnight): the two bracketing
   keyframes linearly interpolated. Wraps, so the segment from the last keyframe
   runs through 1.0/0.0 into the first, which is the one place a keyframe table
   usually breaks (an f of 0.999 and one of 0.001 must agree)."
  [f]
  (let [f     (double (mod (double f) 1.0))
        n     (count keyframes)
        ;; the last keyframe at or below f; none means we are in the wrap segment
        i     (or (last (keep-indexed (fn [i [t _]] (when (<= (double t) f) i)) keyframes))
                  (dec n))
        [t0 c0] (nth keyframes i)
        [t1 c1] (nth keyframes (mod (inc i) n))
        t0    (double t0)
        ;; in the wrap segment the end keyframe sits a full day later
        t1    (if (> (double t1) t0) (double t1) (+ (double t1) 1.0))
        f     (if (< f t0) (+ f 1.0) f)
        span  (- t1 t0)
        u     (if (zero? span) 0.0 (/ (- f t0) span))]
    (mapv #(lerp (double %1) (double %2) u) c0 c1)))

(defn darkness
  "How dark it is at day-fraction `f`: the tint's alpha normalized to 0..1 against
   the night maximum. 0 through the whole working day, 1 at deep night."
  ^double [f]
  (min 1.0 (max 0.0 (/ (double (nth (tint-at f) 3)) night-alpha))))

(defn glow-scale
  "How strongly light sources glow at day-fraction `f`. Identical to `darkness`:
   lights fade out at noon instead of blowing out the image, and bloom at night,
   with no branching anywhere in the glow layer. Named separately because that is
   what the light pass means by it."
  ^double [f]
  (darkness f))

(defn world-tint
  "Overlay color for `world` (sim time, so it freezes while paused)."
  [world]
  (tint-at (calendar/day-fraction world)))

(def ^:const indoor-glow
  "How strongly light shows by day on what is under a roof: it is dim there, but not night."
  0.45)

(defn world-glow-scale
  "Glow strength for `world`, on what is `dim?`, under a roof, or in the open."
  ^double [world dim?]
  (max (glow-scale (calendar/day-fraction world))
       (if dim? indoor-glow 0.0)))
