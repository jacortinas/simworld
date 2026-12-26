(ns sim.render.water
  "Where the water is and how far its movement has got. PURE; the picture is made by the
   shader of sim.render.layers.water.

   Which ground has waves is content: `:waves` in terrain.edn, how strong they are, 0 to 1.

   THE MOVEMENT NEVER RUNS OUT. A shader has only single precision, so a time that grows for
   days would come to jerk. Everything that moves here repeats after `period` steps, and the
   steps are counted in full precision: where the count goes back to 0 nothing jumps."
  (:require
   [sim.defs :as defs]
   [sim.fog  :as fog]))

(set! *warn-on-reflection* true)

(def ^:const period
  "After how many steps the noise repeats; the shader is given the same."
  256)

(def ^:const ^:private lap-seconds "How long the line at the shore takes to run up to the land." 4.5)

(def ^:private winds
  "[x y] steps a second of the two layers of noise that make the gusts. They have nothing to do
   with each other: with one alone the whole lake would move as one sheet, like cloth."
  [[0.23 0.05] [-0.11 0.16]])

(def ^:private swells
  "The same for the two sizes of wave that make the web of light: they run through each other,
   so its lines bend, join and part, and none ever just appears."
  [[0.11 0.16] [-0.22 0.13]])

(defn waves
  "How strong the waves are on each cell, 0 to 255, in tile order; nil when there is no water
   to be seen anywhere. Water shut up in the rock has none, or they would give it away."
  ^bytes [{:keys [width tiles] :as grid}]
  (let [w    (long width)
        out  (byte-array (count tiles))
        of   (memoize (fn [t] (long (Math/round (* 255.0 (double (:waves (defs/terrain t) 0.0)))))))
        any? (volatile! false)]
    (dorun
     (map-indexed (fn [i t]
                    (let [n (long (of t)) i (long i)]
                      (when (and (pos? n) (not (fog/fogged? grid (rem i w) (quot i w))))
                        (vreset! any? true)
                        (aset out i (unchecked-byte n)))))
                  tiles))
    (when @any? out)))

(defn movement
  "How far everything has moved at `now-ms` of the world's own time:
     :laps   how often the line at the shore has run up to the land
     :gusts  [x y x y], how far the two layers of noise have drifted
     :swell  [x y x y], the same for the two sizes of wave
   each from 0 up to `period`."
  [now-ms]
  (let [s    (/ (double now-ms) 1000.0)
        wrap #(mod (double %) (double period))
        drift (fn [speeds] (mapv #(wrap (* s (double %))) (mapcat identity speeds)))]
    {:laps  (wrap (/ s (double lap-seconds)))
     :gusts (drift winds)
     :swell (drift swells)}))
