(ns sim.render.roof-shade
  "How dark it is under the roofs: PURE, for the soft shade that tells a roofed cell from an
   open one (sim.render.lighting lays it with all else that is dim), and the colors of the roof overlay.

   As in RimWorld a roofed cell is in the shade, and what holds the roof up is not, or a house
   would be one dark block: the shade fades out half way into the wall. OURS: that goes for
   doors and for rock under an overhead mountain too, which RimWorld darkens. What nobody has
   seen shows no shade, which would give away what is there."
  (:require
   [sim.fog          :as fog]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]))

(set! *warn-on-reflection* true)

(def ^:const strength
  "How much of the light a roof takes, 0..1. RimWorld takes 0.39; ours is a hint, no more."
  0.22)

(def overlay-colors
  "[r g b a] of the roof overlay: RimWorld's green, and half of it under a mountain. OURS is
   the third, a roof the player wants gone and that is still there."
  {:thin  [0.30 1.00 0.40 0.30]
   :thick [0.12 0.45 0.20 0.45]
   :going [1.00 0.55 0.15 0.40]})

(defn overlay
  "Which of `overlay-colors` the overlay shows on cell (x, y), or nil: no roof, or nobody has
   seen it."
  [world x y]
  (when-let [kind (roof/roof-at (:roof-grid world) x y)]
    (when-not (fog/fogged? (:grid world) x y)
      (if (and (= :thin kind) (contains? (:no-roof-cells world) [x y])) :going kind))))

(defn shaded?
  "Is it dark in cell (x, y) for the roof over it?"
  [world x y]
  (boolean (and (roof/roof-at (:roof-grid world) x y)
                (not (roof-support/holds? world x y))
                (not (fog/fogged? (:grid world) x y)))))

(defn made-from
  "What the shade is made from. As long as these are the same objects, so is the shade."
  [world]
  [(:grid world) (:roof-grid world) (get-in world [:kinds :building])])

(defn same?
  "Are two `made-from` the same objects? False if there is no first."
  [before now]
  (boolean (and before (every? true? (map identical? before now)))))

(defn levels
  "The shade of the whole map as {:width :height :alpha}, `alpha` a byte array of 0 or 255 in
   rows from the top of the map down. There is a sample at the middle of every cell, and on
   every side and corner: sample [i j] lies at [i/2 j/2] cells. A shaded cell darkens its own
   nine, so that blending between them ends half way into each neighbor."
  [world]
  (let [{:keys [width height]} (:grid world)
        w     (long width)
        n     (inc (* 2 w))
        m     (inc (* 2 (long height)))
        alpha (byte-array (* n m))
        holds (roof-support/holders world)]
    (dotimes [y (long height)]
      (dotimes [x w]
        (when (and (not (aget holds (+ x (* w y)))) (shaded? world x y))
          (dotimes [dj 3]
            (let [row (* n (+ (* 2 y) dj))]
              (dotimes [di 3]
                (aset alpha (+ row (* 2 x) di) (unchecked-byte 255))))))))
    {:width n :height m :alpha alpha}))
