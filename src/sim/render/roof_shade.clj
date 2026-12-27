(ns sim.render.roof-shade
  "How dark it is under the roofs: PURE, for the soft shade that tells a roofed cell from an
   open one (sim.render.lighting lays it with all else that is dim), and the colors of the roof overlay.

   As in RimWorld a roofed cell is in the shade, and what holds the roof up is not, or a house
   would be one dark block: the shade fades out half way into the wall. OURS: that goes for
   doors and for rock under an overhead mountain too, which RimWorld darkens. What nobody has
   seen shows no shade, which would give away what is there."
  (:require
   [sim.derived      :as derived]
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

(defonce ^:private shaded-cache (atom nil))
(defonce ^:private levels-cache (atom nil))

(defn- shaded-cells
  "What `shaded?` says of every cell, in tile order."
  ^booleans [world]
  (let [{:keys [width height] :as grid} (:grid world)
        n      (* (long width) (long height))
        roofs  (:cells (:roof-grid world))
        holds  (roof-support/holders world)
        fogs   (fog/fogged-cells grid)
        write! (fn [^booleans out i]
                 (let [i (int i)]
                   (aset out i (not (or (aget holds i) (nil? (nth roofs i nil)) (aget fogs i))))))]
    (derived/kept shaded-cache [roofs holds fogs]
                  (fn [_] (let [out (boolean-array n)] (dotimes [i n] (write! out i)) out))
                  (fn [^booleans old cells _]
                    (let [out (aclone old)]
                      (derived/each-cell cells 0 #(write! out %))
                      (derived/or-same old out))))))

(defn sampled
  "A picture of the whole map with a sample at the middle of every cell and on every side and
   corner, as a byte array in rows from the top of the map down: sample [i j] lies at [i/2 j/2] cells.
   (of a b c d) is the byte for one that lies on these four cells, by their place in tile order;
   there are fewer on a side or at a middle, and then some come twice. It is kept in `cache` and
   mended, as in sim.derived, where the cells of `from` changed."
  ^bytes [cache from [w h] of]
  (let [w (long w) h (long h)
        n (inc (* 2 w)) m (inc (* 2 h))
        write! (fn [^bytes out i j]
                 (let [i  (long i) j (long j)
                       x0 (max 0 (quot (dec i) 2)) x1 (min (dec w) (quot i 2))
                       y0 (* w (max 0 (quot (dec j) 2))) y1 (* w (min (dec h) (quot j 2)))]
                   (aset out (int (+ i (* n j)))
                         (unchecked-byte (long (of (+ x0 y0) (+ x1 y0) (+ x0 y1) (+ x1 y1)))))))]
    (derived/kept cache [from w h]
                  (fn [_]
                    (let [out (byte-array (* n m))]
                      (dotimes [j m] (dotimes [i n] (write! out i j)))
                      out))
                  (fn [^bytes old cells _]
                    (let [out (aclone old)]
                      (derived/each-cell cells 0
                                         (fn [c]
                                           (let [x (rem (long c) w) y (quot (long c) w)]
                                             (dotimes [dj 3]
                                               (dotimes [di 3] (write! out (+ (* 2 x) di) (+ (* 2 y) dj)))))))
                      out)))))

(defn levels
  "The shade of the whole map as {:width :height :alpha}, `alpha` being `sampled`, 0 or 255. A
   shaded cell darkens its own nine samples, so that blending between them ends half way into
   each neighbor."
  [world]
  (let [{:keys [width height]} (:grid world)
        shaded (shaded-cells world)]
    {:width  (inc (* 2 (long width)))
     :height (inc (* 2 (long height)))
     :alpha  (sampled levels-cache shaded [width height]
                      (fn [a b c d]
                        (if (or (aget shaded (int a)) (aget shaded (int b)) (aget shaded (int c)) (aget shaded (int d))) 255 0)))}))
