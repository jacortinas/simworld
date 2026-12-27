(ns sim.fog
  "What the colony has not seen yet: the inside of mountains, and any cave sealed in one.
   RimWorld's model.

   The colony starts at the middle of the map and has SEEN all open land that joins on to
   it, whether or not anybody can walk there. A cell is FOGGED when it is neither seen nor
   the face of rock beside a seen cell. Break into a sealed cave and all of it is seen at
   once. Fallen rock hides nothing: people were there before it fell.

   A pure projection of the terrain, kept by sim.derived, so this can never go stale, and there
   is nothing to save. A cell that opens is looked into from where it opened; only when one that
   was seen closes does the whole land have to be looked over again."
  (:require
   [sim.defs    :as defs]
   [sim.derived :as derived]
   [sim.tile    :as tile])
  (:import
   (java.util ArrayDeque BitSet)))

(set! *warn-on-reflection* true)

(defn- see-through [terrain] (or (not (tile/hides? terrain)) (tile/known? terrain)))

(defn- spread
  "Sees on from the cells `from` in all directions, side by side (a gap that only opens at a
   corner shows nothing), through all that is `clear?`. Writes into `seen` and hands it back."
  ^booleans [^booleans seen clear? ^long width from]
  (let [n     (alength seen)
        queue (ArrayDeque.)
        look  (fn [i]
                (let [i (int i)]
                  (when (and (not (aget seen i)) (clear? i))
                    (aset seen i true)
                    (.add queue i))))]
    (run! look from)
    (loop []
      (when-let [i (.poll queue)]
        (derived/beside i width n look)
        (recur)))
    seen))

(defonce ^:private cache (atom nil))

(defn seen
  "For each cell of `grid`, in tile order: is it open and seen? A map with rock at its middle
   has nowhere to look from; then no open land is hidden."
  ^booleans [{:keys [width height tiles]}]
  (let [width  (long width)
        start  (tile/idx width (quot width 2) (quot (long height) 2))
        clear? (fn [i] (see-through (nth tiles i)))
        anew   (fn []
                 (let [all  (boolean-array (* width (long height)))
                       from (if (clear? start) [start] (range (alength all)))]
                   (spread all clear? width from)))]
    (derived/kept cache [tiles width (defs/content)]
                  (fn [_] (anew))
                  (fn [^booleans old ^BitSet cells [tiles-then]]
                    (let [cells (vec (.toArray (.stream cells)))
                          seen? (fn [i] (aget old (int i)))]
                      (if (or (not (clear? start))
                              (not (see-through (nth tiles-then start)))
                              ;; what was seen is shut in again: all behind it may be cut off
                              (some #(and (seen? %) (not (clear? %))) cells))
                        (anew)
                        (let [joined? (fn [i]
                                        (let [found (volatile! false)]
                                          (derived/beside i width (alength old) #(when (seen? %) (vreset! found true)))
                                          @found))]
                          (derived/or-same old (spread (aclone old) clear? width (filterv joined? cells))))))))))

(defonce ^:private fogged-cache (atom nil))

(defn fogged-cells
  "What `fogged?` says of every cell, in tile order: for whoever asks about many."
  ^booleans [{:keys [width height tiles] :as grid}]
  (let [width  (long width)
        height (long height)
        write! (fn [^booleans out ^booleans seen tiles i]
                 (let [i (long i) x (rem i width) y (quot i width)]
                   (aset out i
                         (not (or (aget seen i)
                                  (and (tile/hides? (nth tiles i))
                                       (loop [k 0]
                                         (when (< k 9)
                                           (let [nx (+ x (dec (rem k 3))) ny (+ y (dec (quot k 3)))]
                                             (or (and (< -1 nx width) (< -1 ny height) (aget seen (+ nx (* width ny))))
                                                 (recur (inc k))))))))))))
        seen   (seen grid)]
    (derived/kept fogged-cache [tiles seen width (defs/content)]
                  (fn [_]
                    (let [out (boolean-array (* width height))]
                      (dotimes [i (alength out)] (write! out seen tiles i))
                      out))
                  (fn [^booleans old cells _]
                    (let [out (aclone old)]
                      (derived/each-cell (derived/round cells width height) 0 #(write! out seen tiles %))
                      (derived/or-same old out))))))

(defn fogged?
  "Is cell (x, y) hidden? False off the map: there is nothing to draw."
  [{:keys [width height] :as grid} x y]
  (let [x (long x) y (long y)]
    (and (tile/in-bounds? width height x y)
         (let [^booleans seen (seen grid)
               seen? (fn [nx ny]
                       (and (tile/in-bounds? width height nx ny)
                            (aget seen (tile/idx width nx ny))))]
           (not (or (seen? x y)
                    ;; a face of rock shows from any side; open land has to be joined on
                    (and (tile/hides? (tile/tile-at grid x y))
                         (or (seen? (dec x) y) (seen? (inc x) y) (seen? x (dec y)) (seen? x (inc y))
                             (seen? (dec x) (dec y)) (seen? (inc x) (dec y))
                             (seen? (dec x) (inc y)) (seen? (inc x) (inc y))))))))))
