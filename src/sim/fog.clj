(ns sim.fog
  "What the colony has not seen yet: the inside of mountains, and any cave sealed in one.
   RimWorld's model.

   The colony starts at the middle of the map and has SEEN all open land that joins on to
   it, whether or not anybody can walk there. A cell is FOGGED when it is neither seen nor
   the face of rock beside a seen cell. Break into a sealed cave and all of it is seen at
   once. Fallen rock hides nothing: people were there before it fell.

   One flood per terrain grid, memoized by its identity like the PathGrid: tile/set-tile
   returns a fresh grid, so this can never go stale, and there is nothing to save. Depends
   only on sim.tile."
  (:require
   [sim.tile :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(defn- see-through [terrain] (or (not (tile/hides? terrain)) (tile/known? terrain)))

(defn- flood
  "Cells of `open?` joined to cell `start`, side by side: a gap that only opens at a corner
   shows nothing. A map with rock at its middle has no start; then no open land is hidden."
  ^booleans [^booleans open? ^long width ^long start]
  (if-not (aget open? start)
    open?
    (let [n     (alength open?)
          seen  (boolean-array n)
          queue (ArrayDeque.)
          look  (fn [i]
                  (let [i (int i)]
                    (when (and (aget open? i) (not (aget seen i)))
                      (aset seen i true)
                      (.add queue (long i)))))]
      (look start)
      (loop []
        (when-let [i (.poll queue)]
          (let [i (long i) x (rem i width)]
            (when (pos? x) (look (dec i)))
            (when (< (inc x) width) (look (inc i)))
            (when (>= i width) (look (- i width)))
            (when (< (+ i width) n) (look (+ i width))))
          (recur)))
      seen)))

;; Size-1 memo keyed by grid identity.
(defonce ^:private cache (atom nil))   ; {:grid <grid> :seen <booleans>}

(defn seen
  "For each cell of `grid`, in tile order: is it open and seen?"
  ^booleans [{:keys [width height tiles] :as grid}]
  (let [c @cache]
    (if (and c (identical? grid (:grid c)))
      (:seen c)
      (let [clear (into #{} (filter see-through) (distinct tiles))
            open? (boolean-array (map #(contains? clear %) tiles))
            seen  (flood open? width (tile/idx width (quot (long width) 2) (quot (long height) 2)))]
        (reset! cache {:grid grid :seen seen})
        seen))))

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

(defn diggable?
  "Can an order to mine stand on cell (x, y)? On rock, and on what nobody has seen, which may
   be rock for all they know: a hole in the plan would show what is in the mountain."
  [{:keys [width height] :as grid} x y]
  (and (tile/in-bounds? width height x y)
       (or (tile/mineable? (tile/tile-at grid x y))
           (fogged? grid x y))))
