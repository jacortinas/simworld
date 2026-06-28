(ns sim.roof-support
  "Roof support: a roof tile stands only if a roof-HOLDER lies within
   `support-distance` cells. Holders are walls and natural rock, which are exactly
   the cells the PathGrid marks IMPASSABLE (cost INFINITY), so support needs no new
   concept: it is a distance-bounded flood from the PathGrid's blockers.

   `support-field` is a boolean-array (supported? per cell), a multi-source BFS
   (8-connected, so Chebyshev distance) from every blocker out to support-distance
   steps. PURE function of the PathGrid, so MEMOIZED by PathGrid identity in a
   size-1 defonce atom (the pathgrid/regions trick): it rebuilds exactly when
   passability changes (a wall built/removed, rock mined) and never goes stale.

   Two consumers: sim.roof-plan intersects pending-roof with the supported set (a
   pawn never builds roof that cannot stand, so a too-large room's center stays an
   open courtyard), and sim.roof-collapse caves in any roof that loses support when
   a holder is removed. Depends on sim.pathgrid + sim.roof + sim.tile."
  (:require
   [sim.pathgrid :as pathgrid]
   [sim.roof     :as roof]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

(def ^:const support-distance
  "Max Chebyshev distance from a holder (wall/rock) at which a roof still stands.
   RimWorld's RoofMaxSupportDistance."
  6)

(def ^:private neighbor-offsets
  [[-1 -1] [-1 0] [-1 1] [0 -1] [0 1] [1 -1] [1 0] [1 1]])

(defn- compute-support-field
  "Boolean-array (indexed like the grid): true where a holder is within
   support-distance. Multi-source BFS from the PathGrid blockers."
  ^booleans [pg]
  (let [width          (long (:width pg))
        height         (long (:height pg))
        n              (* width height)
        ^doubles costs (:costs pg)
        supported      (boolean-array n)
        ;; seed frontier = every blocker (impassable) cell; it supports itself.
        blockers       (filterv (fn [i] (Double/isInfinite (aget costs (int i)))) (range n))]
    (doseq [i blockers] (aset supported (int i) true))
    (loop [d 0, frontier blockers]
      (if (or (>= d (long support-distance)) (empty? frontier))
        supported
        (recur
         (inc d)
         (persistent!
          (reduce
           (fn [acc i]
             (let [x (rem (long i) width) y (quot (long i) width)]
               (reduce
                (fn [acc [dx dy]]
                  (let [nx (+ x (long dx)) ny (+ y (long dy))]
                    (if (tile/in-bounds? width height nx ny)
                      (let [ni (tile/idx width nx ny)]
                        (if (aget supported ni)
                          acc
                          (do (aset supported ni true) (conj! acc ni))))
                      acc)))
                acc neighbor-offsets)))
           (transient [])
           frontier)))))))

;; Size-1 memo keyed by PathGrid identity. A new pathgrid (wall/rock change)
;; rebuilds; otherwise the cached field is reused.
(defonce ^:private cache (atom nil))   ; {:pathgrid pg :field ^booleans}

(defn support-field
  "The memoized boolean support array for `world`, keyed on PathGrid identity."
  ^booleans [world]
  (let [pg (pathgrid/for-world world)
        c  @cache]
    (if (and c (identical? pg (:pathgrid c)))
      (:field c)
      (let [field (compute-support-field pg)]
        (reset! cache {:pathgrid pg :field field})
        field))))

(defn supported?
  "True iff a holder is within support-distance of (x, y). False out of bounds."
  [world x y]
  (let [{:keys [width height]} (:grid world)]
    (and (tile/in-bounds? width height x y)
         (aget (support-field world) (tile/idx (long width) (long x) (long y))))))

(defn unsupported-roof-cells
  "Set of roofed cells (thin OR thick) that have NO holder within support-distance:
   the tiles that cave in. Read by sim.roof-collapse."
  [world]
  (let [field          (support-field world)
        {:keys [width height]} (:grid world)
        width          (long width)
        height         (long height)
        rg             (:roof-grid world)]
    (into #{}
          (for [y (range height) x (range width)
                :when (and (some? (roof/roof-at rg x y))
                           (not (aget field (tile/idx width x y))))]
            [x y]))))
