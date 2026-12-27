(ns sim.distance
  "How long it takes to walk to every cell of the map at once.

   sim.pathfinding finds the way to ONE place. This is for questions about all of them: how
   far out something lies, or how long it is on its way to us. It counts what a route planner
   counts, so the number for a cell is the cost of the best route there (sim.pathfinding), for
   an ordinary colonist.

   Dijkstra's search from many cells together, with buckets for a queue. A bucket is as wide
   as the shortest step there is, so nothing in it can bring anything else in it nearer, and
   it can be gone through in any order. Nothing is ever sorted."
  (:require
   [sim.defs        :as defs]
   [sim.pathfinding :as pathfinding]
   [sim.pathgrid    :as pathgrid]
   [sim.tile        :as tile]))

(set! *warn-on-reflection* true)

(def ^:private ^"[I" n-dx (int-array [-1 0 1 -1 1 -1 0 1]))
(def ^:private ^"[I" n-dy (int-array [-1 -1 -1 0 0 1 1 1]))

(defn- dearest
  "The largest number in `costs` that is not infinite."
  ^double [^doubles costs]
  (areduce costs i most 0.0
           (let [c (aget costs i)]
             (if (< c Double/POSITIVE_INFINITY) (max most c) most))))

(defn- put!
  "Add `cell` to bucket `b` of `buckets`, of which `sizes` says how full each is."
  [^objects buckets ^ints sizes ^long b ^long cell]
  (let [n        (aget sizes b)
        ^ints is (aget buckets b)
        ^ints is (if (< n (alength is))
                   is
                   (let [more (java.util.Arrays/copyOf is (* 2 (alength is)))]
                     (aset buckets b more)
                     more))]
    (aset is n (int cell))
    (aset sizes b (inc n))))

(defn from
  "Ticks on foot from the nearest of `cells` to every cell, in tile order; infinite where one
   cannot get to."
  ^doubles [world cells]
  (let [pg       (pathgrid/for-walking world)
        width    (long (:width pg))
        height   (long (:height pg))
        n        (* width height)
        ^doubles  plan   (:plan pg)
        ^booleans no-cut (:no-cut pg)
        straight (double (:move-ticks (defs/thing :colonist)))
        slant    (* straight (double pathfinding/root2))
        wide     (* 0.999 straight)              ; a little less, for rounding
        around   (+ 2 (long (/ (+ (dearest plan) slant) wide)))   ; no step goes further ahead
        ticks    (double-array n Double/POSITIVE_INFINITY)
        settled  (boolean-array n)
        buckets  (object-array around)
        sizes    (int-array around)]
    (dotimes [b around] (aset buckets b (int-array 256)))
    (doseq [[x y] cells
            :when (tile/in-bounds? width height x y)
            :let  [i (tile/idx width x y)]
            :when (pos? (aget ticks i))]
      (aset ticks i 0.0)
      (put! buckets sizes 0 i))
    (loop [turn 0, empty-ones 0]
      (when (< empty-ones around)
        (let [b        (rem turn around)
              size     (aget sizes b)
              ^ints is (aget buckets b)]
          (dotimes [k size]
            (let [i (aget is k)]
              (when-not (aget settled i)          ; it may be in a later bucket as well
                (aset settled i true)
                (let [x  (rem i width)
                      y  (quot i width)
                      so (aget ticks i)]
                  (dotimes [d 8]
                    (let [dx (aget n-dx d) dy (aget n-dy d)
                          nx (+ x dx)      ny (+ y dy)]
                      (when (and (<= 0 nx) (< nx width) (<= 0 ny) (< ny height))
                        (let [j     (+ nx (* ny width))
                              cost  (aget plan j)
                              diag? (and (not (zero? dx)) (not (zero? dy)))]
                          (when (and (< cost Double/POSITIVE_INFINITY)
                                     (not (aget settled j))
                                     (not (and diag? (or (aget no-cut (+ nx (* y width)))
                                                         (aget no-cut (+ x (* ny width)))))))
                            (let [t (+ so cost (if diag? slant straight))]
                              (when (< t (aget ticks j))
                                (aset ticks j t)
                                (put! buckets sizes (rem (long (/ t wide)) around) j))))))))))))
          (aset sizes b 0)
          (recur (inc turn) (if (zero? size) (inc empty-ones) 0)))))
    ticks))
