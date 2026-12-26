(ns sim.pathfinding
  "8-directional A* pathfinding over the tile grid.

   The search state is flattened onto per-call PRIMITIVE ARRAYS keyed by the
   linear tile index (+ x (* y width)): g-score (double-array), came-from
   predecessor (int-array, -1 = none), and a closed boolean-array. The open set
   is a java.util.PriorityQueue of Entry records ordered by (f-score, then
   index). That secondary key makes the order TOTAL, so the returned path is a
   function of (map, walker's pace, start, goal) alone, never of heap shape, which
   is the determinism guarantee.

   A step costs the walker's own ticks for a straight step (x sqrt2 on a diagonal)
   PLUS what the PathGrid's :plan counts for the cell entered. Because the second part
   is the same for everybody, a slow walker will push through a thicket a fast one goes
   round. What sim.movement charges for the walk itself differs in one thing: ground
   people avoid (water) and a closed door count more here than they take to walk. The
   hot loop reads the shared, memoized arrays, so it never builds a per-search snapshot
   or deref's the defs registry per neighbor.

   The heuristic is the octile distance at the walker's pace plus the PathGrid's
   cheapest cost (:least) for each step still needed. No step costs less than that, so it
   is admissible AND consistent, which is what lets A* finalize a node at its first
   non-closed poll: no decrease-key and no reopening, stale queue entries are simply
   skipped (lazy deletion).

   Remaining endgame (architecture notes): per-worker scratch buffers + a
   generation stamp to skip the per-call array fills, then hierarchical A* (HPA*)
   with a region/reachability cache for large maps with frequent re-paths."
  (:require
   [sim.defs     :as defs]
   [sim.pathgrid :as pathgrid]
   [sim.regions  :as regions]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

;; sqrt 2: a diagonal step covers that many times the distance of a straight one.
;; ^:const, not a type hint, to avoid the ^double-on-def trap.
(def ^:const root2 1.4142135623730951)

(defn stride
  "How far the step from `from` to the adjacent `to` is: 1, or sqrt 2 slantwise."
  ^double [[^long fx ^long fy] [^long tx ^long ty]]
  (if (and (not= fx tx) (not= fy ty)) root2 1.0))

;; The 8 neighbor offsets, as parallel index arrays (no per-node seq/vector
;; allocation). Order is irrelevant to the result: the (f, idx) tie-break
;; decides between equal-cost routes, not emission order.
(def ^:private ^"[I" n-dx (int-array [-1 -1 -1  0 0  1 1 1]))
(def ^:private ^"[I" n-dy (int-array [-1  0  1 -1 1 -1 0 1]))

;; Open-set entry: a node index with its f-score, frozen at push time. Ordered
;; by (f asc, idx asc), a TOTAL order, so heap shape can't change the result.
(deftype Entry [^double f ^int idx]
  Comparable
  (compareTo [_ other]
    (let [o ^Entry other
          c (Double/compare f (.f o))]
      (if (zero? c) (Integer/compare idx (.idx o)) c))))

(defn- reconstruct-idx
  "Walk the came-from int-array from goal-idx back to start-idx, decoding each
   linear index to [x y]; returns the start->goal vector. The -1 sentinel is a
   defensive corrupt-state guard (a consistent heuristic always links goal back
   to start): hitting it returns nil."
  [^ints came-from ^long width ^long start-idx ^long goal-idx]
  (loop [i goal-idx acc '()]
    (let [acc (conj acc [(rem i width) (quot i width)])]
      (if (== i start-idx)
        (vec acc)
        (let [p (aget came-from (int i))]
          (if (neg? p) nil (recur (long p) acc)))))))

(defn- walker-ticks
  "Ticks an ordinary colonist takes for a straight step on bare floor."
  ^double []
  (double (:move-ticks (defs/thing :colonist))))

(defn find-path
  "Find a path from start [x y] to goal [x y] over the world's grid, stepping in
   8 directions, for a walker who takes `ticks` for a straight step (an ordinary
   colonist's by default). Returns a vector of [x y] tiles inclusive of start and
   goal, or nil if no path exists."
  ([world start goal] (find-path world start goal (walker-ticks)))
  ([world start goal ticks]
   (let [grid   (:grid world)
         width  (long (:width grid))
         height (long (:height grid))
         sx     (long (first start))
         sy     (long (second start))
         gx     (long (first goal))
         gy     (long (second goal))]
     (cond
       (and (== sx gx) (== sy gy)) [start]

       ;; Guard start AND goal: the sized arrays would throw out of bounds.
       (not (and (tile/in-bounds? width height sx sy)
                 (tile/in-bounds? width height gx gy)))
       nil

       ;; O(1) doomed-path rejection (RimWorld's reachability cache): an end is
       ;; impassable, or they are in different connected components. Provably no route,
       ;; so skip A* instead of letting it explore the whole reachable component to
       ;; conclude the same.
       (not (regions/reachable? world start goal))
       nil

       :else
       (let [n         (* width height)
             pg        (pathgrid/for-walking world)
             ;; Shared PathGrid arrays, read-only. INFINITY = impassable.
             ^doubles  cost   (:plan pg)
             ^booleans no-cut (:no-cut pg)
             straight  (double ticks)
             slant     (* straight root2)
             ;; the least a straight and a slanted step can cost
             least     (+ straight (double (:least pg)))
             least-sl  (+ slant (double (:least pg)))
             g-score   (double-array n Double/POSITIVE_INFINITY)
             came-from (int-array n -1)
             closed    (boolean-array n)
             ^java.util.PriorityQueue pq (java.util.PriorityQueue.)
             start-idx (int (+ sx (* sy width)))
             goal-idx  (int (+ gx (* gy width)))]
         (aset g-score start-idx 0.0)
         (.add pq (Entry. 0.0 start-idx))
         (loop []
           (if (.isEmpty pq)
             nil
             (let [e   ^Entry (.poll pq)
                   cur (.idx e)]
               (cond
                 (== cur goal-idx) (reconstruct-idx came-from width start-idx goal-idx)
                 (aget closed cur) (recur)               ; stale entry, node already final
                 :else
                 (do
                   (aset closed cur true)
                   (let [cx (rem cur width)
                         cy (quot cur width)
                         gc (aget g-score cur)]
                     (dotimes [k 8]
                       (let [dx (aget n-dx k)
                             dy (aget n-dy k)
                             nx (+ cx dx)
                             ny (+ cy dy)]
                         (when (and (>= nx 0) (< nx width) (>= ny 0) (< ny height))
                           (let [nidx  (int (+ nx (* ny width)))
                                 ncost (aget cost nidx)]
                             (when (and (not (aget closed nidx))
                                        (< ncost Double/POSITIVE_INFINITY))
                               (let [diag (and (not (zero? dx)) (not (zero? dy)))]
                                 ;; corner rule: no diagonal past a blocked cell or a
                                 ;; door. Both flanks are in-bounds whenever the
                                 ;; diagonal neighbor is.
                                 (when-not (and diag
                                                (or (aget no-cut (int (+ nx (* cy width))))
                                                    (aget no-cut (int (+ cx (* ny width))))))
                                   (let [tentative (+ gc ncost (if diag slant straight))]
                                     (when (< tentative (aget g-score nidx))
                                       (aset g-score nidx tentative)
                                       (aset came-from nidx cur)
                                       (let [ax (Math/abs (- nx gx))
                                             ay (Math/abs (- ny gy))
                                             lo (min ax ay)]
                                         (.add pq (Entry. (+ tentative
                                                             (* least-sl lo)
                                                             (* least (- (max ax ay) lo)))
                                                          nidx))))))))))))
                     (recur))))))))))))
