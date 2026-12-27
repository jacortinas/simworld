(ns sim.pathfinding
  "8-directional A* pathfinding over the tile grid.

   The search state is flattened onto PRIMITIVE ARRAYS keyed by the linear tile index
   (+ x (* y width)): g-score, came-from predecessor, and a mark that says how far the
   search has got with the cell. The open set is a binary heap on two more arrays, ordered
   by (f-score, then index). That secondary key makes the order TOTAL, so the returned path
   is a function of (map, walker's pace, start, goal) alone, never of heap shape, which is
   the determinism guarantee.

   Each thread keeps its arrays from one search to the next (`Buffers`), for a map's worth of
   them is a megabyte. Nothing is cleared: a mark holds the number of the search that made it,
   and what an earlier one left behind counts as never looked at.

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

   Remaining endgame (architecture notes): hierarchical A* (HPA*) with a
   region/reachability cache for large maps with frequent re-paths."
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

;; What a thread searches with. `mark` of a cell is 2n once search number n has reached it, so
;; that its g and from are this search's, and 2n+1 once it is settled. A long never runs out of
;; numbers. The open set is a heap: `fs` and `cells` hold what was pushed, `size` how much of it
;; is left, ordered by (f asc, cell asc), a TOTAL order, so its shape can't change the result.
(definterface IBuffers
  (^long begin [] "Forget the last search. The mark of a cell reached in this one.")
  (^void push [^double f ^int cell])
  (^int pop [] "The first cell in the order, taken out; -1 when there is none."))

(deftype Buffers [^doubles g ^ints from ^longs mark
                  ^:unsynchronized-mutable ^long search
                  ^:unsynchronized-mutable ^doubles fs
                  ^:unsynchronized-mutable ^ints cells
                  ^:unsynchronized-mutable ^long size]
  IBuffers
  (begin [_]
    (set! size 0)
    (set! search (inc search))
    (* 2 search))
  (push [_ f cell]
    (when (== size (alength fs))
      (set! fs (java.util.Arrays/copyOf fs (* 2 (alength fs))))
      (set! cells (java.util.Arrays/copyOf cells (* 2 (alength cells)))))
    (let [fs fs cells cells]
      ;; up from the end, past every parent that comes after it
      (loop [k size]
        (let [p (quot (dec k) 2)]
          (if (and (pos? k)
                   (or (< f (aget fs p)) (and (== f (aget fs p)) (< cell (aget cells p)))))
            (do (aset fs k (aget fs p))
                (aset cells k (aget cells p))
                (recur p))
            (do (aset fs k f)
                (aset cells k cell))))))
    (set! size (inc size)))
  (pop [_]
    (if (zero? size)
      (int -1)
      (let [fs fs cells cells
            top  (aget cells 0)
            n    (dec size)
            f    (aget fs n)
            cell (aget cells n)]
        (set! size n)
        ;; the last one goes in at the top and down, past the lesser child each time
        (loop [k 0]
          (let [l (inc (* 2 k))
                r (inc l)
                c (if (and (< r n)
                           (or (< (aget fs r) (aget fs l))
                               (and (== (aget fs r) (aget fs l)) (< (aget cells r) (aget cells l)))))
                    r l)]
            (if (and (< c n)
                     (or (< (aget fs c) f) (and (== (aget fs c) f) (< (aget cells c) cell))))
              (do (aset fs k (aget fs c))
                  (aset cells k (aget cells c))
                  (recur c))
              (do (aset fs k f)
                  (aset cells k cell)))))
        top))))

;; A plain def: a reload makes Buffers another class, and those of the old one must go with it.
(def ^:private ^ThreadLocal kept (ThreadLocal.))

(defn- buffers
  "This thread's Buffers, with room for a map of `n` cells."
  [^long n]
  (let [^Buffers b (.get kept)]
    (if (and b (<= n (alength ^longs (.mark b))))
      b
      (let [b (Buffers. (double-array n) (int-array n) (long-array n) 0
                        (double-array 1024) (int-array 1024) 0)]
        (.set kept b)
        b))))

(defn- reconstruct-idx
  "Walk came-from back from goal-idx to start-idx, decoding each linear index to [x y];
   returns the start->goal vector. For a goal that was reached: every cell on the way back
   was reached in the same search."
  [^ints came-from ^long width ^long start-idx ^long goal-idx]
  (loop [i goal-idx acc '()]
    (let [acc (conj acc [(rem i width) (quot i width)])]
      (if (== i start-idx)
        (vec acc)
        (recur (long (aget came-from i)) acc)))))

(defn- walker-ticks
  "Ticks an ordinary colonist takes for a straight step on bare floor."
  ^double []
  (double (:move-ticks (defs/thing :colonist))))

(defn find-path
  "Find a path from start [x y] to goal [x y] over the world's grid, stepping in
   8 directions, for a walker who takes `ticks` for a straight step (an ordinary
   colonist's by default) and who `dares?` to go through a fire. Returns a vector of [x y]
   tiles inclusive of start and goal, or nil if no path exists."
  ([world start goal] (find-path world start goal (walker-ticks)))
  ([world start goal ticks] (find-path world start goal ticks false))
  ([world start goal ticks dares?]
   (let [grid   (:grid world)
         width  (long (:width grid))
         height (long (:height grid))
         sx     (long (first start))
         sy     (long (second start))
         gx     (long (first goal))
         gy     (long (second goal))]
     (cond
       (and (== sx gx) (== sy gy)) [start]

       ;; Guard start AND goal: off the map there is no cell to look at.
       (not (and (tile/in-bounds? width height sx sy)
                 (tile/in-bounds? width height gx gy)))
       nil

       ;; O(1) doomed-path rejection (RimWorld's reachability cache): an end is
       ;; impassable, or they are in different connected components. Provably no route,
       ;; so skip A* instead of letting it explore the whole reachable component to
       ;; conclude the same.
       (not (regions/reachable? world start goal))
       nil

       ;; Nor would the walker ever step on it.
       (and (not dares?) (pathgrid/shuns? world goal))
       nil

       :else
       (let [n         (* width height)
             pg        (pathgrid/for-walking world)
             ;; Shared PathGrid arrays, read-only. INFINITY = impassable.
             ^doubles  cost   (pathgrid/for-planning world dares?)
             ^booleans no-cut (:no-cut pg)
             straight  (double ticks)
             slant     (* straight root2)
             ;; the least a straight and a slanted step can cost
             least     (+ straight (double (:least pg)))
             least-sl  (+ slant (double (:least pg)))
             ^Buffers  b      (buffers n)
             ^doubles g-score   (.g b)
             ^ints    came-from (.from b)
             ^longs   mark      (.mark b)
             reached   (.begin b)
             settled   (inc reached)
             start-idx (int (+ sx (* sy width)))
             goal-idx  (int (+ gx (* gy width)))]
         (aset g-score start-idx 0.0)
         (aset mark start-idx reached)
         (.push b 0.0 start-idx)
         (loop []
           (let [cur (.pop b)]
             (cond
               (neg? cur)                   nil
               (== cur goal-idx)            (reconstruct-idx came-from width start-idx goal-idx)
               (== (aget mark cur) settled) (recur)     ; stale entry, node already final
               :else
               (do
                 (aset mark cur settled)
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
                               ncost (aget cost nidx)
                               seen  (aget mark nidx)]
                           (when (and (not (== seen settled))
                                      (< ncost Double/POSITIVE_INFINITY))
                             (let [diag (and (not (zero? dx)) (not (zero? dy)))]
                               ;; corner rule: no diagonal past a blocked cell or a
                               ;; door. Both flanks are in-bounds whenever the
                               ;; diagonal neighbor is.
                               (when-not (and diag
                                              (or (aget no-cut (int (+ nx (* cy width))))
                                                  (aget no-cut (int (+ cx (* ny width))))))
                                 (let [tentative (+ gc ncost (if diag slant straight))]
                                   (when (or (not (== seen reached))
                                             (< tentative (aget g-score nidx)))
                                     (aset mark nidx reached)
                                     (aset g-score nidx tentative)
                                     (aset came-from nidx cur)
                                     (let [ax (Math/abs (- nx gx))
                                           ay (Math/abs (- ny gy))
                                           lo (min ax ay)]
                                       (.push b (+ tentative
                                                   (* least-sl lo)
                                                   (* least (- (max ax ay) lo)))
                                              nidx)))))))))))
                   (recur)))))))))))
