(ns sim.regions
  "Connected-component labeling of the tile grid: RimWorld's reachability cache.

   PURPOSE: let find-path reject a doomed search in O(1). When start and goal are
   both passable but lie in different connected components (separated by
   impassable terrain or player-built walls), there is provably no route, so we
   return nil WITHOUT running
   A* over the whole reachable component to rediscover that.

   THE LOAD-BEARING RULE: region connectivity MUST equal A* connectivity, or
   reachable? produces a FALSE NEGATIVE, skipping a path that exists, the one
   unacceptable bug. So labeling uses the SAME 8-connected adjacency A* steps
   with (sim.pathfinding's corner rule):
     - cardinal neighbor: connect iff both cells passable.
     - diagonal neighbor: connect iff both cells passable AND neither flanking
       cardinal is in the PathGrid's :no-cut (the corner rule: no slipping past a
       wall corner, or slantwise past a door).
   Then reachable?(a,b) <=> (= component(a) component(b)) is EXACTLY
   'A* finds a path'.

   CACHING (the design decision): regions are a pure projection of the PathGrid
   (terrain + buildings), so we memoize by PATHGRID IDENTITY in a size-1 defonce
   atom (of-pathgrid). The PathGrid (sim.pathgrid) is itself memoized on [grid,
   building-set] identity, so its identity flips exactly when passability changes
   (a new grid, or a building add/remove). A new PathGrid is a new identity, so the
   next of-pathgrid rebuilds: the cache CANNOT go stale, which matters because the
   staleness failure mode here is precisely the false negative. NOT in the world;
   NOT saved. Depends on sim.pathgrid + sim.tile; pathfinding requires regions (and
   pathgrid), never the reverse, so the graph stays acyclic. of-grid is a
   terrain-only convenience (no buildings) for tests and terrain inspection.

   CHUNKED REGION GRAPH (Spec 2): regions are now bounded to CHUNK-SIZE x
   CHUNK-SIZE cells (RimWorld's Region/GridSize = 12). Each chunk flood produces
   one or more region NODES; cross-chunk adjacency edges link them into a graph.
   A second union-find pass over the graph assigns region NODES to connected
   COMPONENTS (Districts). reachable? compares component ids: still O(1). A full
   open map spanning multiple chunks has multiple region nodes but one component.

   PORTAL REGIONS (doors): a door is a PASSABLE cell (A* steps through it) that
   the flood treats as its OWN 1-cell region. The flood will not cross a portal
   cell (it is a barrier for region growth), but build-graph still links the
   portal region to its passable neighbors via the normal corner-rule edges, so
   the two sides stay in the SAME component: reachable? <=> find-path is intact
   (a door never blocks a route). The portal region is exactly the boundary the
   rooms layer (Spec 3) flood-stops at, which is what makes a doored enclosure a
   room. Portal cells are read from the PathGrid's :portals array, so regions
   stay a pure projection of the PathGrid (the memo key is unchanged)."
  (:require
   [sim.pathgrid :as pathgrid]
   [sim.tile     :as tile]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Union-find (disjoint set) over passable cell indices, O(n·α).
;; ---------------------------------------------------------------------------

(defn- find-root
  "Representative of i's set, with path halving (points i at its grandparent as
   it climbs, keeps the tree flat without a second pass)."
  ^long [^ints parent ^long i]
  (loop [i i]
    (let [p (aget parent (int i))]
      (if (== p i)
        i
        (let [gp (aget parent (int p))]
          (aset parent (int i) gp)
          (recur (long gp)))))))

(defn- union!
  "Merge the sets of a and b, union by rank."
  [^ints parent ^ints rank ^long a ^long b]
  (let [ra (find-root parent a)
        rb (find-root parent b)]
    (when (not= ra rb)
      (let [hra (aget rank (int ra))
            hrb (aget rank (int rb))]
        (cond
          (< hra hrb) (aset parent (int ra) (int rb))
          (> hra hrb) (aset parent (int rb) (int ra))
          :else       (do (aset parent (int rb) (int ra))
                          (aset rank (int ra) (inc hra))))))))

;; ---------------------------------------------------------------------------
;; Chunking: regions are bounded to CHUNK_SIZE x CHUNK_SIZE cells (RimWorld's
;; Region.GridSize). A region id is chunk-canonical: chunk-index * MAX_PER_CHUNK
;; + a within-chunk scan-order local index. So an id is a pure function of its
;; chunk's cells (stable for untouched chunks, history-independent).
;; ---------------------------------------------------------------------------

(def ^:const chunk-size 12)
(def ^:const max-per-chunk 144)          ; chunk-size * chunk-size (worst-case bound)

(defn- n-chunks
  "Number of chunks spanning `len` cells (ceil division)."
  ^long [^long len]
  (quot (+ len (dec chunk-size)) chunk-size))

(defn- chunk-index
  "Linear index of chunk (cx, cy) given `nxc` chunks per row."
  ^long [^long cx ^long cy ^long nxc]
  (+ cx (* cy nxc)))

(defn- rid->chunk
  "Decode a region id back to its [cx cy] chunk coords."
  [^long rid ^long nxc]
  (let [ci (quot rid max-per-chunk)]
    [(rem ci nxc) (quot ci nxc)]))

(defn- legal-step?
  "Can A* step from (x,y) to adjacent (nx,ny)? Both passable; a DIAGONAL also
   needs neither flanking cardinal in :no-cut (the corner rule). Mirrors
   sim.pathfinding's rule EXACTLY; the oracle test guards the equivalence. Flanks
   are in-bounds whenever both endpoints are."
  [pg width height x y nx ny]
  (let [^doubles costs (:costs pg)
        ^booleans no-cut (:no-cut pg)
        width  (long width)
        height (long height)
        x      (long x)
        y      (long y)
        nx     (long nx)
        ny     (long ny)]
    (and (tile/in-bounds? width height nx ny)
         (< (aget costs (tile/idx width nx ny)) Double/POSITIVE_INFINITY)
         (let [dx (- nx x) dy (- ny y)]
           (or (zero? dx) (zero? dy)
               (not (or (aget no-cut (tile/idx width nx y))
                        (aget no-cut (tile/idx width x ny)))))))))

;; 8-neighbor offsets as parallel int-arrays, so the flood pops a cell and visits
;; its neighbors with NO per-cell vector-of-vectors allocation: the same zero-alloc
;; idiom build-graph (fwd-dx/fwd-dy) and pathfinding (n-dx/n-dy) already use. Flood
;; order is irrelevant (every reachable neighbor is enqueued regardless).
(def ^:private ^"[I" flood-dx (int-array [-1  0  1 -1 1 -1 0 1]))
(def ^:private ^"[I" flood-dy (int-array [-1 -1 -1  0 0  1 1 1]))

(defn- flood-chunk!
  "Reset chunk [x0..x1]x[y0..y1] from the PathGrid `pg` (blocked -> -1, portal
   -> -3, other passable -> -2), then flood its non-portal passable cells into
   region ids (base + local scan-order index), 8-connected with the corner rule,
   never leaving the chunk. Each portal (door) cell becomes its OWN 1-cell region
   (assigned the next local id, no flood) and is never absorbed by a neighbor's
   flood (the flood only consumes -2 cells), so it is a region barrier. Mutates
   `cell->region`."
  [cell->region pg width height x0 y0 x1 y1 base]
  (let [^ints  cell->region cell->region
        ^doubles costs (:costs pg)
        ^booleans portals (:portals pg)
        width  (long width)
        height (long height)
        x0     (long x0)
        y0     (long y0)
        x1     (long x1)
        y1     (long y1)
        base   (long base)]
    ;; reset: blocked -> -1, portal (passable) -> -3, other passable -> -2
    (loop [y y0]
      (when (<= y y1)
        (loop [x x0]
          (when (<= x x1)
            (let [i (tile/idx width x y)]
              (aset cell->region i
                    (int (cond
                           (>= (aget costs i) Double/POSITIVE_INFINITY) -1
                           (aget portals i)                            -3
                           :else                                       -2))))
            (recur (inc x))))
        (recur (inc y))))
    ;; scan: a portal becomes its own 1-cell region (no flood); a normal cell
    ;; seeds a region and floods its -2 neighbors (never crossing a -3 portal or
    ;; a -1 blocker). Both consume a local id, so the per-chunk id range still
    ;; fits in max-per-chunk (worst case: every cell its own region).
    (let [stack (java.util.ArrayDeque.)]
      (loop [y y0 local (long 0)]
        (when (<= y y1)
          (let [next-local
                (loop [x x0 local (long local)]
                  (if (<= x x1)
                    (let [i (tile/idx width x y)
                          s (aget cell->region i)]
                      (cond
                        (== s -3)                       ; portal: own region, no flood
                        (do (aset cell->region i (int (+ base local)))
                            (recur (inc x) (inc local)))

                        (== s -2)                       ; normal: seed + flood
                        (let [rid (+ base local)]
                          (aset cell->region i (int rid))
                          (.push stack (int i))
                          (while (not (.isEmpty stack))
                            (let [ci (int (.pop stack))
                                  cx (rem ci width) cy (quot ci width)]
                              (dotimes [k 8]
                                (let [nx (+ cx (aget flood-dx k))
                                      ny (+ cy (aget flood-dy k))]
                                  (when (and (>= nx x0) (<= nx x1) (>= ny y0) (<= ny y1))
                                    (let [ni (tile/idx width nx ny)]
                                      (when (and (== (aget cell->region ni) -2)
                                                 (legal-step? pg width height cx cy nx ny))
                                        (aset cell->region ni (int rid))
                                        (.push stack (int ni)))))))))
                          (recur (inc x) (inc local)))

                        :else                           ; -1 blocked, or already assigned
                        (recur (inc x) local)))
                    local))]
            (recur (inc y) (long next-local))))))))

(defn- build-cell->region
  "Fresh int-array (-1 everywhere), then flood every chunk."
  ^ints [pg ^long width ^long height]
  (let [arr (int-array (* width height) -1)
        nxc (n-chunks width)
        nyc (n-chunks height)]
    (dotimes [cy nyc]
      (dotimes [cx nxc]
        (let [x0 (* cx chunk-size) y0 (* cy chunk-size)
              x1 (min (dec (+ x0 chunk-size)) (dec width))
              y1 (min (dec (+ y0 chunk-size)) (dec height))
              base (* (chunk-index cx cy nxc) max-per-chunk)]
          (flood-chunk! arr pg width height x0 y0 x1 y1 base))))
    arr))

;; Forward neighbor offsets (right, down, down-right, down-left): the 4 directions
;; that visit each undirected 8-adjacency edge exactly once in a row-major scan.
;; Parallel int-arrays so pass 2 allocates no per-cell neighbor vectors.
(def ^:private ^"[I" fwd-dx (int-array [1 0  1 -1]))
(def ^:private ^"[I" fwd-dy (int-array [0 1  1  1]))

(defn- build-graph
  "From `cell->region` and the PathGrid `pg`, build {rid {:chunk [cx cy] :neighbors #{rid...}}}.
   Pass 1 seeds every region node (with its chunk, empty neighbor set). Pass 2
   adds an edge between adjacent cells in DIFFERENT regions when the step is legal
   (corner rule). All such edges are cross-chunk by construction (intra-chunk
   connected cells already share one region).

   Edges accumulate in a mutable java.util.HashMap of HashSets (the cold rebuild
   touches up to thousands of nodes), frozen to a persistent map of persistent sets
   at the end. This avoids the per-edge persistent-map path-copying that previously
   dominated the incremental rebuild. Region ids are coerced to `long` before they
   enter the HashMap, so keys/values are uniformly Long (a raw HashMap uses Java
   .equals, where Integer != Long), matching region-at's ^long return."
  [^ints cell->region pg ^long width ^long height]
  (let [^doubles costs (:costs pg)
        ^booleans no-cut (:no-cut pg)
        nxc  (n-chunks width)
        n    (* width height)
        ^java.util.HashMap nbrs (java.util.HashMap.)]   ; rid (long) -> HashSet of rid
    ;; pass 1: seed every region node with an empty neighbor set
    (loop [i 0]
      (when (< i n)
        (let [r (long (aget cell->region (int i)))]
          (when (and (>= r 0) (not (.containsKey nbrs r)))
            (.put nbrs r (java.util.HashSet.))))
        (recur (inc i))))
    ;; pass 2: add cross-region edges via the 4 forward neighbors, inlining the
    ;; corner rule on primitives (no per-cell vector allocation, no boxing of the
    ;; args a legal-step? call would incur). This MUST stay identical to
    ;; legal-step? / pathfinding's rule; the oracle tests guard the equivalence.
    ;; ny is always in-bounds below (dy >= 0, y >= 0), and a diagonal's flanks are
    ;; in-bounds whenever its target is, so only nx/ny target bounds are checked.
    (loop [i 0]
      (when (< i n)
        (let [a (long (aget cell->region (int i)))]
          (when (>= a 0)
            (let [x (rem i width) y (quot i width)]
              (dotimes [k 4]
                (let [dx (aget fwd-dx k)
                      dy (aget fwd-dy k)
                      nx (+ x dx)
                      ny (+ y dy)]
                  (when (and (>= nx 0) (< nx width) (< ny height)
                             (< (aget costs (tile/idx width nx ny)) Double/POSITIVE_INFINITY)
                             (or (zero? dx) (zero? dy)
                                 (not (or (aget no-cut (tile/idx width nx y))
                                          (aget no-cut (tile/idx width x ny))))))
                    (let [b (long (aget cell->region (tile/idx width nx ny)))]
                      (when (and (>= b 0) (not= a b))
                        (.add ^java.util.HashSet (.get nbrs a) b)
                        (.add ^java.util.HashSet (.get nbrs b) a)))))))))
        (recur (inc i))))
    ;; freeze to a persistent {rid {:chunk :neighbors}} map
    (persistent!
     (reduce (fn [m ^java.util.Map$Entry e]
               (assoc! m (.getKey e)
                       {:chunk (rid->chunk (.getKey e) nxc)
                        :neighbors (into #{} (.getValue e))}))
             (transient {})
             (.entrySet nbrs)))))

(defn- build-components
  "region->component map via union-find over the region graph. Component ids are
   scan-order canonical over SORTED region ids, so the assignment is deterministic
   (independent of union order). reachable? only compares cids for equality."
  [regions]
  (let [rids   (vec (sort (keys regions)))
        n      (count rids)
        idx-of (zipmap rids (range))
        parent (int-array n)
        rank   (int-array n)]
    (dotimes [i n] (aset parent i i))
    (doseq [r rids, nb (:neighbors (regions r))]
      (when (< (long (idx-of r)) (long (idx-of nb)))      ; each undirected edge once
        (union! parent rank (idx-of r) (idx-of nb))))
    (let [remap (java.util.HashMap.)]
      (persistent!
       (reduce (fn [m i]
                 (let [root (find-root parent i)
                       cid  (or (.get remap root)
                                (let [c (.size remap)] (.put remap root (int c)) c))]
                   (assoc! m (rids i) cid)))
               (transient {})
               (range n))))))

(defn- portal-region-set
  "Set of region ids that are PORTAL (door) regions: a 1-cell region whose cell
   is a portal. Derived by scanning cell->region against the portals array. Ids
   are coerced to `long` to match build-graph's Long region keys, so the rooms
   layer can compare them against graph nodes without an Integer/Long mismatch."
  [^ints cell->region ^booleans portals ^long n]
  (loop [i 0 acc (transient #{})]
    (if (< i n)
      (recur (inc i)
             (if (aget portals i)
               (let [r (aget cell->region i)]
                 (if (>= r 0) (conj! acc (long r)) acc))
               acc))
      (persistent! acc))))

(defn- finalize
  "Assemble the index of PathGrid `pg` from a finished cell->region array.
   :portal-regions is the set of door-cell region ids, the boundary the rooms layer
   (sim.rooms) stops its flood at."
  [pg ^ints cell->region]
  (let [width  (long (:width pg))
        height (long (:height pg))
        graph  (build-graph cell->region pg width height)]
    {:width width :height height :chunk-size chunk-size
     :cell->region cell->region
     :regions graph
     :region->component (build-components graph)
     :portal-regions (portal-region-set cell->region (:portals pg) (* width height))
     :count (count graph)}))

(defn- index
  "Full chunked region index from a PathGrid (NO cache). Used for the cold full
   build and as the from-scratch oracle in tests."
  [pg]
  (finalize pg (build-cell->region pg (:width pg) (:height pg))))

(defn- dirty-chunks
  "Set of [cx cy] chunks to flood again: those with a cell that was blocked or a door in
   the PathGrid `prev` and is not in `pg`, or the other way round. (The corners of a
   diagonal inside a chunk are in that chunk too.) O(cells) linear compare."
  [prev pg]
  (let [width (long (:width pg))
        ^booleans no-cut   (:no-cut pg)
        ^booleans portals  (:portals pg)
        ^booleans no-cut'  (:no-cut prev)
        ^booleans portals' (:portals prev)
        n (alength no-cut)]
    (loop [i 0 acc (transient #{})]
      (if (< i n)
        (recur (inc i)
               (if (and (= (aget no-cut i) (aget no-cut' i))
                        (= (aget portals i) (aget portals' i)))
                 acc
                 (conj! acc [(quot (rem i width) chunk-size)
                             (quot (quot i width) chunk-size)])))
        (persistent! acc)))))

(defn- update-cell->region
  "Clone `prev` and re-flood ONLY the dirty chunks. Untouched chunks keep their
   (stable, chunk-canonical) ids unchanged."
  [prev pg dirty]
  (let [^ints arr (aclone ^ints prev)
        width  (long (:width pg))
        height (long (:height pg))
        nxc    (n-chunks width)]
    (doseq [[cx cy] dirty]
      (let [cx (long cx) cy (long cy)
            x0 (* cx chunk-size) y0 (* cy chunk-size)
            x1 (min (dec (+ x0 chunk-size)) (dec width))
            y1 (min (dec (+ y0 chunk-size)) (dec height))
            base (* (chunk-index cx cy nxc) max-per-chunk)]
        (flood-chunk! arr pg width height x0 y0 x1 y1 base)))
    arr))

;; Size-1 memo keyed by PathGrid identity; the next change is diffed against the grid it
;; holds (the incremental path). A new PathGrid identity is a new key -> recompute, so
;; the cache CANNOT go stale (no false negatives).
(defonce ^:private cache (atom nil))     ; {:pathgrid pg :index index}

(defn of-pathgrid
  "Region index for a PathGrid, memoized by IDENTITY. On a miss with a
   dimension-compatible cached predecessor, re-floods only the chunks that changed
   (found by diffing the two grids) and rebuilds the cheap graph + components;
   otherwise a full build. A new identity always recomputes, so the cache cannot go
   stale."
  [pg]
  (let [{prev :pathgrid idx :index} @cache]
    (if (and prev (identical? pg prev))
      idx
      (let [new-index
            (if (and prev (= (:width prev) (:width pg)) (= (:height prev) (:height pg)))
              (finalize pg (update-cell->region (:cell->region idx) pg (dirty-chunks prev pg)))
              (index pg))]
        (reset! cache {:pathgrid pg :index new-index})
        new-index))))

(defn of-grid
  "Region index for a terrain-only grid (no buildings). Convenience for tests and
   terrain inspection; production reachability goes through of-pathgrid/for-world."
  [grid]
  (of-pathgrid (pathgrid/build grid [])))

;; ---------------------------------------------------------------------------
;; Queries
;; ---------------------------------------------------------------------------

(defn region-at
  "Region node id at (x, y), or -1 if impassable / out of bounds."
  ^long [{:keys [width height cell->region]} x y]
  (if (tile/in-bounds? width height x y)
    (aget ^ints cell->region (tile/idx width x y))
    -1))

(defn count-regions
  "Number of region NODES (chunk-bounded pieces) in the index. NOTE: not the
   number of connected components; on a map <= one chunk the two coincide."
  ^long [index]
  (:count index))

(defn portal-region?
  "True iff region node `rid` is a PORTAL (door) region (a 1-cell region the
   rooms flood stops at). False for normal regions and for -1 (impassable/oob)."
  [index rid]
  (contains? (:portal-regions index) (long rid)))

(defn reachable?
  "True iff a and b are both passable AND in the same connected COMPONENT of
   `world`'s PathGrid (terrain + buildings): i.e. A* would find a path. O(1):
   two region lookups + a component-id compare."
  [world [ax ay] [bx by]]
  (let [idx (of-pathgrid (pathgrid/for-world world))
        ra  (region-at idx ax ay)
        rb  (region-at idx bx by)]
    ;; INVARIANT: any rid >= 0 in :cell->region is seeded into :regions by
    ;; build-graph pass 1, and build-components maps every (keys regions). So a
    ;; non-negative ra/rb is always present in :region->component, and the get
    ;; never returns nil (no NPE on the long coercion). The >= 0 guards below are
    ;; the only gate needed.
    (and (>= ra 0) (>= rb 0)
         (== (long (get (:region->component idx) ra))
             (long (get (:region->component idx) rb))))))
