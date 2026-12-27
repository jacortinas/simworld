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

   KEEPING: regions are a pure projection of the PathGrid's :open, :portals and :deep, and
   kept by those (sim.derived). When some cells of them changed only their chunks are flooded
   again, and the nodes made again there and in the chunks round them. As what changed is
   found by comparing, the index CANNOT go stale, which matters because the staleness failure
   mode here is precisely the false negative. NOT in the world; NOT saved. Depends on
   sim.pathgrid + sim.derived + sim.tile; pathfinding requires regions (and pathgrid), never
   the reverse, so the graph stays acyclic. of-grid is a terrain-only convenience (no
   buildings) for tests and terrain inspection.

   CHUNKED REGION GRAPH (Spec 2): regions are now bounded to CHUNK-SIZE x
   CHUNK-SIZE cells (RimWorld's Region/GridSize = 12). Each chunk flood produces
   one or more region NODES; cross-chunk adjacency edges link them into a graph.
   A union-find pass over the graph assigns region NODES to connected
   COMPONENTS (Districts). reachable? compares component ids: still O(1). A full
   open map spanning multiple chunks has multiple region nodes but one component.

   PORTAL REGIONS (doors): a door is a PASSABLE cell (A* steps through it) that
   the flood treats as its OWN 1-cell region. The flood will not cross a portal
   cell (it is a barrier for region growth), but its node still links the
   portal region to its passable neighbors via the normal corner-rule edges, so
   the two sides stay in the SAME component: reachable? <=> find-path is intact
   (a door never blocks a route). The portal region is exactly the boundary the
   rooms layer (Spec 3) flood-stops at, which is what makes a doored enclosure a
   room."
  (:require
   [sim.derived  :as derived]
   [sim.pathgrid :as pathgrid]
   [sim.tile     :as tile])
  (:import
   (java.util BitSet)))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Union-find (disjoint set) over region ids, O(n*a).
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
  "Merge the sets of a and b. The lower root stays one, so a set is known by its lowest id."
  [^ints parent ^long a ^long b]
  (let [ra (find-root parent a)
        rb (find-root parent b)]
    (cond
      (< ra rb) (aset parent (int rb) (int ra))
      (< rb ra) (aset parent (int ra) (int rb)))))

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

;; 8-neighbor offsets as parallel int-arrays, so that visiting the neighbors of a cell
;; allocates nothing. Flood order is irrelevant (every reachable neighbor is enqueued
;; regardless).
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

(defn- flood-chunks!
  "Flood the `chunks` (a BitSet of chunk indices) of `cell->region` again."
  [cell->region pg chunks]
  (let [width  (long (:width pg))
        height (long (:height pg))
        nxc    (n-chunks width)]
    (derived/each-cell
     chunks 0
     (fn [c]
       (let [c  (long c)
             x0 (* chunk-size (rem c nxc))
             y0 (* chunk-size (quot c nxc))]
         (flood-chunk! cell->region pg width height x0 y0
                       (dec (min width (+ x0 chunk-size))) (dec (min height (+ y0 chunk-size)))
                       (* c max-per-chunk)))))))

(defn- each-cell-of-chunk
  "Calls (f x y) for every cell of chunk `c`."
  [width height c f]
  (let [width (long width) height (long height) c (long c)
        nxc   (n-chunks width)
        x0    (* chunk-size (rem c nxc))
        y0    (* chunk-size (quot c nxc))]
    (dotimes [dy (- (min height (+ y0 chunk-size)) y0)]
      (dotimes [dx (- (min width (+ x0 chunk-size)) x0)]
        (f (+ x0 dx) (+ y0 dy))))))

(defn- nodes
  "The region nodes of chunk `c`, in the order of their ids:
     :neighbors  ids of the regions A* can step into from it (all of another chunk, but for a
                 door and what lies round it)
     :size       how many cells it has
     :door?      is it a portal region?
     :outer?     does it lie on the edge of the map, or on the shore of water too deep to cross?"
  [pg ^ints cell->region c]
  (let [{:keys [width height]} pg
        width  (long width)
        height (long height)
        n      (* width height)
        ^booleans portals (:portals pg)
        ^booleans deep    (:deep pg)
        base   (* (long c) max-per-chunk)
        sizes  (int-array max-per-chunk)
        outer  (boolean-array max-per-chunk)
        door   (boolean-array max-per-chunk)
        links  (object-array max-per-chunk)]
    (each-cell-of-chunk
     width height c
     (fn [x y]
       (let [x (long x) y (long y)
             i (tile/idx width x y)
             a (aget cell->region i)]
         (when (<= 0 a)
           (let [k (int (- a base))]
             (aset sizes k (inc (aget sizes k)))
             (when (aget portals i) (aset door k true))
             (when-not (aget outer k)
               (if (or (zero? x) (== x (dec width)) (zero? y) (== y (dec height)))
                 (aset outer k true)
                 (derived/beside i width n #(when (aget deep (int %)) (aset outer k true)))))
             (dotimes [d 8]
               (let [nx (+ x (aget flood-dx d)) ny (+ y (aget flood-dy d))]
                 (when (tile/in-bounds? width height nx ny)
                   (let [b (aget cell->region (tile/idx width nx ny))]
                     (when (and (<= 0 b) (not (== a b))
                                (not (contains? (aget links k) (long b)))
                                (legal-step? pg width height x y nx ny))
                       (aset links k (conj (or (aget links k) #{}) (long b)))))))))))))
    (into []
          (comp (take-while #(pos? (aget sizes (int %))))
                (map (fn [k]
                       (let [k (int k)]
                         {:neighbors (or (aget links k) #{})
                          :size      (aget sizes k)
                          :door?     (aget door k)
                          :outer?    (aget outer k)}))))
          (range max-per-chunk))))

(defn- each-node
  "Calls (f id node) for every region, ascending by id."
  [chunks f]
  (dotimes [c (count chunks)]
    (let [ns (nth chunks c)]
      (dotimes [k (count ns)]
        (f (+ (* c max-per-chunk) k) (nth ns k))))))

(defn label
  "For every region id the lowest id of all the regions it is joined to, step by step; -1 for an
   id that no region has. Without `doors?` the doors join nothing, and get -1 themselves."
  ^ints [{:keys [chunks]} doors?]
  (let [n     (* (count chunks) max-per-chunk)
        up    (int-array n -1)
        part? (fn [id] (<= 0 (aget up (int id))))]
    (each-node chunks (fn [id node] (when (or doors? (not (:door? node))) (aset up (int id) (int id)))))
    (each-node chunks (fn [id node]
                        (when (part? id)
                          (run! #(when (part? %) (union! up id %)) (:neighbors node)))))
    (dotimes [id n]
      (when (part? id) (aset up id (int (find-root up id)))))
    up))

(defn- chunks-of
  "The chunks of the changed `cells`, as a BitSet, or with `round?` those round them as well."
  [cells width height round?]
  (let [nxc (n-chunks width)
        nyc (n-chunks height)
        out (BitSet.)]
    (derived/each-cell
     cells 0
     (fn [i]
       (let [cx (quot (rem (long i) (long width)) chunk-size)
             cy (quot (quot (long i) (long width)) chunk-size)
             r  (if round? 1 0)]
         (doseq [y (range (max 0 (- cy r)) (min nyc (+ cy r 1)))
                 x (range (max 0 (- cx r)) (min nxc (+ cx r 1)))]
           (.set out (int (chunk-index x y nxc)))))))
    out))

(defn- index
  "The region index of PathGrid `pg`: `old` with the chunks of `cells` done again, or all of it
   if they are nil.
     :cell->region  an int array: the region of every cell, -1 where nobody can walk
     :chunks        for every chunk its `nodes`; region id = chunk * max-per-chunk + place
     :component     `label` with the doors
     :count         how many regions there are"
  ([pg] (index pg nil nil))
  ([{:keys [width height] :as pg} old cells]
   (let [all          (* (n-chunks width) (n-chunks height))
         every        (doto (BitSet.) (.set 0 (int all)))
         cell->region (if cells
                        (aclone ^ints (:cell->region old))
                        (int-array (* (long width) (long height)) -1))
         _            (flood-chunks! cell->region pg (if cells (chunks-of cells width height false) every))
         chunks       (volatile! (if cells (:chunks old) (vec (repeat all []))))
         relinked?    (volatile! (nil? cells))]
     (derived/each-cell
      (if cells (chunks-of cells width height true) every) 0
      (fn [c]
        (let [was (nth @chunks c)
              now (nodes pg cell->region c)]
          (when (not= was now)
            (vswap! chunks assoc c now)
            (when (not= (mapv :neighbors was) (mapv :neighbors now)) (vreset! relinked? true))))))
     (let [index {:width width :height height :chunk-size chunk-size
                  :cell->region cell->region
                  :chunks       @chunks
                  :count        (transduce (map count) + 0 @chunks)}]
       (assoc index :component (if @relinked? (label index true) (:component old)))))))

(defonce ^:private cache (atom nil))

(defn of-pathgrid
  "Region index for a PathGrid, kept for as long as nobody can walk where they could not."
  [{:keys [width open portals deep] :as pg}]
  (derived/kept cache [open portals deep width]
                (fn [_] (index pg))
                (fn [old cells _] (index pg old cells))))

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

(defn- node
  "The node of region `rid`, or nil."
  [index rid]
  (let [rid (long rid)]
    (when (<= 0 rid)
      (nth (nth (:chunks index) (quot rid max-per-chunk)) (rem rid max-per-chunk) nil))))

(defn portal-region?
  "True iff region node `rid` is a PORTAL (door) region (a 1-cell region the
   rooms flood stops at). False for normal regions and for -1 (impassable/oob)."
  [index rid]
  (boolean (:door? (node index rid))))

(defn each-region
  "Calls (f id node) for every region, ascending by id. See `nodes`."
  [index f]
  (each-node (:chunks index) f))

(defn each-cell
  "Calls (f i) for the index of every cell of region `rid`."
  [{:keys [width height ^ints cell->region]} rid f]
  (let [rid (long rid)]
    (each-cell-of-chunk width height (quot rid max-per-chunk)
                        (fn [x y]
                          (let [i (tile/idx width x y)]
                            (when (== rid (aget cell->region i)) (f i)))))))

(defn reachable?
  "True iff a and b are both passable AND in the same connected COMPONENT of
   `world`'s PathGrid (terrain + buildings): i.e. A* would find a path. O(1):
   two region lookups + a component-id compare."
  [world [ax ay] [bx by]]
  (let [idx (of-pathgrid (pathgrid/for-world world))
        ra  (region-at idx ax ay)
        rb  (region-at idx bx by)]
    (and (>= ra 0) (>= rb 0)
         (let [^ints component (:component idx)]
           (== (aget component ra) (aget component rb))))))

(defn goes-to?
  "Would somebody walk from `a` to `b` of their own accord: can they, and is it no place that
   people shun, as a fire? What whoever chooses a target for them has to ask, or they choose the
   same one again and again and never set out."
  [world a b]
  (and (reachable? world a b)
       (not (pathgrid/shuns? world b))))
