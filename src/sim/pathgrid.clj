(ns sim.pathgrid
  "What it costs to walk each cell, as flat primitive arrays. Costs are ticks ADDED to
   the walker's own step, so rough ground takes the same time off a fast walker and a
   slow one. A cell costs as much as the dearest thing in it, never the sum.

   Two layers, both pure projections of the world, kept and mended by sim.derived (never
   stored, never saved):

   for-world, made from the terrain and the buildings. A tree growing or felled is not in it.
     :costs    terrain :path-cost, INFINITY where the terrain or a building blocks
     :open     cells somebody can walk on: sim.regions is made from this, :portals and
               :deep, and has to be made again only when one of them is another object
     :portals  door cells: passable, but a region of their own (the rooms boundary)
     :deep     water too deep to cross, or whatever else blocks and is no wall
     :no-cut   cells no diagonal step may pass beside: blocked ones and doors. A*,
               sim.regions and sim.movement all read the corner rule from here

   for-walking adds the trees:
     :plan     what a route planner counts: terrain, trees, furniture, plus what people
               avoid without it slowing them (water) and the wait at a door
     :stand    cells one may stop on: open ones with no tree or furniture to climb (a
               :standable? bush is none)
     :least    the cheapest :plan cost there is, for A*'s estimate

   What comes and goes all day, loose items and the frame of a half-built wall, is not in
   any array: walk-cost looks it up as somebody steps there, and routes ignore it.

   What people keep away from (point :shun: a fire) is laid over :plan only as a route is
   planned, for-planning. It stops nobody: sim.regions knows nothing of it.

   Depends on sim.tile, sim.defs, sim.derived and sim.plug only, so pathfinding and regions can
   require it without an entity cycle."
  (:require
   [sim.defs    :as defs]
   [sim.derived :as derived]
   [sim.plug    :as plug]
   [sim.tile    :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private climb-cost
  "From here up a thing's cost is for climbing onto it, and going on from one such thing
   straight to the next costs nothing more."
  13.0)

(def ^:const ^:private frame-cost
  "A building site with materials on it."
  7.0)

(defn- path-cost
  "The :path-cost of entity `e`'s def; 0.0 for none."
  ^double [e]
  (double (:path-cost (defs/thing (:def e)) 0.0)))

(defn- lay
  "The for-world layer (see the ns doc) of `grid` and what is `standing` on it, plus
   :furniture (the path cost of what is built there), :sites (cell -> blueprint id) and the
   :plan and :stand arrays before any trees. `old` with nothing but `cells` laid again, or all
   of it if they are nil: what is in a cell hangs on nothing outside of it."
  [{:keys [width height tiles]} standing old cells]
  (let [width     (long width)
        height    (long height)
        n         (* width height)
        doubles   (fn [k] (if cells (aclone ^doubles (k old)) (double-array n)))
        booleans  (fn [k] (if cells (aclone ^booleans (k old)) (boolean-array n)))
        ^doubles  costs     (doubles :costs)
        ^doubles  plan      (doubles :plan)
        ^doubles  furniture (doubles :furniture)
        ^booleans open      (booleans :open)
        ^booleans portals   (booleans :portals)
        ^booleans no-cut    (booleans :no-cut)
        ^booleans deep      (booleans :deep)
        ^booleans stand     (booleans :stand)
        cell      (fn [^long i] [(rem i width) (quot i width)])
        sites     (volatile! (if cells (:sites old) {}))
        block!    (fn [i]
                    (let [i (int i)]
                      (aset costs i Double/POSITIVE_INFINITY)
                      (aset plan i Double/POSITIVE_INFINITY)
                      (aset open i false)
                      (aset no-cut i true)
                      (aset stand i false)))
        ;; [cost plan deep?] of a terrain, looked up once for the whole map
        known     (java.util.HashMap.)
        ground    (fn [t]
                    (or (.get known t)
                        (let [walked? (tile/passable? t)
                              c       (if walked? (tile/path-cost t) Double/POSITIVE_INFINITY)
                              deep?   (not (or walked? (tile/holds-roof? t)))]
                          (doto (double-array [c (+ c (tile/avoid-cost t)) (if deep? 1.0 0.0)])
                            (->> (.put known t))))))]
    (derived/each-cell
     cells n
     (fn [i]
       (let [i (int i)
             ^doubles g (ground (nth tiles i))]
         (aset furniture i 0.0)
         (aset portals i false)
         (aset deep i (== 1.0 (aget g 2)))
         (when cells (vswap! sites dissoc (cell i)))
         (if (< (aget g 0) Double/POSITIVE_INFINITY)
           (do (aset costs i (aget g 0))
               (aset plan i (aget g 1))
               (aset open i true)
               (aset no-cut i false)
               (aset stand i true))
           (block! i)))))
    (derived/each-standing
     standing cells
     (fn [i b]
       (let [i    (int i)
             cost (path-cost b)]
         (cond
           (:blocks-path? b)         (block! i)
           (= :blueprint (:state b)) (vswap! sites assoc (cell i) (:id b))
           :else
           (do (when (pos? cost)
                 (aset furniture i cost)
                 (aset stand i false)
                 (aset plan i (+ (aget plan i) (max 0.0 (- cost (aget costs i))))))
               (when (:portal? b)
                 (aset portals i true)
                 (aset no-cut i true)
                 (aset plan i (max (aget plan i) (double (:open-ticks b 0))))))))))
    {:width width :height height :costs costs :furniture furniture :sites @sites :plan plan
     :no-cut no-cut :stand stand
     :open    (derived/or-same (:open old) open)
     :portals (derived/or-same (:portals old) portals)
     :deep    (derived/or-same (:deep old) deep)}))

(defn build
  "The for-world layer of `grid` with these `buildings` on it, made in full."
  [grid buildings]
  (lay grid (derived/standing-of grid buildings) nil nil))

(defn cost
  "Path cost of the ground at (x, y); INFINITY if out of bounds or blocked."
  ^double [pathgrid x y]
  (let [{:keys [width height]} pathgrid
        ^doubles costs (:costs pathgrid)]
    (if (tile/in-bounds? width height x y)
      (aget costs (tile/idx width x y))
      Double/POSITIVE_INFINITY)))

(defn passable?
  "True iff (x, y) is in-bounds and its cost is finite."
  [pathgrid x y]
  (< (cost pathgrid x y) Double/POSITIVE_INFINITY))

(defn portal?
  "True iff (x, y) is in-bounds and a portal (door) cell. Portal cells are always
   passable; this is the extra bit regions reads to flood them as their own region."
  [pathgrid x y]
  (let [{:keys [width height]} pathgrid
        ^booleans portals (:portals pathgrid)]
    (and (tile/in-bounds? width height x y)
         (aget portals (tile/idx width x y)))))

(defn step-open?
  "Can a walker on (x, y) step into the adjacent (nx, ny)? A diagonal also needs both
   cells it passes between to be open and no door."
  [pathgrid x y nx ny]
  (and (passable? pathgrid nx ny)
       (or (== (long x) (long nx))
           (== (long y) (long ny))
           (let [width (:width pathgrid)
                 ^booleans no-cut (:no-cut pathgrid)]
             (not (or (aget no-cut (tile/idx width nx y))
                      (aget no-cut (tile/idx width x ny))))))))

(defonce ^:private cache (atom nil))
(defonce ^:private walking-cache (atom nil))

(defn for-world
  "The PathGrid of `world`: who can walk where. :open, :portals and :deep stay the same objects
   for as long as they hold the same."
  [world]
  (let [grid      (:grid world)
        buildings (derived/standing world :building)]
    (derived/kept cache [(:tiles grid) (:width grid) buildings (defs/content)]
                  (fn [_] (lay grid buildings nil nil))
                  (fn [old cells _] (lay grid buildings old cells)))))

(defn- with-trees
  "`base` with what is `standing` of trees stamped into copies of what they change, and :least.
   As in `lay`, `old` with nothing but `cells` done again, or all of it if they are nil."
  [base standing old cells]
  (let [^doubles  costs  (:costs base)
        ^doubles  plan0  (:plan base)
        ^booleans stand0 (:stand base)
        ^doubles  ground (aclone (if cells ^doubles (:ground old) costs))
        ^doubles  plan   (aclone (if cells ^doubles (:plan old) plan0))
        ^booleans stand  (aclone (if cells ^booleans (:stand old) stand0))]
    (when cells
      (derived/each-cell cells 0 (fn [i]
                                   (let [i (int i)]
                                     (aset ground i (aget costs i))
                                     (aset plan i (aget plan0 i))
                                     (aset stand i (aget stand0 i))))))
    (derived/each-standing
     standing cells
     (fn [i t]
       (let [i     (int i)
             cost  (path-cost t)
             extra (- cost (aget ground i))]
         (when (pos? cost)
           (when-not (:standable? (defs/thing (:def t)))
             (aset stand i false))
           (when (pos? extra)                   ; never on a blocked cell: infinite already
             (aset ground i cost)
             (aset plan i (+ (aget plan i) extra)))))))
    (assoc base :ground ground :plan plan :stand stand
           :least (areduce plan i least Double/POSITIVE_INFINITY (min least (aget plan i))))))

(defn for-walking
  "for-world with the trees in it: what planning a route and taking a step read."
  [world]
  (let [grid      (:grid world)
        buildings (derived/standing world :building)
        trees     (derived/standing world :tree)]
    (derived/kept walking-cache [(:tiles grid) (:width grid) buildings trees (defs/content)]
                  (fn [_] (with-trees (for-world world) trees nil nil))
                  (fn [old cells _] (with-trees (for-world world) trees old cells)))))

(defn- both ^doubles [^doubles a ^doubles b]
  (amap a i _ (+ (aget a i) (aget b i))))

(defonce ^:private shunned-cache (atom nil))

(defn shunned
  "What people keep away from: for every cell the ticks it counts for besides what it costs,
   infinite where nobody goes of their own accord; nil if there is nothing of the kind."
  ^doubles [world]
  (let [found (into [] (keep #((:ticks %) world)) (plug/entries :shun))]
    (if (next found)
      (derived/kept shunned-cache found (fn [_] (reduce both found)))
      (first found))))

(defn shunned-ticks
  "What `shunned` says of one cell; 0 is nothing."
  ^double [world [x y]]
  (if-let [ticks (shunned world)] (aget ticks (tile/idx (:width (:grid world)) x y)) 0.0))

(defn shuns?
  "Would nobody go to `cell` of their own accord?"
  [world cell]
  (== Double/POSITIVE_INFINITY (shunned-ticks world cell)))

(def ^:const ^:private dreaded
  "What a cell nobody goes to counts for if somebody has to. RimWorld's for a fire."
  500.0)

(defonce ^:private planning-cache (atom nil))

(defn for-planning
  "What a route counts for each cell, infinite where it may not go: :plan of for-walking and what
   people shun. Whoever `dares` goes there too, if it saves them a long way."
  ^doubles [world dares?]
  (let [plan (:plan (for-walking world))]
    (if-let [ticks (shunned world)]
      (derived/kept planning-cache [plan ticks (boolean dares?)]
                    (fn [_] (both plan (if dares? (amap ticks i _ (min (double dreaded) (aget ticks i))) ticks))))
      plan)))

(defn standable?
  "May somebody stop on [x y]? Open, with nothing in it to climb over."
  [world [x y]]
  (let [{:keys [width height stand]} (for-walking world)
        ^booleans stand stand]
    (and (tile/in-bounds? width height x y)
         (aget stand (tile/idx width x y)))))

(defn plan-cost
  "What a route planner counts for stepping into [x y]; INFINITY if it cannot."
  ^double [world [x y]]
  (let [{:keys [width height plan]} (for-walking world)
        ^doubles plan plan]
    (if (tile/in-bounds? width height x y)
      (aget plan (tile/idx width x y))
      Double/POSITIVE_INFINITY)))

(defn walk-cost
  "Ticks it takes, on top of the walker's own pace, to step from `from` into the adjacent
   passable `to`: the dearest of the ground, a tree, furniture, a loose item and a
   building site's frame."
  ^double [world from to]
  (let [{:keys [width ground furniture sites]} (for-walking world)
        ^doubles ground    ground
        ^doubles furniture furniture
        from-i   (tile/idx width (first from) (second from))
        to-i     (tile/idx width (first to) (second to))
        built    (aget furniture to-i)
        climbed? (and (>= built climb-cost) (>= (aget furniture from-i) climb-cost))
        site     (get-in world [:entities (get sites to)])]
    (reduce (fn [most id] (max (double most) (path-cost (get-in world [:entities id]))))
            (max (aget ground to-i)
                 (if climbed? 0.0 built)
                 (if (seq (:delivered site)) frame-cost 0.0))
            (get-in world [:item-cells to]))))
