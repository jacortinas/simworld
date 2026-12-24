(ns sim.pathgrid
  "What it costs to walk each cell, as flat primitive arrays. Costs are ticks ADDED to
   the walker's own step, so rough ground takes the same time off a fast walker and a
   slow one. A cell costs as much as the dearest thing in it, never the sum.

   Two layers, both memoized pure projections of the world (never stored, never saved):

   for-world, keyed on [grid identity, building-set identity], changes only when somebody
   can walk somewhere they could not before, or the other way round. sim.regions,
   sim.rooms and sim.roof-support are keyed on it in turn, so it must NOT change for
   less: a tree growing or felled is not in it.
     :costs    terrain :path-cost, INFINITY where the terrain or a building blocks
     :portals  door cells: passable, but a region of their own (the rooms boundary)
     :no-cut   cells no diagonal step may pass beside: blocked ones and doors. A*,
               sim.regions and sim.movement all read the corner rule from here

   for-walking adds the trees, keyed on the tree set as well:
     :plan     what a route planner counts: terrain, trees, furniture, plus what people
               avoid without it slowing them (water) and the wait at a door
     :stand    cells one may stop on: open ones with no tree or furniture to climb (a
               :standable? bush is none)
     :least    the cheapest :plan cost there is, for A*'s estimate

   What comes and goes all day, loose items and the frame of a half-built wall, is not in
   any array: walk-cost looks it up as somebody steps there, and routes ignore it.

   Depends on sim.tile and sim.defs only (it reads the world by raw get-in), so
   pathfinding and regions can require it without an entity cycle."
  (:require
   [sim.defs :as defs]
   [sim.tile :as tile]))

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

(defn build
  "The for-world layer (see the ns doc) for `grid` and a seq of building entities, plus
   :furniture (the path cost of what is built there), :sites (cell -> blueprint id) and the
   :plan and :stand arrays before any trees. A building stamps every cell of its :size."
  [{:keys [width height tiles]} buildings]
  (let [width     (long width)
        height    (long height)
        n         (* width height)
        costs     (double-array n)
        plan      (double-array n)
        furniture (double-array n)
        portals   (boolean-array n)
        no-cut    (boolean-array n)
        stand     (boolean-array n)
        block!    (fn [i]
                    (let [i (int i)]
                      (aset costs i Double/POSITIVE_INFINITY)
                      (aset plan i Double/POSITIVE_INFINITY)
                      (aset no-cut i true)
                      (aset stand i false)))
        ;; [cost plan] of a terrain, looked up once for the whole map
        known     (java.util.HashMap.)
        ground    (fn [t]
                    (or (.get known t)
                        (let [c (if (tile/passable? t) (tile/path-cost t) Double/POSITIVE_INFINITY)]
                          (doto (double-array [c (+ c (tile/avoid-cost t))]) (->> (.put known t))))))
        sites     (volatile! {})]
    (dotimes [i n]
      (let [^doubles g (ground (nth tiles i))]
        (if (< (aget g 0) Double/POSITIVE_INFINITY)
          (do (aset costs i (aget g 0))
              (aset plan i (aget g 1))
              (aset stand i true))
          (block! i))))
    (doseq [b     buildings
            :let  [[ox oy] (:pos b)
                   [w h]   (:size b [1 1])]
            :when (and ox oy)
            dy    (range h)
            dx    (range w)
            :let  [x (+ (long ox) (long dx))
                   y (+ (long oy) (long dy))]
            :when (tile/in-bounds? width height x y)]
      (let [i    (tile/idx width x y)
            cost (path-cost b)]
        (cond
          (:blocks-path? b)          (block! i)
          (= :blueprint (:state b))  (vswap! sites assoc [x y] (:id b))
          :else
          (do (when (pos? cost)
                (aset furniture i cost)
                (aset stand i false)
                (aset plan i (+ (aget plan i) (max 0.0 (- cost (aget costs i))))))
              (when (:portal? b)
                (aset portals i true)
                (aset no-cut i true)
                (aset plan i (max (aget plan i) (double (:open-ticks b 0)))))))))
    {:width width :height height :costs costs :portals portals :no-cut no-cut
     :furniture furniture :sites @sites :plan plan :stand stand}))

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

(defn- entities-of
  "Entities of `kind` in `world` (read by raw get-in; no sim.entity dependency)."
  [world kind]
  (keep #(get-in world [:entities %]) (get-in world [:kinds kind])))

;; Size-1 memos, one per layer.
(defonce ^:private cache (atom nil))          ; {:grid <grid> :bset <building ids> :pathgrid <pg>}
(defonce ^:private walking-cache (atom nil))  ; {:base <pg> :tset <tree ids> :pathgrid <pg>}

(defn for-world
  "Memoized PathGrid for `world`, keyed on [grid identity, building-set identity]: who can
   walk where. A world with no buildings yields a terrain-only PathGrid."
  [world]
  (let [grid (:grid world)
        bset (get-in world [:kinds :building])
        c    @cache]
    (if (and c (identical? grid (:grid c)) (identical? bset (:bset c)))
      (:pathgrid c)
      (let [pg (build grid (entities-of world :building))]
        (reset! cache {:grid grid :bset bset :pathgrid pg})
        pg))))

(defn- with-trees
  "`pathgrid` with `trees` stamped into copies of what they change, and :least."
  [pathgrid trees]
  (let [width  (long (:width pathgrid))
        height (long (:height pathgrid))
        ground (aclone ^doubles (:costs pathgrid))
        plan   (aclone ^doubles (:plan pathgrid))
        stand  (aclone ^booleans (:stand pathgrid))]
    (doseq [t trees]
      (let [cost  (path-cost t)
            [x y] (:pos t)]
        (when (and (pos? cost) x (tile/in-bounds? width height x y))
          (let [i     (tile/idx width x y)
                extra (- cost (aget ground i))]
            (when-not (:standable? (defs/thing (:def t)))
              (aset stand i false))
            (when (pos? extra)                   ; never on a blocked cell: infinite already
              (aset ground i cost)
              (aset plan i (+ (aget plan i) extra)))))))
    (assoc pathgrid :ground ground :plan plan :stand stand
           :least (areduce plan i least Double/POSITIVE_INFINITY (min least (aget plan i))))))

(defn for-walking
  "for-world with the trees in it: what planning a route and taking a step read."
  [world]
  (let [base (for-world world)
        tset (get-in world [:kinds :tree])
        c    @walking-cache]
    (if (and c (identical? base (:base c)) (identical? tset (:tset c)))
      (:pathgrid c)
      (let [pg (with-trees base (entities-of world :tree))]
        (reset! walking-cache {:base base :tset tset :pathgrid pg})
        pg))))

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
