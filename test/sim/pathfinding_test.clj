(ns sim.pathfinding-test
  "Tests for 8-directional A* over the tile grid. All headless: find-path is
   pure (world,start,goal)->path. We assert exact optimal paths because, with
   uniform grass and the octile heuristic, the minimum-cost route is unique for
   these fixtures."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.tile        :as tile]
   [sim.entity      :as entity]
   [sim.pathfinding :as pathfinding]
   [sim.pathgrid    :as pathgrid]))

(defn- world-of
  "A bare world holding just a grid and `things`."
  [grid & things]
  (reduce entity/add-entity {:grid grid :entities {} :kinds (entity/empty-kinds)} things))

;; ---------------------------------------------------------------------------
;; find-path: diagonals are allowed and preferred when cheaper.
;; ---------------------------------------------------------------------------

(deftest diagonal-beats-the-manhattan-route
  (testing "a clear diagonal goal is reached by stepping diagonally, not in an L"
    (let [w    (world-of (tile/make-grid 4 4))
          path (pathfinding/find-path w [0 0] [3 3])]
      (is (= [[0 0] [1 1] [2 2] [3 3]] path)
          "straight diagonal: 4 tiles, not the 7-tile Manhattan path"))))

(deftest diagonal-is-strictly-shorter-than-four-connected
  (testing "the 8-connected route uses fewer tiles than a 4-connected one would"
    (let [w    (world-of (tile/make-grid 6 6))
          path (pathfinding/find-path w [0 0] [4 4])]
      (is (= 5 (count path)) "5 tiles (4 diagonal steps) vs 9 for Manhattan"))))

;; ---------------------------------------------------------------------------
;; Corner rule: a diagonal step is blocked when EITHER flanking cardinal cell
;; is impassable (strict: no clipping past a wall corner) or a door.
;; ---------------------------------------------------------------------------

(deftest diagonal-cannot-cut-a-wall-corner
  (testing "with a wall flanking the diagonal, the pawn routes around it"
    (let [g    (tile/set-tile (tile/make-grid 4 4) 1 0 :wall) ; flanks [0 0]->[1 1]
          path (pathfinding/find-path (world-of g) [0 0] [1 1])]
      (is (= [[0 0] [0 1] [1 1]] path)
          "goes around via the open cardinal, never the cut diagonal")
      (is (not= [[0 0] [1 1]] path) "the corner-cutting diagonal is refused"))))

(deftest boxed-in-by-corner-walls-has-no-path
  (testing "both cardinals walled means the only exit is a forbidden corner cut"
    (let [g (-> (tile/make-grid 4 4)
                (tile/set-tile 1 0 :wall)
                (tile/set-tile 0 1 :wall))
          path (pathfinding/find-path (world-of g) [0 0] [2 2])]
      (is (nil? path) "no legal route out: the diagonal would cut the corner"))))

(deftest nobody-squeezes-slantwise-past-a-door
  (let [w (world-of (tile/make-grid 3 3) (entity/make-door [1 0]))]
    (is (= [[0 0] [0 1] [1 1]] (pathfinding/find-path w [0 0] [1 1])))
    (is (= [[0 1] [1 0]] (pathfinding/find-path w [0 1] [1 0])) "into a door standing alone is no corner")))

;; ---------------------------------------------------------------------------
;; What people go round.
;; ---------------------------------------------------------------------------

(defn- crossing
  "The route across a 30x15 map from the middle of the left edge to the middle of the right,
   with `terrain` in the block of `cells`, or a tree on each of them when it is :tree."
  [terrain cells]
  (let [grid (tile/make-grid 30 15)]
    (pathfinding/find-path
     (if (= :tree terrain)
       (apply world-of grid (map entity/make-tree cells))
       (world-of (reduce (fn [g [x y]] (tile/set-tile g x y terrain)) grid cells)))
     [0 7] [29 7])))

(defn- block [w h] (for [x (range 12 (+ 12 w)) y (range (- 7 (quot h 2)) (+ 8 (quot h 2)))] [x y]))

(deftest routes-go-round-a-wood-and-a-pond
  (is (not-any? (set (block 8 7)) (crossing :tree (block 8 7))))
  (is (not-any? (set (block 4 11)) (crossing :water (block 4 11))))
  (testing "but a stream right across the map is waded, at its narrowest"
    (let [stream (remove #{[12 1]} (for [x [12 13] y (range 15)] [x y]))]
      (is (= 1 (count (filter (set stream) (crossing :water stream))))))))

(deftest a-door-is-worth-a-short-detour
  (let [wall  (fn [gap] (for [y (range 9) :when (not (#{4 gap} y))] (entity/make-building [4 y])))
        route (fn [gap] (pathfinding/find-path
                         (apply world-of (tile/make-grid 9 9) (entity/make-door [4 4]) (wall gap))
                         [0 4] [8 4]))]
    (is (some #{[4 5]} (route 5)) "an open gap beside it")
    (is (some #{[4 4]} (route 8)) "but not one at the far end of the wall")))

;; ---------------------------------------------------------------------------
;; Unchanged invariants.
;; ---------------------------------------------------------------------------

(deftest impassable-goal-returns-nil
  (let [g (tile/set-tile (tile/make-grid 5 5) 2 2 :wall)]
    (is (nil? (pathfinding/find-path (world-of g) [0 0] [2 2])))))

(deftest same-start-and-goal-is-a-single-tile
  (let [w (world-of (tile/make-grid 5 5))]
    (is (= [[2 2]] (pathfinding/find-path w [2 2] [2 2])))))

;; ---------------------------------------------------------------------------
;; Region short-circuit: find-path rejects a provably-doomed search in O(1)
;; via sim.regions/reachable? (passable but different connected component) and,
;; as a side effect, an impassable START (the reachability check is symmetric,
;; where the old goal-only guard let A* step OUT of a wall).
;; ---------------------------------------------------------------------------

(deftest impassable-start-has-no-path
  (testing "you cannot path out of a wall: an impassable start returns nil
            (the old goal-only guard let A* expand from the impassable cell)"
    (let [g (tile/set-tile (tile/make-grid 4 4) 0 0 :wall)]
      (is (nil? (pathfinding/find-path (world-of g) [0 0] [3 3]))
          "start on a wall is unreachable, even from an adjacent open cell"))))

(deftest unreachable-passable-goal-returns-nil
  (testing "a passable goal sealed in another component returns nil: the region
            short-circuit (A* would otherwise explore the whole reachable
            component just to conclude the same)"
    (let [g (reduce (fn [g y] (tile/set-tile g 2 y :wall))
                    (tile/make-grid 5 4)
                    (range 4))]                         ; wall column splits the grid
      (is (nil? (pathfinding/find-path (world-of g) [0 0] [4 0]))
          "left-room start, right-room goal: no route across the wall"))))

(deftest building-blocks-the-only-corridor
  (testing "a wall entity on the sole corridor cell severs the path: find-path
            reads the PathGrid (terrain + buildings), not terrain alone"
    (let [g (tile/make-grid 3 1)                 ; [0 0][1 0][2 0], all grass
          w (entity/add-entity {:grid g :entities {} :kinds (entity/empty-kinds)}
                               (entity/make-building [1 0]))]
      (is (nil? (pathfinding/find-path w [0 0] [2 0]))
          "the wall on [1 0] leaves no route"))))

;; ---------------------------------------------------------------------------
;; Determinism: the tie-break is a TOTAL order (f, then linear index), so the
;; returned path is a total function of (grid, start, goal), independent of the
;; open-set container (this is what makes the future PriorityQueue swap safe).
;; ---------------------------------------------------------------------------

(deftest tie-break-prefers-lower-linear-index
  (testing "among equal-cost routes the lower linear-index intermediate wins:
            [0 0]->[2 1] ties via [1 0] (idx 1) or [1 1] (idx 5)"
    (let [w (world-of (tile/make-grid 4 4))]
      (is (= [[0 0] [1 0] [2 1]] (pathfinding/find-path w [0 0] [2 1]))))))

;; ---------------------------------------------------------------------------
;; Oracle property test: an independent, exhaustive Dijkstra (no heuristic) over the
;; documented cost model and corner rule. find-path must return an optimal-cost, valid
;; path (or nil iff unreachable). We assert COST-equality, not path-equality: two distinct
;; min-cost routes are both correct, so the oracle's route need not match A*'s.
;; ---------------------------------------------------------------------------

(defn- step-cost
  "What the planner should count for the step: the walker's `ticks`, more on a diagonal, and
   the cell's planning cost."
  [world ticks [fx fy] [tx ty :as to]]
  (+ (* ticks (if (and (not= fx tx) (not= fy ty)) (Math/sqrt 2.0) 1.0))
     (pathgrid/plan-cost world to)))

(defn- passable-at?
  [{:keys [width height] :as grid} x y]
  (and (tile/in-bounds? width height x y)
       (tile/passable? (tile/tile-at grid x y))))

(defn- legal-step?
  [{:keys [grid] :as world} [fx fy] [tx ty]]
  (let [dx (- (long tx) (long fx)) dy (- (long ty) (long fy))
        doors   (into #{} (comp (filter :portal?) (map :pos)) (entity/buildings world))
        corner? (fn [x y] (and (passable-at? grid x y) (not (doors [x y]))))]
    (and (<= (Math/abs dx) 1) (<= (Math/abs dy) 1)
         (not (and (zero? dx) (zero? dy)))
         (passable-at? grid tx ty)
         (or (zero? dx) (zero? dy)
             (and (corner? tx fy) (corner? fx ty))))))

(defn- legal-steps
  "The legal 8-connected neighbors of `node` (in-bounds, passable, no corner cut)."
  [world [x y]]
  (for [dx [-1 0 1] dy [-1 0 1]
        :let  [to [(+ (long x) dx) (+ (long y) dy)]]
        :when (legal-step? world [x y] to)]
    to))

(defn- oracle-cost
  "Optimal 8-connected path cost start->goal, or nil if unreachable. Plain Dijkstra (a
   sorted-set frontier keyed by [dist idx node] for a total order); independent of
   sim.pathfinding's A*."
  [world ticks start goal]
  (let [width  (:width (:grid world))
        idx-of (fn [[x y]] (tile/idx width x y))]
    (loop [dist {start 0.0}
           pq   (sorted-set [0.0 (idx-of start) start])]
      (if-let [[d _ node :as top] (first pq)]
        (cond
          (= node goal) d
          (> (double d) (double (get dist node Double/POSITIVE_INFINITY)))
          (recur dist (disj pq top))                       ; stale entry
          :else
          (let [[dist' pq']
                (reduce (fn [[dm q] nb]
                          (let [nd (+ (double d) (double (step-cost world ticks node nb)))]
                            (if (< nd (double (get dm nb Double/POSITIVE_INFINITY)))
                              [(assoc dm nb nd) (conj q [nd (idx-of nb) nb])]
                              [dm q])))
                        [dist (disj pq top)]
                        (legal-steps world node))]
            (recur dist' pq')))
        (get dist goal)))))                                ; frontier empty -> nil if unreached

(defn- path-cost
  [world ticks path]
  (reduce + 0.0 (map #(step-cost world ticks %1 %2) path (rest path))))

(defn- path-valid?
  [world start goal path]
  (and (vector? path)
       (= start (first path))
       (= goal (peek path))
       (every? (fn [[a b]] (legal-step? world a b)) (map vector path (rest path)))))

(deftest find-path-matches-oracle-on-random-maps
  (testing "find-path returns an optimal-cost, valid path, or nil iff unreachable,
            checked against an independent Dijkstra oracle over random maps with trees,
            doors and furniture on them, for walkers fast and slow"
    (let [rng      (java.util.Random. 1234567)
          ri       (fn [n] (.nextInt rng (int n)))
          ;; weighted toward passable terrain, with walls/stone as obstacles
          terrains [:grass :grass :grass :dirt :gravel :water :wall :stone]
          things   [entity/make-tree entity/make-tree entity/make-door #(entity/make-built :campfire %)]]
      (dotimes [_ 300]
        (let [w     (+ 4 (ri 7))                            ; 4..10
              h     (+ 4 (ri 7))
              cells (vec (repeatedly (* w h) #(nth terrains (ri (count terrains)))))
              grid  {:width w :height h :tiles cells}
              open  (filterv (fn [[x y]] (passable-at? grid x y)) (for [y (range h) x (range w)] [x y]))]
          (when (seq open)
            (let [pick  #(nth open (ri (count open)))
                  world (apply world-of grid (for [c (set (repeatedly (ri 12) pick))]
                                               ((nth things (ri (count things))) c)))
                  ticks (nth [4.0 6.5217 20.0] (ri 3))
                  start (pick)
                  goal  (pick)
                  oc    (oracle-cost world ticks start goal)
                  path  (pathfinding/find-path world start goal ticks)
                  label (str start "->" goal " on " w "x" h)]
              (if (nil? oc)
                (is (nil? path) (str "unreachable " label " must be nil"))
                (do
                  (is (some? path) (str "reachable " label " must find a path"))
                  (when path
                    (is (> 1e-6 (Math/abs (- (double oc) (path-cost world ticks path))))
                        (str "cost-optimal " label))
                    (is (path-valid? world start goal path)
                        (str "valid path " label))))))))))))

;; ---------------------------------------------------------------------------
;; A thread keeps its arrays from one search to the next, whatever map comes next. Nothing of
;; an earlier search may show in a later one, nor of what another thread is looking for.
;; ---------------------------------------------------------------------------

(defn- rough-world
  "A `w` x `h` map strewn with rock, water, trees and doors, by `seed`."
  [seed w h]
  (let [rng   (java.util.Random. seed)
        any   (fn [xs] (nth xs (.nextInt rng (count xs))))
        grid  {:width w :height h
               :tiles (vec (repeatedly (* w h) #(any [:grass :grass :grass :gravel :water :stone])))}
        cells (for [y (range h) x (range w) :when (passable-at? grid x y)] [x y])]
    (apply world-of grid (keep #(case (int (any [0 0 0 0 1 2]))
                                  0 nil
                                  1 (entity/make-tree %)
                                  2 (entity/make-door %))
                               cells))))

(deftest a-search-is-not-touched-by-those-before-it-nor-by-other-threads
  (let [rng    (java.util.Random. 99)
        worlds (vec (for [[seed w h] [[1 40 40] [2 9 60] [3 70 30] [4 5 5]]] (rough-world seed w h)))
        asked  (vec (for [_ (range 400)
                          :let [{:keys [width height]} (:grid (nth worlds (.nextInt rng 4)))
                                cell #(vector (.nextInt rng (int width)) (.nextInt rng (int height)))
                                w    (first (filter #(= [width height] ((juxt :width :height) (:grid %))) worlds))]]
                      [w (cell) (cell) (nth [4.0 6.5217 20.0] (.nextInt rng 3))]))
        route  (fn [[w from to ticks]] (pathfinding/find-path w from to ticks))
        ;; a thread that has never searched has nothing kept
        alone  (fn [q] (let [found (promise)]
                         (doto (Thread. #(deliver found (route q))) .start .join)
                         @found))
        fresh  (mapv alone asked)]
    (is (< 100 (count (filter #(< 5 (count %)) fresh))) "most of these are real searches")
    (is (= fresh (mapv route asked)) "one after the other, from map to map")
    (is (= fresh (mapv route asked)) "and again")
    (is (every? #(= fresh %)
                (mapv deref (mapv (fn [k] (future (let [turned (into (subvec asked k) (subvec asked 0 k))
                                                        found  (mapv route turned)
                                                        n      (- (count asked) (long k))]
                                                    (into (subvec found n) (subvec found 0 n)))))
                                  (range 0 400 50))))
        "eight threads at once, each beginning somewhere else")))
