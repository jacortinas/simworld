(ns sim.render.zsort-test
  "The depth-sort core: who is a standing body, in what order they draw, and where
   their blob shadow lands. Pure render math, headless (no GL, no window)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity   :as entity]
   [sim.world    :as world]
   [sim.render.zsort :as zsort]))

(def ^:private ts 32)
(def ^:private gh 10)          ; grid height used across the ordering tests

(defn- w0
  "A 12x10 empty world to add entities into."
  []
  (world/initial-world {:width 12 :height gh :seed 1}))

(defn- add-all
  "Add every entity, returning [world ids] with ids in insertion order."
  [w entities]
  (reduce (fn [[w ids] e]
            (let [w' (entity/add-entity w e)]
              [w' (conj ids (dec (long (:next-entity-id w'))))]))
          [w []]
          entities))

(defn- order
  "Ids of the sorted standing entities of `w` over the whole grid."
  [w]
  (mapv :id (zsort/standing-entities w [0 0 11 (dec gh)] ts gh)))

;; ---------------------------------------------------------------------------
;; Membership
;; ---------------------------------------------------------------------------

(deftest standing-membership
  (testing "bodies with a silhouette are in the sort"
    (is (zsort/standing? (entity/make-pawn "A" [1 1])))
    (is (zsort/standing? (entity/make-tree [1 1])))
    (is (zsort/standing? (entity/make-building [1 1]))))
  (testing "a blueprint is a DESIGNATION, not an object: it stays a layer above"
    (is (not (zsort/standing? (entity/make-blueprint :wall [1 1])))))
  (testing "a ground item lies on the floor and stays a flat layer below"
    (is (not (zsort/standing? (entity/make-item :wood [1 1])))))
  (testing "content can opt an item in with :standing? true, no code change"
    (is (zsort/standing? (assoc (entity/make-item :wood [1 1]) :standing? true))))
  (testing "a carried item (:pos nil) has no position to sort by"
    (is (not (zsort/standing? (assoc (entity/make-item :wood [1 1]) :pos nil))))
    (is (not (zsort/standing? (assoc (entity/make-pawn "A" [1 1]) :pos nil))))))

;; ---------------------------------------------------------------------------
;; The key
;; ---------------------------------------------------------------------------

(deftest sort-key-is-far-to-near
  (testing "a smaller grid y is further UP the screen, hence further away, hence
            drawn FIRST (a smaller key)"
    (let [far  (assoc (entity/make-pawn "far"  [3 5]) :id 1)
          near (assoc (entity/make-pawn "near" [3 6]) :id 2)]
      (is (< (compare (zsort/sort-key far ts gh) (zsort/sort-key near ts gh)) 0))))
  (testing "same row: the id ASCENDING tie-break (the z-fighting guard)"
    (let [a (assoc (entity/make-pawn "a" [1 5]) :id 7)
          b (assoc (entity/make-pawn "b" [9 5]) :id 3)]
      (is (< (compare (zsort/sort-key b ts gh) (zsort/sort-key a ts gh)) 0))))
  (testing "a glider sorts BETWEEN its from- and to-rows, so it re-sorts smoothly
            mid-step instead of popping at the cell boundary"
    (let [settled-from (assoc (entity/make-pawn "f" [3 5]) :id 1)
          settled-to   (assoc (entity/make-pawn "t" [3 6]) :id 1)
          mid          (assoc (entity/make-pawn "m" [3 6]) :id 1
                              :move {:from [3 5] :to [3 6] :elapsed 5 :cost 10})
          k            #(first (zsort/sort-key % ts gh))]
      (is (< (k settled-from) (k mid) (k settled-to))))))

;; ---------------------------------------------------------------------------
;; Ordering + determinism
;; ---------------------------------------------------------------------------

(deftest ordering-is-depth-then-id
  (let [[w [tree-id wall-id pawn-id]]
        (add-all (w0) [(entity/make-tree [4 2])          ; furthest (smallest y)
                       (entity/make-building [4 4])
                       (entity/make-pawn "P" [4 7])])]   ; nearest
    (is (= [tree-id wall-id pawn-id] (order w))
        "far to near, across kinds"))
  (testing "two entities on the SAME row come back id-ascending"
    (let [[w ids] (add-all (w0) [(entity/make-pawn "a" [1 5])
                                 (entity/make-building [8 5])
                                 (entity/make-pawn "b" [4 5])])]
      (is (= (vec (sort ids)) (order w)))))
  (testing "whoever is on a bed draws over it, whichever of them is older"
    (let [[w [pawn-id bed-id]] (add-all (w0) [(entity/make-pawn "P" [4 5])
                                              (entity/make-built :bed [4 5])])]
      (is (= [bed-id pawn-id] (order w)))))
  (testing "and what lies in a bush shows on top of it"
    (let [[w [berries bush _]] (add-all (w0) [(entity/make-item :berries [4 5] 10)
                                              (entity/make-flora :berry-bush [4 5])
                                              (entity/make-item :berries [6 5] 10)])]
      (is (= [bush berries] (order w)))))
  (testing "ground items and blueprints never enter the pass"
    (let [[w [pawn-id _ _]] (add-all (w0) [(entity/make-pawn "P" [4 4])
                                           (entity/make-item :wood [5 4])
                                           (entity/make-blueprint :wall [6 4])])]
      (is (= [pawn-id] (order w)))))
  (testing "the same entities in a SHUFFLED input produce an identical order"
    (let [es (for [i (range 20)] (assoc (entity/make-pawn (str i) [(mod i 5) (quot i 5)]) :id i))
          k  #(zsort/sort-key % ts gh)]
      (is (= (mapv :id (sort-by k es))
             (mapv :id (sort-by k (shuffle es)))
             (mapv :id (sort-by k (reverse es))))))))

(deftest culling-keeps-a-margin-for-tall-sprites
  (let [[w [inside above-margin just-outside]]
        (add-all (w0) [(entity/make-pawn "in"   [5 5])
                       (entity/make-tree [5 1])       ; 2 cells past bounds y0=3
                       (entity/make-tree [5 11])])]   ; far below bounds
    (let [ids (mapv :id (zsort/standing-entities w [3 3 8 7] ts gh))]
      (is (some #{inside} ids))
      (is (some #{above-margin} ids)
          "within the 3-cell margin: kept, because an oversized sprite anchored
           just off-screen still paints into the viewport")
      (is (not (some #{just-outside} ids)) "beyond the margin: dropped"))))

(deftest expand-bounds-is-unclamped
  (is (= [-3 -3 8 8] (zsort/expand-bounds [0 0 5 5] 3)))
  (is (= [0 0 5 5] (zsort/expand-bounds [0 0 5 5] 0))))

;; ---------------------------------------------------------------------------
;; Blob shadows (B3)
;; ---------------------------------------------------------------------------

(deftest shadow-rect-sits-at-the-body-s-feet
  (let [p           (entity/make-pawn "P" [3 5])
        [x y w h]   (zsort/shadow-rect p ts gh)
        cell-x      (* 3.0 ts)
        cell-y      (* (- gh 5 1) (double ts))]
    (testing "wider than tall: a puddle, not a ball"
      (is (> w h)))
    (testing "horizontally centered on the cell"
      (is (< (Math/abs (- (+ x (/ w 2.0)) (+ cell-x (/ (double ts) 2.0)))) 1.0e-9)))
    (testing "its middle is where the feet are drawn, not up behind the legs"
      (is (<= cell-y (+ y (/ h 2.0)) (+ cell-y (* 0.1 ts))))))
  (testing "whoever lies down does so across the middle of the cell, and it is under them"
    (let [p     (entity/make-pawn "P" [3 5])
          up    (fn [p] (second (zsort/shadow-rect p ts gh)))]
      (is (< (up p) (up (assoc p :job {:type :sleep :phase :asleep}))))))
  (testing "a sapling has a small one, in the same place"
    (let [mid   (fn [[x y w h]] [(+ x (/ w 2.0)) (+ y (/ h 2.0))])
          rect  #(zsort/shadow-rect (assoc (entity/make-tree [3 5]) :growth %) ts gh)
          young (rect 0.0) grown (rect 1.0)]
      (is (< (nth young 2) (* 0.5 (nth grown 2))))
      (is (every? #(< (Math/abs (double %)) (* 0.05 ts)) (map - (mid young) (mid grown))))))
  (testing "a 2-wide graphic casts a proportionally wider shadow; a tall
            one does NOT, since height grows away from the ground"
    (let [base (entity/make-pawn "P" [3 5])
          w-of (fn [g] (nth (zsort/shadow-rect (assoc base :graphic g) ts gh) 2))]
      ;; :sunflower is 0.8 wide x 1.6 tall, a plain item 1x1
      (is (< (Math/abs (- (* 0.8 (double (w-of :rock))) (double (w-of :sunflower)))) 1.0e-9))))
  (testing "the rect follows a glider: mid-segment its x is strictly between the
            from- and to-cells"
    (let [at    (fn [pos] (first (zsort/shadow-rect (entity/make-pawn "P" pos) ts gh)))
          mid   (first (zsort/shadow-rect
                        (assoc (entity/make-pawn "P" [4 5])
                               :move {:from [3 5] :to [4 5] :elapsed 5 :cost 10})
                        ts gh))]
      (is (< (at [3 5]) mid (at [4 5]))))))
