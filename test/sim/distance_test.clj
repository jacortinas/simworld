(ns sim.distance-test
  "The way to every cell at once is as long as the ways that are found one by one."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.defs        :as defs]
   [sim.distance    :as distance]
   [sim.entity      :as entity]
   [sim.pathfinding :as pathfinding]
   [sim.pathgrid    :as pathgrid]
   [sim.tile        :as tile]
   [sim.world       :as world]))

(def ^:private width 26)

(defn- rough
  "A map of all kinds of ground, with trees, walls and doors here and there, from `seed`."
  [seed]
  (let [r       (java.util.Random. seed)
        pick    (fn [v] (nth v (.nextInt r (count v))))
        terrain (vec (sort (defs/ids :terrain)))
        cells   (for [y (range 18) x (range width)] [x y])
        w       (update (world/initial-world {:width width :height 18}) :grid
                        #(reduce (fn [g [x y]] (tile/set-tile g x y (if (< (.nextDouble r) 0.6) :grass (pick terrain)))) % cells))
        free    (filter (fn [[x y]] (tile/passable? (tile/tile-at (:grid w) x y))) cells)]
    (reduce (fn [w cell]
              (let [d (.nextDouble r)]
                (cond (< d 0.08) (entity/add-entity w (entity/make-tree cell))
                      (< d 0.16) (entity/add-entity w (entity/make-built :wall cell))
                      (< d 0.20) (entity/add-entity w (entity/make-built :door cell))
                      :else      w)))
            w free)))

(defn- length
  "Ticks along the best way from `from` to `to`; infinite if there is none."
  [w from to]
  (if-let [path (pathfinding/find-path w from to)]
    (reduce + 0.0 (map (fn [[a b]] (+ (* (double (:move-ticks (defs/thing :colonist))) (pathfinding/stride a b))
                                      (pathgrid/plan-cost w b)))
                       (partition 2 1 path)))
    Double/POSITIVE_INFINITY))

(defn- same? [a b] (or (= a b) (< (abs (- (double a) (double b))) 1e-6)))

(deftest it-is-as-far-as-the-best-way-from-the-nearest-of-them
  (doseq [seed (range 4)]
    (let [w     (rough seed)
          open  (filterv (fn [[x y]] (pathgrid/passable? (pathgrid/for-world w) x y))
                         (for [y (range 18) x (range width)] [x y]))
          from  (take-nth (quot (count open) 3) open)
          ticks (distance/from w from)]
      (is (< 2 (count from)))
      (is (some #(= Double/POSITIVE_INFINITY %) ticks) "some of it is shut in")
      (doseq [[x y :as to] (take-nth 3 open)]
        (is (same? (reduce min (map #(length w % to) from)) (aget ticks (tile/idx width x y))) [seed to])))))

(deftest from-nowhere-it-is-for-ever
  (let [w (world/initial-world {:width 5 :height 5})]
    (is (every? #(= Double/POSITIVE_INFINITY %) (distance/from w [])))
    (is (every? #(= Double/POSITIVE_INFINITY %) (distance/from w [[9 9]])) "off the map is nowhere")
    (testing "and one's own cell is no way at all"
      (is (= 0.0 (aget (distance/from w [[2 2]]) 12))))))
