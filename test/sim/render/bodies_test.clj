(ns sim.render.bodies-test
  "The bodies that are kept by blocks are those that the rule (sim.render.zsort) finds by looking at
   everything, whatever changed since the last frame."
  (:require
   [clojure.test :refer [deftest is]]
   [sim.entity         :as entity]
   [sim.gloom          :as gloom]
   [sim.pawngen        :as pawngen]
   [sim.render.bodies  :as bodies]
   [sim.render.scenery :as scenery]
   [sim.render.zsort   :as zsort]
   [sim.tile           :as tile]
   [sim.world          :as world]
   [sim.worldgen       :as worldgen])
  (:import
   (sim.render.bodies Body)))

(def ^:private side 60)

(defn- colony []
  (let [w (worldgen/generate (world/initial-world {}) {:seed 5 :width side :height side})
        w (reduce (fn [w i] (entity/add-entity w (first (pawngen/pawn (+ 40 (long i)) [(+ 26 (long i)) 30])))) w (range 8))]
    (reduce entity/add-entity w [(entity/make-built :campfire [30 33]) (entity/make-built :bed [33 33])
                                 (entity/make-flora :berry-bush [28 33]) (entity/make-item :berries [28 33] 10)
                                 (entity/make-built :wall [35 30]) (entity/make-built :door [36 30])])))

(defn- by-the-rule [w bounds wanted?]
  (map :id (remove (gloom/hides? w) (zsort/standing-entities w bounds wanted?))))

(defn- ids [found] (map #(:id (.-e ^Body %)) found))

(defn- change
  "Something happens in `w`."
  [w ^java.util.Random rng]
  (let [any (fn [es] (nth (vec es) (.nextInt rng (count es))))
        cell [(.nextInt rng side) (.nextInt rng side)]]
    (case (.nextInt rng 6)
      0 (entity/remove-entity w (:id (any (entity/trees w))))
      1 (entity/update-entity w (:id (any (entity/trees w))) assoc :growth (.nextDouble rng))
      2 (entity/add-entity w (entity/make-item :wood cell 5))
      3 (entity/add-entity w (entity/make-flora :berry-bush cell))
      4 (update w :grid tile/set-tile (first cell) (second cell) :rough-stone)
      5 (entity/update-entity w (:id (any (entity/pawns w))) assoc :pos cell :move nil))))

(deftest what-is-kept-is-what-the-rule-finds
  (let [rng (java.util.Random. 3)]
    (loop [w (colony) n 0]
      (doseq [bounds [[0 0 59 59] [20 25 40 40]] far? [false true]]
        (when-not (= (by-the-rule w bounds (if far? (complement scenery/still?) any?)) (ids (bodies/in-frame w bounds far?)))
          (is false (str "after " n " changes, " bounds " far? " far?))))
      (when (< n 120) (recur (change w rng) (inc n)))))
  (is (seq (bodies/in-frame (colony) [20 25 40 40] true))))

(deftest nothing-is-looked-at-twice
  (let [w (colony)
        w2 (entity/update-entity w (:id (first (entity/trees w))) assoc :growth 0.123)
        blocks (fn [w] (seq (:blocks (bodies/standing w))))]
    (is (= 1 (count (remove true? (map identical? (blocks w) (blocks w2))))))))

(deftest a-shadow-is-kept-in-cells
  (let [w (colony)
        ^Body b (some #(when (= :tree (:kind (.-e ^Body %))) %) (bodies/in-frame w [0 0 59 59] false))
        t (.-e b)]
    (is (every? #(< (abs (double %)) 1e-6) (map - (zsort/shadow-rect t 32 side) (map #(* 32 %) (.-shadow b)))))))
