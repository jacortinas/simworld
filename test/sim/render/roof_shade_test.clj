(ns sim.render.roof-shade-test
  "What the player sees of a roof: the shade under it, the overlay, and where light goes."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.render.layers.roof :as roof-layer]
   [sim.render.light :as light]
   [sim.render.roof-shade :as shade]
   [sim.roof   :as roof]
   [sim.tile   :as tile]
   [sim.ui-state :as ui]
   [sim.world  :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- roofed [w kind cells] (reduce (fn [w [x y]] (roof/set-roof-in w x y kind)) w cells))
(def ^:private house (for [x (range 5 10) y (range 5 10)] [x y]))
(def ^:private inside (for [x (range 6 9) y (range 6 9)] [x y]))

(defn- with-house
  "A 24x24 meadow with a walled and roofed house on [5 5] to [9 9], its door at [7 9]."
  []
  (roofed (reduce (fn [w c] (entity/add-entity w (entity/make-built (if (= c [7 9]) :door :wall) c)))
                  (world/initial-world {:width 24 :height 24 :seed 1})
                  (remove (set inside) house))
          :thin house))

(defn- darkness
  "The shade at (x, y), in cells: 0.0 or 1.0 on a sample."
  [w x y]
  (let [{:keys [width ^bytes alpha]} (shade/levels w)]
    (/ (bit-and 0xFF (aget alpha (int (+ (* 2 x) (* (long width) 2 y))))) 255.0)))

(deftest it-is-dark-under-a-roof-but-not-on-what-holds-it
  (let [w (with-house)]
    (is (= (set inside) (set (filter (fn [[x y]] (shade/shaded? w x y)) (for [x (range 24) y (range 24)] [x y])))))
    (testing "from the middle of the room to the wall, half way into it, and no further"
      (is (= [1.0 1.0 0.0 0.0] (map #(darkness w % 7.5) [7.5 6.0 5.5 5.0]))))
    (is (= [0.0 0.0 0.0] (map #(darkness w 7.5 %) [9.5 10.0 10.5])) "nothing before the door")
    (is (zero? (darkness (with-house) 23.5 23.5)))))

(deftest a-roof-with-no-wall-to-it-has-a-soft-edge
  (let [w (roofed (world/initial-world {:width 12 :height 12 :seed 1}) :thin [[4 4] [5 4]])]
    (is (= [0.0 1.0 1.0 1.0 1.0 1.0 0.0] (map #(darkness w % 4.5) [3.5 4.0 4.5 5.0 5.5 6.0 6.5])))))

(deftest a-mountain-gives-nothing-away
  (let [rock (set (for [x (range 14 23) y (range 3 12)] [x y]))
        cave #{[18 7] [18 8]}
        w    (-> (world/initial-world {:width 24 :height 24 :seed 1})
                 (update :grid (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :stone)) g (remove cave rock))))
                 (roofed :thick rock))
        dug  (update w :grid (fn [g] (reduce (fn [g x] (tile/set-tile g x 7 :dirt)) g (range 14 18))))
        seen (fn [w f] (set (filter (fn [[x y]] (f w x y)) rock)))]
    (is (empty? (seen w shade/shaded?)))
    (is (not-any? cave (seen w shade/overlay)))
    (is (= (into cave [[14 7] [15 7] [16 7] [17 7]]) (seen dug shade/shaded?)) "the way in, and the cave")
    (is (every? (seen dug shade/overlay) cave))))

(deftest the-overlay-tells-the-roofs-apart
  (let [w (-> (with-house) (roofed :thick [[8 8]]) (assoc :no-roof-cells #{[6 6] [8 8] [20 20]}))]
    (is (= [:thin :going :thick nil nil] (map (fn [[x y]] (shade/overlay w x y)) [[7 7] [6 6] [8 8] [20 20] [12 12]]))
        "an overhead mountain never comes down by order")
    (is (every? shade/overlay-colors [:thin :going :thick]))))

(deftest the-overlay-comes-with-the-roof-tools
  (let [was (ui/mode)]
    (try
      (is (= [false true true false]
             (mapv (fn [m] (ui/set-mode! m) (roof-layer/shown?)) [:select :roof-area :no-roof-area :zone-stockpile])))
      (finally (ui/set-mode! was)))))

(defn- lit
  "{cell dim?} of the light of a fire at `at`."
  [w at]
  (into {} (for [[x y n dim?] (light/runs w {:pos at :radius 10.0}) i (range n)] [[(+ x i) y] dim?])))

(deftest light-stays-in-the-house
  (let [l (lit (with-house) [7 7])]
    (is (= (set house) (set (keys l))) "the room and its walls, corners too")
    (is (every? true? (vals l)) "and shows there by day")))

(deftest light-goes-round-a-house-and-not-into-it
  (let [l (lit (with-house) [12 7])]
    (is (not-any? l inside))
    (is (contains? l [9 7]) "the wall that faces it")
    (is (not-any? true? (vals l)) "and by day it does not show")
    (is (= (count l) (reduce + (map #(nth % 2) (light/runs (with-house) {:pos [12 7] :radius 10.0})))) "no cell twice")))

(deftest light-by-an-opening-goes-out-and-only-shows-inside-by-day
  (let [w (with-house)
        w (entity/remove-entity w (:id (first (filter #(= :door (:def %)) (entity/buildings w)))))
        l (lit w [7 7])]
    (is (contains? l [7 12]))
    (is (false? (l [7 12])))
    (is (true? (l [7 9])) "the doorway still has its roof")))

(deftest light-at-the-edge-of-the-map-stays-on-it
  (is (every? (fn [[x y]] (and (<= 0 x 23) (<= 0 y 23))) (keys (lit (with-house) [0 23])))))
