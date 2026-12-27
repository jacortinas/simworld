(ns sim.render.traffic-test
  "The overlay of where people walk: how bright a cell is, what the picture holds, and what the
   note of a cell says of it."
  (:require
   [clojure.test              :refer [deftest is testing use-fixtures]]
   [sim.entity                :as entity]
   [sim.job                   :as job]
   [sim.plug                  :as plug]
   [sim.render.layers.traffic :as layer]
   [sim.tile                  :as tile]
   [sim.traffic               :as traffic]
   [sim.ui-state              :as ui]
   [sim.world                 :as world]))

(use-fixtures :each (fn [t] (let [before @ui/ui-state] (try (t) (finally (reset! ui/ui-state before))))))

(defn- on
  "`world` after `n` steps on `cell`, for `job`."
  [world cell n job]
  (traffic/count-steps world (repeat n {:kind :pawn :pos cell :job job})))

(defn- lit
  "How light a color of the picture is, 0 to 765."
  [rgba]
  (reduce + (map #(bit-and 0xff (bit-shift-right (long rgba) (long %))) [24 16 8])))

(deftest it-goes-by-doublings-and-the-busiest-cell-is-the-brightest
  (is (= 0.0 (layer/level 0.0 100.0) (layer/level 0.4 100.0)) "less than a step every other day")
  (is (= 1.0 (layer/level 100.0 100.0)))
  (let [steps (map #(layer/level % 128.0) [1.0 2.0 4.0 8.0 16.0 32.0 64.0 128.0])
        rises (map - (rest steps) steps)]
    (is (every? pos? rises))
    (is (< (- (apply max rises) (apply min rises)) 1e-9) "every doubling is as much brighter"))
  (is (< (layer/level 4.0 4.0) 0.7) "a map on which nobody walks much does not blaze"))

(deftest the-picture-has-a-pixel-for-every-cell
  (let [w     (-> (world/initial-world {:width 20 :height 12})
                  (on [3 4] 40 (job/go-to [9 9]))
                  (on [15 7] 3 (job/go-to [9 9]))
                  (on [8 10] 60 (job/stroll [9 9])))
        at    (fn [view [x y]] (lit (nth (layer/picture w view) (tile/idx 20 x y))))
        dark  (at :people [0 0])]
    (is (= 240 (count (layer/picture w :people))))
    (testing "people: strolls as well"
      (is (< dark (at :people [15 7]) (at :people [3 4]) (at :people [8 10]))))
    (testing "ways: only what leads somewhere"
      (is (= dark (at :ways [8 10])))
      (is (< dark (at :ways [15 7]) (at :ways [3 4]))))))

(deftest it-is-thin-from-close-by
  (is (= [0.5 0.5 0.75 1.0 1.0] (map #(layer/opacity %) [0.3 1.0 2.0 3.0 6.0]))))

(deftest one-button-goes-through-both-views
  (swap! ui/ui-state assoc :traffic-view nil)
  (is (= [:people :ways nil :people] (vec (repeatedly 4 ui/next-traffic-view!)))))

(deftest the-hover-panel-says-how-many-while-the-overlay-is-on
  (let [w    (-> (world/initial-world {:width 20 :height 12})
                 (on [3 4] 40 (job/go-to [9 9]))
                 (on [3 4] 2 (job/stroll [9 9]))
                 (on [5 5] 1 (job/go-to [9 9]))
                 (entity/add-entity (entity/make-building [7 7])))
        says (fn [view cell]
               (swap! ui/ui-state assoc :traffic-view view)
               ((:note (plug/entry :tile-note :traffic)) w cell))]
    (is (nil? (says nil [3 4])))
    (is (= "42 steps a day" (says :people [3 4])))
    (is (= "40 steps a day on errands" (says :ways [3 4])))
    (is (= "1 step a day" (says :people [5 5])))
    (is (= "Hardly anybody walks here" (says :people [0 0])))
    (is (nil? (says :people [7 7])) "of a wall there is nothing to say")))
