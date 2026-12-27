(ns sim.render.heat-test
  "The overlay of how warm it is: which cells have what color, and what it keeps to itself."
  (:require
   [clojure.test            :refer [deftest is testing]]
   [sim.field               :as field]
   [sim.render.layers.heat  :as layer]
   [sim.tile                :as tile]
   [sim.ui-state            :as ui]
   [sim.world               :as world]))

(defn- parts "[red green blue alpha]." [color]
  (mapv #(bit-and (bit-shift-right color %) 255) [24 16 8 0]))

(defn- land "20 by 12 cells, `degrees` warm by their column." [degrees]
  (assoc (world/initial-world {:width 20 :height 12})
         :clock 7500
         :heat (field/field 20 12 (int-array (for [_ (range 12) x (range 20)] (int (* 1000 (degrees x))))))))

(deftest blue-is-cold-and-orange-is-warm
  (let [at (fn [degrees] (parts (first (layer/picture (land (constantly degrees))))))]
    (testing "blue the colder, red the hotter, and hardly any color between"
      (is (every? (fn [[r _ b]] (< r b)) (map at [-40 -20 -2 8])))
      (is (every? (fn [[r _ b]] (> r b)) (map at [18 28 45 90])))
      (is (apply > (map (comp peek at) [-19 -2 8 14])))
      (is (apply < (map (comp peek at) [14 20 28 45]))))
    (is (= (at -20) (at -60)) "colder than that it stays as it is")
    (is (= (at 45) (at 400)))))

(deftest what-nobody-knows-looks-like-rock
  (let [w   (update (land (fn [x] (if (= x 5) 30 0))) :grid
                    #(reduce (fn [g [x y]] (tile/set-tile g x y :stone)) %
                             (for [x (range 3 8) y (range 2 7) :when (not= [5 4] [x y])] [x y])))
        pic (layer/picture w)
        at  (fn [x y] (nth pic (tile/idx 20 x y)))]
    (is (zero? (at 4 4)))
    (is (zero? (at 5 4)) "a warm cave in it")
    (is (not (zero? (at 5 9))))))

(deftest the-switch
  (swap! ui/ui-state assoc :heat-view? false)
  (is (= [true false] (vec (repeatedly 2 ui/toggle-heat-view!)))))
