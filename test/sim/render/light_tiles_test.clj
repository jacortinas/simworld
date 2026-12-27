(ns sim.render.light-tiles-test
  "Which lights are looked at for a pixel: all that reach it, the strong ones first."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.light-tiles :as light-tiles]))

(defn- of-tile [{:keys [^bytes heads ^bytes list]} t]
  (let [b     (fn [^bytes a i] (bit-and 255 (aget a (int i))))
        begin (+ (b heads (* 4 t)) (* 256 (b heads (+ 1 (* 4 t)))))]
    (mapv #(b list (+ (* 4 begin) %)) (range (b heads (+ 2 (* 4 t)))))))

(deftest nobody-is-forgotten
  (let [rng    (java.util.Random. 5)
        size   [200 120] scale [0.11 -0.11] from [3.0 17.0]
        lights (vec (repeatedly 90 (fn [] {:at [(* 30 (.nextDouble rng)) (* 20 (.nextDouble rng))]
                                          :shake [0.02 -0.01] :radius (+ 1 (* 6 (.nextDouble rng)))})))]
    (doseq [side [16 32 64]
            :let [{:keys [across down] :as t} (light-tiles/tiles lights size side scale from)]]
      (is (= [(long (Math/ceil (/ 200 side))) (long (Math/ceil (/ 120 side)))] [across down]))
      (testing "whatever reaches a pixel is in the list of its tile, once"
        (doseq [px (range 0 200 7) py (range 0 120 7)
                :let [in (of-tile t (+ (quot px side) (* across (quot py side))))
                      x  (+ 3.0 (* 0.11 (+ px 0.5))) y (+ 17.0 (* -0.11 (+ py 0.5)))]]
          (when-not (apply distinct? -1 in) (is false "twice"))
          (doseq [[i {[lx ly] :at [dx dy] :shake :keys [radius]}] (map-indexed vector lights)
                  :when (< (Math/hypot (- x lx dx) (- y ly dy)) radius)]
            (when-not (some #{i} in) (is false (str "light " i " at pixel " [px py])))))))))

(deftest the-strong-come-first
  (let [l (fn [x] {:at [x 0.5] :shake [0 0] :radius 10})
        t (light-tiles/tiles [(l 8.0) (l 0.6) (l 7.5) (l 0.1)] [16 16] 16 [(/ 1.0 16) (/ 1.0 16)] [0 0])]
    (is (= [1 3 0 2] (of-tile t 0)))
    (is (= 1 (:used t)))))

(deftest dark-costs-nothing
  (let [t (light-tiles/tiles [] [64 64] 16 [1 1] [0 0])]
    (is (= [0 16] [(:used t) (* (:across t) (:down t))]))
    (is (every? empty? (map #(of-tile t %) (range 16))))))
