(ns sim.art.fungus
  "The fungal floor, the mushrooms that are grown on it, and the sign of the order for it. Functions
   [g i] like those in sim.art.things: 128 units to a tile, y down."
  (:require
   [sim.art.caves :as caves]
   [sim.art.ink   :as ink :refer [box clipped fill! line! mix oval part!]]
   [sim.plug      :as plug])
  (:import
   (java.util Random)))

(set! *warn-on-reflection* true)

(def ^:private bed-rgb [84 72 78])
(def ^:private thread  [186 178 176])

(defn- threads!
  "Pale threads that run out from a few places and branch once. Only marks: the color under them is the
   terrain's own."
  [g ^Random r n]
  (let [between (fn ^double [a b] (+ (double a) (* (.nextDouble r) (- (double b) (double a)))))
        to      (fn [x y len deg] (let [a (Math/toRadians (double deg))]
                                    [(+ (double x) (* (double len) (Math/cos a))) (+ (double y) (* (double len) (Math/sin a)))]))
        line    (fn [x y deg len w alpha]
                  (let [[mx my] (to x y (* 0.55 (double len)) (+ (double deg) (between -22 22)))
                        [ex ey] (to x y len deg)]
                    (line! g (format "M%.1f %.1f Q%.1f %.1f %.1f %.1f" (double x) (double y) mx my ex ey) thread w alpha)
                    [mx my]))]
    (dotimes [_ n]
      (let [x (between 34 94) y (between 34 94) turn (between 0 90)]
        (doseq [k (range 4)]
          (let [deg     (+ turn (* 90 (long k)) (between -20 20))
                [mx my] (line x y deg (between 18 30) 3.2 0.30)]
            (line mx my (+ deg 46) (between 9 15) 2.4 0.22)))
        (fill! g (oval x y 5 4) thread 0.34)))))

(defn- floor! [g i]
  (let [r (Random. (+ 5501 (* 104729 (long i))))]
    (dotimes [_ 5]
      (fill! g (oval (+ 18 (.nextInt r 92)) (+ 18 (.nextInt r 92)) (+ 7 (.nextInt r 11)) (+ 4 (.nextInt r 6))) [48 40 48] 0.22))
    (threads! g r (inc (rem (long i) 2)))))

(def ^:private rows
  "[x y size] of each in a cell, the farther ones first: in two rows, as they were set."
  [[[30 72 0.90] [68 66 1.0] [102 74 0.84] [26 112 0.96] [62 116 0.90] [98 112 1.02]]
   [[26 68 1.0] [64 74 0.86] [100 66 0.94] [34 114 0.88] [70 112 1.04] [104 116 0.88]]
   [[32 66 0.86] [66 70 1.02] [98 72 0.92] [24 116 0.94] [60 110 0.86] [96 116 1.0]]
   [[28 74 0.94] [62 66 0.88] [100 70 1.02] [30 110 1.0] [66 116 0.96] [102 112 0.86]]])

(def ^:private ripe [116 206 184])
(def ^:private dull [146 140 122])

(defn- crop!
  "Four individuals across; young, growing and ripe down."
  [g i]
  (let [i (long i) row (quot i 4)]
    (doseq [[x y s] (nth rows (rem i 4))]
      (caves/mushroom! g [x y (* (double s) (double (nth [0.36 0.66 0.92] row)))]
                       (if (= 2 row) ripe dull) 42 44 (= 2 row)))))

(defn- icon! [g _]
  (let [slab "M12 74 L36 50 L114 50 L114 88 L90 112 L12 112 Z"]
    (part! g slab bed-rgb {:depth 8})
    (clipped g slab #(do (fill! g (box 0 94 128 30) (mix bed-rgb ink/shade 0.35))
                         (line! g "M24 82 L48 70 L66 84 M48 70 L58 56 M84 84 L102 62" thread 4 0.7))))
  (caves/mushroom! g [40 88 0.9] ripe 50 56 true)
  (caves/mushroom! g [80 86 1.12] ripe 50 56 true))

(plug/add-all! :image
  [{:id :fungal-floor     :draw floor! :grid [8 1] :fills? true}
   {:id :cellar-cap       :draw crop!  :grid [4 3]}
   {:id :icon-fungal-floor :draw icon!}])
