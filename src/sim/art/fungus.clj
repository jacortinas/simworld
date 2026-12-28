(ns sim.art.fungus
  "The fungal floor and the sign of the order for it. Functions [g i] like those in
   sim.art.things: 128 units to a tile, y down."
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

(def ^:private ripe [116 206 184])

(defn- icon! [g _]
  (let [slab "M12 74 L36 50 L114 50 L114 88 L90 112 L12 112 Z"]
    (part! g slab bed-rgb {:depth 8})
    (clipped g slab #(do (fill! g (box 0 94 128 30) (mix bed-rgb ink/shade 0.35))
                         (line! g "M24 82 L48 70 L66 84 M48 70 L58 56 M84 84 L102 62" thread 4 0.7))))
  (caves/mushroom! g [40 88 0.9] ripe 50 56 true)
  (caves/mushroom! g [80 86 1.12] ripe 50 56 true))

(plug/add-all! :image
  [{:id :fungal-floor     :draw floor! :grid [8 1] :fills? true}
   {:id :icon-fungal-floor :draw icon!}])
