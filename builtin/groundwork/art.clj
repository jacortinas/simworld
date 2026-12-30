(ns groundwork.art
  "Rock that was worked smooth (groundwork.groundwork): its wall, its floor, and the sign of the order. Functions
   [g i] like those in sim.art.things: 128 units to a tile, y down.

   The stone is the mountain's own, a little lighter for being polished. Its veins leave a cell at the
   height at which they come into the next one, so a wall is one piece of rock."
  (:require
   [sim.art.ink    :as ink :refer [box clipped fill! line! mix oval part!]]
   [sim.art.things :as things]
   [sim.plug       :as plug])
  (:import
   (java.util Random)))

(set! *warn-on-reflection* true)

(def ^:private stone [128 121 118])
(defn- dark  [c t] (mix c ink/shade t))
(defn- light [c t] (mix c ink/glow t))

(defn- wall!
  "The front has a carved band along its foot, for this took somebody days."
  [g i]
  (things/wall! g i stone
                (fn [bottom]
                  (clipped g (box 0 0 128 bottom)
                           (fn []
                             (line! g "M0 38 C30 30 52 50 78 42 C104 34 116 34 128 38" (dark stone 0.15) 3)
                             (line! g "M0 41 C30 33 52 53 78 45 C104 37 116 37 128 41" (light stone 0.18) 2)
                             (line! g "M0 98 C34 106 60 88 92 96 C108 100 118 100 128 98" (dark stone 0.11) 2.4)
                             (line! g "M22 16 L58 10 M72 72 L104 65" (light stone 0.16) 3)))))
  (when (things/open? i :s)
    (fill! g (box 0 88 128 38) (dark stone 0.36))
    (fill! g (box 0 88 128 9) (dark stone 0.24))
    (line! g "M0 98 L128 98" (dark stone 0.58) 3)
    (line! g "M0 101 L128 101" (light stone 0.02) 2)
    (doseq [x [16 48 80 112]]
      (line! g (format "M%d 118 L%d 107 L%d 118" (- (long x) 10) x (+ (long x) 10)) (dark stone 0.60) 3.4))
    (line! g "M0 126 L128 126" ink/ink 6)
    (when (things/open? i :w) (line! g "M2 0 L2 128" ink/ink 6))
    (when (things/open? i :e) (line! g "M126 0 L126 128" ink/ink 6))))

(defn- floor!
  "One slab to a cell, cut from the rock it lies on: a fine groove round it, and a vein or two."
  [g i]
  (let [r       (Random. (+ 9103 (* 104729 (long i))))
        between (fn ^double [a b] (+ (double a) (* (.nextDouble r) (- (double b) (double a)))))
        c       (dark stone (between 0.05 0.10))]
    (fill! g (box 0 0 128 128) c)
    (line! g "M2 126 L2 2 L126 2" (light c 0.13) 3)
    (line! g "M0 128 L128 128 L128 0" (dark c 0.30) 5)
    (dotimes [_ (inc (.nextInt r 2))]
      (let [x (between 12 50) y (between 24 104) dx (between 40 66) dy (between -26 26)]
        (line! g (format "M%.1f %.1f Q%.1f %.1f %.1f %.1f" x y (+ x (* 0.5 dx)) (+ y dy (between -10 10)) (+ x dx) (+ y dy)) (dark c 0.13) 2.6)))
    ;; a worn, brighter place where the light catches it
    (fill! g (oval (between 40 88) (between 36 88) (between 26 40) (between 14 24)) [255 244 236] 0.035)))

(defn- icon!
  "A block of rock, half of it done."
  [g _]
  (part! g "M12 40 L24 22 L44 28 L58 16 L62 112 L20 112 L10 92 L18 70 Z" (dark stone 0.12) {:depth 9})
  (line! g "M26 50 L42 44 L48 58 M24 88 L38 80 L50 92" (dark stone 0.5) 4)
  (part! g (box 62 22 54 90) (light stone 0.22) {:depth 6})
  (line! g "M74 46 L98 34 M78 84 L104 70" (light stone 0.7) 5))

(plug/add-all! :image
  [{:id :wall-smooth  :draw wall!  :grid [4 4] :fills? true}
   {:id :smooth-floor :draw floor! :grid [8 1] :fills? true}
   {:id :icon-smooth  :draw icon!}])
