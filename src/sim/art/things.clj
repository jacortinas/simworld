(ns sim.art.things
  "Every world object and icon, as drawing functions over sim.art.ink. Each takes
   [g i]: a Graphics2D whose origin is the cell's top-left, and the cell's index.
   What an index MEANS is the graphic def's :pick (sim.render.graphic/cell-index):
   a seed for trees and ground, a neighbour mask for walls, a stack-size
   step for items, a moment for fire.

   Units are 128 per tile, y down. All randomness is seeded by the index."
  (:require
   [sim.art.ink :as ink :refer [box clipped fill! line! minus mix oval part! plus poly round
                                turned]])
  (:import
   (java.util Random)))

(set! *warn-on-reflection* true)

(defn- rnd ^Random [salt i] (Random. (+ (* 7919 (long salt)) (* 104729 (inc (long i))))))
(defn- between ^double [^Random r a b] (+ (double a) (* (.nextDouble r) (- (double b) (double a)))))
(defn- pt [cx cy radius deg]
  (let [a (Math/toRadians (double deg))]
    [(+ (double cx) (* (double radius) (Math/cos a))) (+ (double cy) (* (double radius) (Math/sin a)))]))
(defn- p "format, for path strings" [s & xs] (apply format s (map double xs)))
(defn- dark  [c t] (mix c ink/shade t))
(defn- light [c t] (mix c ink/glow t))

(def stone-grey [128 124 126])
(def timber     [150 106 66])
(def bark       [104 78 58])
(def steel      [138 150 164])

;; --- joined solids ----------------------------------------------------------

(def links
  "Neighbour -> bit of a joined cell's index. North is up the screen."
  {:n 1 :s 2 :e 4 :w 8})
(defn open? "Does nothing join the cell of index `i` on that side?" [i side] (zero? (bit-and (long i) (long (links side)))))

(defn wall!
  "A wall cell: a flat top, a darker front face where nothing stands to the south,
   and ink only along sides that do not join."
  [g i rgb courses!]
  (let [front (when (open? i :s) (box 0 84 128 44))]
    (fill! g (box 0 0 128 128) (light rgb 0.10))
    (courses! (if front 84 128))
    (when front
      (fill! g front (dark rgb 0.36))
      (clipped g front #(doseq [x [20 64 108]] (line! g (p "M%.0f 88 L%.0f 126" x x) (dark rgb 0.50) 3)))
      (line! g "M0 84 L128 84" (dark rgb 0.62) 4)
      (line! g "M0 88 L128 88" (dark rgb 0.24) 2.4))
    (when (open? i :n) (line! g "M0 8 L128 8" (light rgb 0.5) 4))
    (when (open? i :w) (line! g (if front "M8 8 L8 82" "M8 0 L8 128") (light rgb 0.36) 3))
    (when (open? i :e) (line! g (if front "M120 8 L120 82" "M120 0 L120 128") (dark rgb 0.26) 4))
    (doseq [[side d] {:n "M0 2 L128 2" :s "M0 126 L128 126" :w "M2 0 L2 128" :e "M126 0 L126 128"}]
      (when (open? i side) (line! g d ink/ink 6)))))

(defn stone-wall! [g i]
  (wall! g i stone-grey
         (fn [bottom]
           (clipped g (box 0 0 128 bottom)
                    (fn []
                      ;; three courses of four joints, meeting themselves at the cell edge
                      (doseq [[row xs] [[0 [44 108]] [1 [12 76]] [2 [44 108]]]
                              :let [y (* 42.67 (double row))]]
                        (line! g (p "M0 %.1f L128 %.1f" (+ y 42.67) (+ y 42.67)) (dark stone-grey 0.40) 3)
                        (line! g (p "M0 %.1f L128 %.1f" (+ y 3) (+ y 3)) (light stone-grey 0.30) 2)
                        (doseq [x xs] (line! g (p "M%.1f %.1f L%.1f %.1f" x y x (+ y 42.67)) (dark stone-grey 0.40) 3)))
                      (let [r (rnd 11 i)]
                        (dotimes [_ 9] (fill! g (oval (between r 8 120) (between r 8 120) (between r 2 5) (between r 1.4 2.6))
                                              (dark stone-grey 0.22)))))))))

(def ^:private weathered [138 132 120])
(def ^:private moss      [104 126 72])

(defn old-wall!
  "What time has left of a wall: big uneven blocks, cracks, and moss along the top." [g i]
  (let [r      (rnd 15 i)
        bottom (if (open? i :s) 84 128)]
    (wall! g i weathered
           (fn [_]
             (clipped g (box 0 0 128 bottom)
                      (fn []
                        (doseq [[y xs] [[0 [58]] [64 [30 96]]]]
                          (line! g (p "M0 %.1f L128 %.1f" (+ (long y) 64) (+ (long y) 64)) (dark weathered 0.44) 4)
                          (line! g (p "M0 %.1f L128 %.1f" (+ (long y) 4) (+ (long y) 4)) (light weathered 0.26) 2.4)
                          (doseq [x xs] (line! g (p "M%.1f %.1f L%.1f %.1f" x y x (+ (long y) 64)) (dark weathered 0.44) 4)))
                        (let [x (between r 30 90)]
                          (line! g (p "M%.1f 6 L%.1f 26 L%.1f 40 L%.1f 62" x (+ x 9) (- x 2) (+ x 7)) (dark weathered 0.56) 3))
                        (dotimes [_ 7] (fill! g (oval (between r 8 120) (between r 8 120) (between r 3 7) (between r 2 4))
                                              (dark weathered 0.2)))))))
    (clipped g (box 4 4 120 (- (long bottom) 4))
             #(dotimes [_ 4]
                (let [x (between r 8 120) y (between r 4 (- (long bottom) 14))]
                  (fill! g (oval x y (between r 9 17) (between r 5 9)) (dark moss 0.12))
                  (fill! g (oval (- x 2) (- y 2) (between r 6 11) (between r 3 6)) (light moss 0.12)))))))

(def ^:private plating  [104 118 130])
(def ^:private glow-ice [138 226 236])

(defn vault-wall!
  "Plates bolted together by people who meant it. The front has one light strip, still on."
  [g i]
  (wall! g i plating
         (fn [bottom]
           (clipped g (box 0 0 128 bottom)
                    (fn []
                      (line! g "M64 0 L64 128 M0 64 L128 64" (dark plating 0.5) 5)
                      (line! g "M68 0 L68 128 M0 68 L128 68" (light plating 0.3) 2.4)
                      (doseq [x [16 48 80 112] y [16 48 80 112]]
                        (fill! g (oval x y 4.4 4.4) (dark plating 0.42))
                        (fill! g (oval (- (long x) 1) (- (long y) 1) 2.4 2.4) (light plating 0.4)))))))
  (when (open? i :s)
    (fill! g (box 0 102 128 9) (dark plating 0.66))
    (fill! g (box 0 104 128 4.4) glow-ice)))

(defn- upright-planks! [g i]
  (doseq [[k x] (map-indexed vector [0 32 64 96])]
    (fill! g (box x 0 32 128) (if (odd? (long k)) (dark timber 0.07) (light timber 0.05)))
    (line! g (p "M%.0f 0 L%.0f 128" (+ (long x) 32) (+ (long x) 32)) (dark timber 0.5) 3.4)
    (let [r (rnd 14 (+ (* 16 (long k)) (long i)))]
      (dotimes [_ 2]
        (let [y (between r 6 80) xx (+ (long x) (between r 10 25))]
          (line! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" xx y (- xx 3) (+ y 18) xx (+ y 38)) (dark timber 0.24) 2))))))

(defn wood-wall! "Planks run along the wall." [g i]
  (wall! g i timber
         (fn [bottom]
           (clipped g (box 0 0 128 bottom)
                    (if (#{1 2 3} i) #(upright-planks! g i) (fn []
                      (doseq [[k y] (map-indexed vector [0 32 64 96])]
                        (fill! g (box 0 y 128 32) (if (odd? (long k)) (dark timber 0.07) (light timber 0.05)))
                        (line! g (p "M0 %.0f L128 %.0f" (+ (long y) 32) (+ (long y) 32)) (dark timber 0.5) 3.4)
                        (line! g (p "M0 %.0f L128 %.0f" (+ (long y) 3) (+ (long y) 3)) (light timber 0.3) 2)
                        (let [r (rnd 12 (+ (* 16 (long k)) (long i)))]
                          (dotimes [_ 2]
                            (let [x (between r 6 80) yy (+ (long y) (between r 10 25))]
                              (line! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" x yy (+ x 18) (- yy 3) (+ x 38) yy) (dark timber 0.24) 2)))))
                      (doseq [y [16 48 80 112] x [8 120]] (fill! g (oval x y 2.6 2.6) (dark timber 0.55)))))))))

;; --- ground: sparse marks over the terrain's own color ----------------------

(defn grass! [g i]
  (let [r (rnd 21 i)]
    (dotimes [_ 5]
      (let [x (between r 14 112) y (between r 20 118) c (if (.nextBoolean r) [58 92 46] [138 166 92])]
        (dotimes [k 3]
          (let [dx (* 5 (dec k))]
            (line! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" (+ x dx) y (+ x dx) (- y 6) (+ x (* 1.9 dx)) (- y (between r 8 14)))
                   c 2.6 0.42)))))))
(defn dirt! [g i]
  (let [r (rnd 22 i)]
    (dotimes [_ 4] (fill! g (oval (between r 18 110) (between r 18 110) (between r 7 16) (between r 3 7)) [88 66 44] 0.20))
    (dotimes [_ 9] (fill! g (oval (between r 8 120) (between r 8 120) (between r 1.6 3.6) (between r 1.2 2.6))
                          (if (.nextBoolean r) [74 56 40] [178 150 112]) 0.55))))
(defn gravel! [g i]
  (let [r (rnd 23 i)]
    (dotimes [_ 15]
      (let [x (between r 10 118) y (between r 10 118) s (between r 4 9) c (mix [118 114 112] [172 168 162] (.nextDouble r))
            a (poly (for [k (range 6)] (pt x y (* s (between r 0.75 1.1)) (* 60 (long k)))))]
        (fill! g (ink/moved a 1.6 2.4) [58 54 56] 0.5)
        (fill! g a c)
        (fill! g (minus a (ink/moved a 2 2)) (light c 0.35))))))
(defn old-floor! "Paving that has been walked on, and then not, for a very long time." [g i]
  (let [c [120 117 114] r (rnd 16 i)]
    (fill! g (box 0 0 128 128) c)
    (doseq [[x y] [[0 0] [64 0] [0 64] [64 64]]]
      (fill! g (box x y 64 64) (dark c (between r 0.0 0.07)))
      (line! g (box x y 64 64) (dark c 0.3) 3))
    (when (< (.nextDouble r) 0.6)
      (let [x (between r 16 90) y (between r 12 60)]
        (line! g (p "M%.1f %.1f L%.1f %.1f L%.1f %.1f" x y (+ x 12) (+ y 16) (+ x 8) (+ y 34)) (dark c 0.36) 2.6)))
    (dotimes [_ 2]
      (fill! g (oval (between r 6 122) (nth [2 64 126] (.nextInt r 3)) (between r 5 10) 3.4) (mix c moss 0.55)))))

;; Edge masks: white, tinted when drawn. One terrain creeping over the next. Every edge starts and ends at the same depth, so neighbouring cells meet.
(def ^:private ^:const creep 40.0)

(defn- wobble "Noise over t 0..1 that is 0 at both ends." [^Random r]
  (let [as (vec (for [k [2 3 5 8]] [k (between r -1 1)]))]
    (fn [t] (reduce + (map (fn [[k a]] (* (double a) (/ 22.0 (double k)) (Math/sin (* (double k) Math/PI (double t))))) as)))))

(defn- mask! [g alpha-at]
  (doseq [y (range 0 128 2) x (range 0 128 2)]
    (let [a (max 0.0 (min 1.0 (+ 0.5 (/ (double (alpha-at (inc (long x)) (inc (long y)))) 15.0))))]
      (when (pos? a) (fill! g (box x y 2 2) [255 255 255] (* a a (- 3.0 (* 2.0 a))))))))

(defn edge!
  "Rows n s w e, four variants each: the side the other terrain is on."
  [g i]
  (let [side (quot (long i) 4) f (wobble (rnd 71 i))]
    (mask! g (fn [x y]
               (let [[along away] (case side 0 [x y] 1 [x (- 128 (long y))] 2 [y x] 3 [y (- 128 (long x))])]
                 (- (+ creep (double (f (/ (double along) 128.0)))) (double away)))))))

(defn corner!
  "Rows nw ne sw se: the other terrain touches only at that corner."
  [g i]
  (let [c (quot (long i) 4) f (wobble (rnd 72 i))]
    (mask! g (fn [x y]
               (let [dx (double (if (even? c) x (- 128 (long x)))) dy (double (if (< c 2) y (- 128 (long y))))]
                 (- (+ creep (double (f (/ (Math/atan2 dy dx) (/ Math/PI 2))))) (Math/sqrt (+ (* dx dx) (* dy dy)))))))))


(defn fillet!
  "Rows nw ne sw se: the other terrain is on BOTH sides of that corner, and cuts it
   off on a curve. This is what turns a staircase of cells into a slope."
  [g i]
  (let [c (quot (long i) 4) f (wobble (rnd 73 i))]
    (mask! g (fn [x y]
               ;; distance from the far corner, past which the other terrain lies
               (let [dx (double (if (even? c) (- 128 (long x)) x)) dy (double (if (< c 2) (- 128 (long y)) y))]
                 (- (Math/sqrt (+ (* dx dx) (* dy dy)))
                    (- 128.0 creep (double (f (/ (Math/atan2 dy dx) (/ Math/PI 2)))))))))))

;; --- plants -----------------------------------------------------------------

(defn- trunk! [g rgb lean]
  (part! g (p "M80 280 C90 262 88 230 %.1f 176 L%.1f 176 C104 230 102 262 114 280 C106 284 100 279 97 283 C92 279 86 285 80 280 Z"
              (+ 86 (double lean)) (+ 106 (double lean))) rgb {:depth 9})
  (line! g "M95 214 C93 234 94 252 92 268 M101 232 C100 246 101 256 102 268" (dark rgb 0.42) 2.6))

(defn- canopy! [g ^Random r rgb lobes spread]
  (let [cx 96 cy 116
        cs (cons (oval cx cy 52 48)
                 (for [k (range lobes)]
                   (let [[x y] (pt cx cy (* (double spread) (between r 0.85 1.1)) (+ (* (/ 360.0 (double lobes)) (long k)) (between r -12 12)))
                         s (between r 25 35)]
                     (oval x (- (double cy) (* 0.94 (- (double cy) (double y)))) s (* 0.94 s)))))
        a  (apply plus cs)]
    (part! g a rgb {:line 5 :depth 13 :dark 0.34})
    (clipped g a
             (fn []
               ;; leaf masses: lit clumps up-left, dark pockets down-right
               (dotimes [_ 9]
                 (let [x (between r 48 144) y (between r 66 166) s (between r 12 21)
                       lit? (< (+ x y) (+ 200 (between r -22 22)))
                       a  (oval x y s (* 0.8 s))]
                   (fill! g (minus a (ink/moved a (if lit? 5 -5) (if lit? 6 -6))) (if lit? (light rgb 0.30) (dark rgb 0.42)) 0.85)))
               (dotimes [_ 12]
                 (let [x (between r 48 140) y (between r 66 164)]
                   (line! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" (- x 6) y x (- y 7) (+ x 6) y) (dark rgb 0.36) 2.4 0.7)))))))

(defn- pine! [g ^Random r]
  (let [c [70 98 72]]
    (part! g "M86 282 L89 232 L103 232 L106 282 Z" bark)
    (doseq [[y w h] [[250 64 74] [204 54 70] [158 43 64] [112 30 60]]]
      (let [y (double y) w (+ (double w) (between r -4 4)) h (double h)
            a (p "M96 %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f 96 %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f 96 %.1f Z"
                 (- y h) (+ 104 (* 0.2 w)) (- y (* 0.6 h)) (+ 96 (* 0.6 w)) (- y (* 0.3 h)) (+ 96 w) (- y 4)
                 (+ 96 (* 0.8 w)) (+ y 8) (+ 96 (* 0.5 w)) (- y 1) (+ 96 (* 0.25 w)) (+ y 11) (+ y 1)
                 (- 96 (* 0.25 w)) (+ y 11) (- 96 (* 0.5 w)) (- y 1) (- 96 (* 0.8 w)) (+ y 8) (- 96 w) (- y 4)
                 (- 96 (* 0.6 w)) (- y (* 0.3 h)) (- 88 (* 0.2 w)) (- y (* 0.6 h)) (- y h))]
        (part! g a c {:line 5 :depth 10 :dark 0.36})
        (clipped g a #(doseq [d [-0.55 -0.2 0.2 0.55]]
                        (line! g (p "M%.1f %.1f L%.1f %.1f" (+ 96 (* d w)) (- y 4) (+ 96 (* 0.55 d w)) (- y (* 0.4 h))) (dark c 0.4) 2.6 0.7)))))))

(defn tree!
  "192 x 288 units, eight individuals: four oaks from wide to tall, two birches, two
   pines."
  [^java.awt.Graphics2D g i]
  (let [r (rnd 31 i) i (long i)
        [sx sy] (nth [[1.1 0.80] [0.80 1.04] [1.02 0.98] [0.92 0.86] [0.76 1.04] [0.66 0.84] [1.0 1.0] [0.76 0.84]] i)]
    (.translate g 96.0 282.0) (.scale g (double sx) (double sy)) (.translate g -96.0 -282.0)
    (cond
      (< i 4) (do (trunk! g bark (between r -5 5))
                  (canopy! g r (mix [92 124 64] [116 134 60] (.nextDouble r)) (+ 7 (rem i 2)) 46))
      (< i 6) (do (trunk! g [198 192 178] (between r -5 5))
                  (doseq [y [206 226 246 262]] (line! g (p "M91 %.0f L%.1f %.0f" y (between r 96 100) (+ (long y) 2)) [72 66 66] 4))
                  (canopy! g r [146 156 78] 8 40))
      :else   (pine! g r))))

(defn- leaf! [g x y w deg rgb]
  (let [a (turned (p "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                     x y (+ x (* 0.25 w)) (- y (* 0.42 w)) (+ x (* 0.75 w)) (- y (* 0.38 w)) (+ x w) y
                     (+ x (* 0.75 w)) (+ y (* 0.26 w)) (+ x (* 0.25 w)) (+ y (* 0.26 w)) x y) x y deg)]
    (part! g a rgb {:depth 5 :line 4})))

(defn sunflower! "128 x 256 units, four individuals." [g i]
  (let [r (rnd 32 i) stem [98 128 66] lean (between r -7 7) hx (+ 64 lean) hy (between r 62 72)
        petal [224 172 62]]
    (let [d (p "M64 246 C62 200 %.1f 150 %.1f %.1f" (- 64 lean) hx hy)]
      (line! g d ink/ink 15) (line! g d stem 9) (line! g d (light stem 0.3) 2.5))
    (leaf! g 63 206 46 (between r -34 -20) stem)
    (leaf! g 63 178 44 (between r 196 212) stem)
    (leaf! g 62 150 34 (between r -38 -24) stem)
    (doseq [[n len c off] [[14 44 (dark petal 0.22) 12] [14 39 petal 0]]]
      (let [ps (for [k (range n)]
                 (let [deg (+ (double off) (* (/ 360.0 (double n)) (long k)))]
                   (turned (oval (+ hx (* 0.6 (double len))) hy (* 0.42 (double len)) 7.4) hx hy deg)))
            a  (apply plus ps)]
        (part! g a c {:depth 4 :line 4})
        (doseq [q ps] (line! g q (dark c 0.45) 1.6 0.6))))
    (part! g (oval hx hy 21 20) [98 68 44] {:depth 6 :line 4})
    (dotimes [k 26]
      (let [[x y] (pt hx hy (* 3.5 (Math/sqrt k)) (* 137.5 k))] (fill! g (oval x y 1.5 1.5) [58 40 32])))))

(def ^:private berry [206 50 84])

(defn- berry! "One berry, big enough to see from afar." [g x y r]
  (part! g (oval x y r r) berry {:line 3 :depth (* 0.4 (double r)) :light 0.1})
  (fill! g (oval (- (double x) (* 0.32 (double r))) (- (double y) (* 0.34 (double r))) (* 0.3 (double r)) (* 0.3 (double r)))
         [255 226 222] 0.9))

(defn berry-bush!
  "160 x 144 units. Four individuals across, by stage down: young, grown, with ripe berries."
  [^java.awt.Graphics2D g i]
  (let [i (long i) row (quot i 4) k (rem i 4)
        r    (rnd 33 k)
        leaf (nth [[70 106 66] [78 112 62] [64 100 70] [74 104 58]] k)
        old  (.getTransform g)]
    (if (zero? row)
      (doseq [[x y w deg] [[80 134 44 -90] [78 132 46 -142] [82 132 46 -38] [80 134 40 -114] [80 134 40 -66]]]
        (leaf! g x y (+ (double w) (between r -5 5)) (+ (double deg) (between r -8 8)) (light leaf 0.14)))
      (do
        (line! g "M80 136 L66 112 M80 136 L94 112 M80 136 L80 108" ink/ink 11)
        (line! g "M80 136 L66 112 M80 136 L94 112 M80 136 L80 108" bark 5)
        (.translate g 80.0 74.0) (.scale g (double (nth [0.80 0.84 0.76 0.82] k)) (double (nth [0.66 0.60 0.70 0.62] k)))
        (.translate g -96.0 -116.0)
        (canopy! g r leaf (+ 7 (rem k 2)) 46)
        (.setTransform g old)
        (when (= 2 row)
          (doseq [[x y] (nth [[[48 74] [82 52] [112 78] [74 96]]
                              [[42 82] [66 54] [102 58] [118 86] [80 90]]
                              [[52 60] [90 46] [110 72] [60 94] [92 94]]
                              [[44 70] [78 60] [112 60] [98 92] [62 94]]] k)]
            (let [x (+ (long x) (between r -3 3)) y (+ (long y) (between r -3 3))]
              (berry! g (- x 6.5) y 7) (berry! g (+ x 6.5) (- y 2) 7) (berry! g x (+ y 8) 7))))))))

;; --- crops: 4 individuals across, by stage down: young, growing, ripe --------

(defn- blade! "A long leaf from (x, y) to its tip, bowed toward (cx, cy), `w` wide."
  [g [x y] [cx cy] [tx ty] w rgb]
  (let [dx (- (double tx) (double x)) dy (- (double ty) (double y)) k (/ (double w) (Math/hypot dx dy))
        nx (* k (- dy)) ny (* k dx) cx (double cx) cy (double cy)]
    (part! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Z"
                x y (+ cx nx) (+ cy ny) tx ty (- cx nx) (- cy ny) x y) rgb {:depth 4 :line 3.6})))

(defn- broad-leaf! "A round leaf from (x, y), `w` long, with its rib." [g x y w deg rgb]
  (let [x (double x) y (double y) w (double w) [tx ty] (pt x y (* 0.72 w) deg)]
    (part! g (turned (p "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                        x y (+ x (* 0.12 w)) (- y (* 0.52 w)) (+ x (* 0.74 w)) (- y (* 0.44 w)) (+ x w) y
                        (+ x (* 0.74 w)) (+ y (* 0.44 w)) (+ x (* 0.12 w)) (+ y (* 0.52 w)) x y) x y deg)
           rgb {:depth 5 :line 3.6})
    (line! g (p "M%.1f %.1f L%.1f %.1f" x y tx ty) (dark rgb 0.36) 2.2)))

(defn- tilled! "The turned earth a crop stands in, freshest around a young one." [g row y rx]
  (let [rx (double rx) y (double y) a (if (zero? (long row)) 0.9 0.6)]
    (fill! g (oval 64 y rx (* 0.30 rx)) [78 57 43] a)
    (fill! g (oval 60 (- y 2.5) (* 0.70 rx) (* 0.16 rx)) [128 96 66] a)))

(defn- rice-ear! "A hanging ear: grains strung along a bow." [g [x y] [cx cy] [tx ty]]
  (let [gold [230 184 78]
        at (fn [a b c t] (+ (* (- 1.0 t) (- 1.0 t) (double a)) (* 2.0 t (- 1.0 t) (double b)) (* t t (double c))))
        grains (for [k (range 7)]
                 (let [t (Math/pow (/ k 6.0) 0.7)] [(at x cx tx t) (at y cy ty t) (nth [4.6 6.4 7.2 7.4 7.0 6.0 4.4] k)]))]
    (part! g (apply plus (for [[a b r] grains] (oval a b r r))) gold {:depth 5 :line 4})
    (doseq [[a b r] (take 5 (drop 1 grains))]
      (line! g (p "M%.1f %.1f L%.1f %.1f" (- a (* 0.5 r)) (+ b 1) (+ a (* 0.4 r)) (- b 1)) (dark gold 0.45) 2.2))))

(defn rice-plant! "128 x 144 units." [g i]
  (let [i (long i) row (quot i 4) k (rem i 4) r (rnd 35 k)
        fan (fn [n h spread w rgb]                                   ; the outer blades first
              (doseq [j (sort-by #(- (Math/abs (- (* 2.0 (long %)) (dec (long n))))) (range n))]
                (let [d (- (/ (* 2.0 (long j)) (dec (long n))) 1.0) x (+ 64 (* 9 d))
                      lean (+ (* d (double spread)) (between r -5 5))
                      h (* (double h) (- 1.0 (* 0.28 d d)) (between r 0.88 1.10))]
                  (blade! g [x 134] [(+ x (* 0.15 lean)) (- 134 (* 0.8 h))] [(+ x lean) (- 134 h)] w
                          (if (even? (long j)) rgb (dark rgb 0.2))))))]
    (tilled! g row 129 (nth [38 28 30] row))
    (case row
      0 (fan 4 46 22 8 [168 198 92])
      1 (fan 7 84 34 10 [152 188 76])
      (do (fan 6 60 34 10 [150 158 70])
          ;; how far each ear leans out, and how high it hangs
          (doseq [[d h] (nth [[[-0.35 106] [0.5 100] [-1.0 88] [1.0 80] [0.1 82]]
                              [[0.3 108] [-0.55 98] [1.0 90] [-1.0 78] [-0.1 84]]
                              [[-0.5 102] [0.45 104] [-1.0 80] [1.0 88] [0.0 78]]
                              [[0.4 98] [-0.3 108] [1.0 82] [-0.95 90] [0.15 80]]] k)]
            (let [d (double d) out (if (neg? d) -1 1) x (+ 64 (* 15 d)) y (- 134 (double h))
                  stem (p "M%.1f 132 Q%.1f %.1f %.1f %.1f" (+ 64 (* 5 d)) (+ 64 (* 7 d)) (+ y 40) x y)]
              (line! g stem ink/ink 8) (line! g stem [190 172 84] 3.6)
              (rice-ear! g [x y] [(+ x (* 13 d) (* 4 out)) (- y 12)] [(+ x (* 17 d) (* 7 out)) (+ y 36)])))))))

(def ^:private potato [224 174 100])

(defn- tuber! "One potato." [g seed x y s]
  (let [r (rnd 56 seed) x (double x) y (double y) s (double s)
        a (turned (plus (oval (- x (* 0.24 s)) y (* 0.76 s) (* 0.68 s))
                        (oval (+ x (* 0.3 s)) (- y (* 0.05 s)) (* 0.7 s) (* 0.6 s))) x y (between r -28 28))]
    (part! g a (mix potato [198 142 80] (* 0.8 (.nextDouble r))) {:line 4 :depth (* 0.4 s)})
    (doseq [[dx dy] [[-0.45 -0.12] [0.12 0.22] [0.42 -0.22]]]
      (let [x (+ x (* s (double dx))) y (+ y (* s (double dy)))]
        (line! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" (- x 2.4) y x (+ y 2.4) (+ x 2.4) y) (dark potato 0.5) 2.2)))))

(defn potato-plant! "128 x 144 units." [g i]
  (let [i (long i) row (quot i 4) k (rem i 4) r (rnd 36 k)
        green (nth [[82 118 66] [90 126 62] [76 112 70] [94 122 64]] k)
        ;; a stem from the foot, a leaf at its end and pairs of them on the way there
        stem! (fn [x y pairs w rgb]
                (let [x (+ (double x) (between r -4 4)) y (+ (double y) (between r -4 4)) w (double w)
                      deg (Math/toDegrees (Math/atan2 (- y 128) (- x 64)))
                      at  (fn [t] [(+ 64 (* (double t) (- x 64))) (+ 128 (* (double t) (- y 128)))])]
                  (doseq [[width c] [[9 ink/ink] [4 (light rgb 0.25)]]] (line! g (p "M64 128 L%.1f %.1f" x y) c width))
                  (doseq [n (range pairs) side [-1 1]]
                    (let [[a b] (at (- 0.88 (* 0.36 (long n))))]
                      (broad-leaf! g a b (* w (+ 0.84 (* 0.08 (long n))))
                                   (+ deg (* (long side) (between r 66 82))) (dark rgb (* 0.10 (long n))))))
                  (broad-leaf! g x y w deg (light rgb 0.08))))]
    (tilled! g row 128 (nth [38 34 42] row))
    (if (zero? row)
      (doseq [[w deg c] [[27 -158 [122 162 74]] [27 -22 [122 162 74]] [31 -90 [146 184 86]]]]
        (broad-leaf! g 64 128 w (+ (long deg) (between r -10 10)) c))
      (do
        (stem! 62 74 2 30 (dark green 0.14))
        (stem! 40 98 1 29 green)
        (stem! 88 98 1 29 green)
        (when (= 2 row)
          (doseq [[x y] (nth [[[50 74] [80 64]] [[56 58] [86 82]] [[72 58] [42 80]] [[78 66] [50 60]]] k)]
            (part! g (apply plus (for [q (range 5)] (let [[a b] (pt x y 6 (+ 18 (* 72 (long q))))] (oval a b 5 5))))
                   [222 208 238] {:line 3.4 :depth 3})
            (fill! g (oval x y 3.6 3.6) [236 184 66]))
          (doseq [[n x y s] [[0 38 124 13] [1 90 125 14] [2 63 128 14]]]
            (tuber! g (+ (* 4 k) (long n)) (+ (long x) (between r -4 4)) y s)))))))

(defn- cob! "An ear of corn from (x, y), its tip toward `deg`, in an open husk." [g x y len deg]
  (let [x (double x) y (double y) l (double len) w (* 0.24 l) gold [244 194 62]
        t   #(turned % x y deg)
        ear (t (p "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                  x (- y w) (+ x (* 0.6 l)) (- y (* 1.1 w)) (+ x l) (- y (* 0.6 w)) (+ x l) y
                  (+ x l) (+ y (* 0.6 w)) (+ x (* 0.6 l)) (+ y (* 1.1 w)) x (+ y w)))]
    (part! g ear gold {:line 4 :depth 5})
    (clipped g ear
             #(do (doseq [q [-0.36 0.36]] (fill! g (t (box x (+ y (* w (double q)) -1) l 2)) (dark gold 0.5) 0.9))
                  (doseq [q (range 0.30 1.0 0.14)] (fill! g (t (box (+ x (* l (double q))) (- y w) 2 (* 2 w))) (dark gold 0.5) 0.75))))
    (doseq [s [-1 1]]
      (part! g (t (p "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                     (- x (* 0.16 l)) y (- x (* 0.05 l)) (+ y (* s 1.25 w)) (+ x (* 0.2 l)) (+ y (* s 1.45 w))
                     (+ x (* 0.46 l)) (+ y (* s 1.2 w))
                     (+ x (* 0.3 l)) (+ y (* s 0.8 w)) (+ x (* 0.14 l)) (+ y (* s 0.1 w)) (- x (* 0.16 l)) y))
             [122 154 72] {:line 3.6 :depth 3}))))

(defn corn-plant! "128 x 208 units." [g i]
  (let [i (long i) row (quot i 4) k (rem i 4) r (rnd 37 k) foot 198
        green (cond-> (nth [[108 148 64] [116 152 60] [100 142 66] [120 148 64]] k) (= 2 row) (mix [176 168 78] 0.3))]
    (tilled! g row 194 (nth [38 28 32] row))
    (if (zero? row)
      (doseq [[lean h bow w] [[-28 26 1.8 13] [28 30 1.8 13] [4 48 0.6 12]]]
        (let [lean (+ (double lean) (between r -8 8)) h (* (double h) (between r 0.8 1.2))]
          (blade! g [64 foot] [(+ 64 (* 0.3 lean)) (- foot (* (double bow) h))] [(+ 64 lean) (- foot h)] w [152 192 86])))
      ;; In a field the lower half stands behind the next plant. So the crown is broad and
      ;; light, the foot dark, and every stalk leans its own way: no beanpole of tassels.
      (let [bend (double (nth [-11 9 13 -7] k)) top (double (if (= 1 row) (nth [110 102 116 106] k) (nth [58 50 64 54] k)))
            at   (fn [y] (+ 64 (* bend (let [t (/ (- foot (double y)) (- foot top))] (* t t)))))
            stalk! (fn [from to rgb]
                     (let [mid (* 0.5 (+ (double from) (double to)))
                           d   (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" (at from) from (at mid) mid (at to) to)]
                       (line! g d ink/ink 12) (line! g d rgb 6.8) (line! g d (light rgb 0.35) 2.2)))
            leaf (fn [t side len rise w rgb]                         ; `t` of the way up
                   (let [y (- foot (* (double t) (- foot top))) x (double (at y))
                         len (* (double side) (+ (double len) (between r -4 4)))]
                     (blade! g [x y] [(+ x (* 0.5 len)) (- y (double rise))] [(+ x len) (+ y (between r -2 10))] w rgb)))
            side (if (even? k) 1 -1) low (dark green 0.30)]
        (leaf 0.44 side 34 30 13 low)
        (leaf 0.36 (- side) 34 28 13 low)
        (stalk! foot (+ top 50) low)
        (leaf 0.14 side 32 24 13 (dark green 0.36))
        (leaf 0.10 (- side) 32 22 13 (dark green 0.36))
        (when (= 2 row)
          (doseq [d [-13 13 0]]
            (let [x (+ 64 bend) d (double d)
                  q (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f" x (+ top 4) x (- top 18) (+ x d) (- top 32 (* -0.6 (Math/abs d))))]
              (line! g q ink/ink 8) (line! g q [222 194 124] 4))))
        (stalk! (+ top 54) top green)
        (leaf 0.70 side 44 40 17 green)
        (leaf 0.62 (- side) 44 38 17 (dark green 0.06))
        (when (= 2 row)
          (cob! g (+ (double (at 118)) (* 4 side)) 124 48 (if (pos? side) -62 -118))
          (cob! g (- (double (at 146)) (* 4 side)) 152 46 (if (pos? side) -122 -58)))
        (leaf 0.96 side 36 34 15 (light green 0.16))
        (leaf 0.90 (- side) 40 36 16 (light green 0.12))
        (when (= 1 row)
          (let [x (+ 64 bend) y (+ top 8)]
            (blade! g [x y] [(- x 6) (- y 26)] [(- x 13) (- y 42)] 12 green)
            (blade! g [x y] [(+ x 5) (- y 26)] [(+ x 12) (- y 38)] 12 (light green 0.12))))))))

(def ^:private strawberry [222 50 38])

(defn- strawberry! [g x y s]
  (let [x (double x) y (double y) s (double s)]
    (part! g (p "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                (- x s) (- y (* 0.2 s)) (- x s) (- y s) (+ x s) (- y s) (+ x s) (- y (* 0.2 s))
                (+ x s) (+ y (* 0.5 s)) (+ x (* 0.4 s)) (+ y (* 1.2 s)) x (+ y (* 1.2 s))
                (- x (* 0.4 s)) (+ y (* 1.2 s)) (- x s) (+ y (* 0.5 s)) (- x s) (- y (* 0.2 s)))
           strawberry {:line 3.6 :depth (* 0.45 s) :light 0.14})
    (doseq [[a b] [[-0.5 0.1] [0.05 0.0] [0.55 0.1] [-0.22 0.52] [0.28 0.52]]]
      (fill! g (oval (+ x (* s (double a))) (+ y (* s (double b))) 1.3 1.5) [255 214 140]))
    (part! g (p "M%.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f L%.1f %.1f L%.1f %.1f L%.1f %.1f Z"
                (- x (* 0.9 s)) (- y (* 0.5 s)) (- x (* 0.5 s)) (- y (* 1.2 s)) x (- y (* 1.2 s))
                (+ x (* 0.5 s)) (- y (* 1.2 s)) (+ x (* 0.9 s)) (- y (* 0.5 s))
                (+ x (* 0.35 s)) (- y (* 0.62 s)) x (- y (* 0.2 s)) (- x (* 0.35 s)) (- y (* 0.62 s)))
           [104 146 60] {:line 2.4 :depth 2})))

(defn strawberry-plant! "128 x 128 units." [g i]
  (let [i (long i) row (quot i 4) k (rem i 4) r (rnd 38 k)
        green (if (zero? row) [136 184 72] (nth [[124 170 62] [114 162 68] [132 172 62] [110 158 62]] k))
        trefoil (fn [[x y s deg t]]
                  (let [x (+ (long x) (between r -3 3)) y (+ (long y) (between r -3 3)) deg (+ (double deg) (between r -12 12))
                        rgb (if (neg? (double t)) (dark green (- (double t))) (light green t))]
                    (doseq [d [-74 74 0]] (broad-leaf! g x y s (+ deg (double d)) rgb))))]
    (tilled! g row 112 (nth [38 36 42] row))
    (if (zero? row)
      (do (doseq [w [[ink/ink 9] [(light green 0.3) 4]]] (line! g "M64 115 L53 102 M64 115 L75 100" (w 0) (w 1)))
          (run! trefoil [[52 102 16 -120 0.16] [76 100 16 -60 0.16]]))
      (do (run! trefoil [[64 78 25 -90 -0.24] [44 88 25 -150 -0.14] [84 88 25 -30 -0.14]
                         [50 98 20 162 -0.05] [78 98 20 18 -0.05] [64 95 24 -90 0.08]])
          (when (= 2 row)
            (doseq [[x y] (nth [[[60 84] [40 101] [88 98] [65 109]] [[72 84] [36 98] [86 106] [57 108]]
                                [[52 82] [90 92] [42 106] [73 108]] [[78 82] [44 92] [90 104] [60 109]]] k)]
              (strawberry! g x y 11.5)))))))

;; --- buildings ----------------------------------------------------------------

(defn door! "Face-on, set in an east-west wall." [g _]
  (let [c [142 96 58]]
    (part! g (box 3 3 122 122) c {:line 4 :depth 6})
    (doseq [x [33 64 95]] (line! g (p "M%.0f 5 L%.0f 123" x x) (dark c 0.5) 3.4)
           (line! g (p "M%.0f 5 L%.0f 123" (+ (long x) 3) (+ (long x) 3)) (light c 0.22) 1.8))
    (doseq [y [18 92]]
      (part! g (box 6 y 116 14) (dark c 0.18) {:line 3 :depth 3})
      (doseq [x [18 49 80 110]] (fill! g (oval x (+ (long y) 7) 2.8 2.8) [58 50 52])))
    (part! g (oval 106 64 7 7) [196 164 92] {:line 3.4 :depth 3})))

(defn door-side! "Edge-on, set in a north-south wall." [g _]
  (let [c [142 96 58]]
    (fill! g (box 4 0 120 128) [84 78 78])          ; threshold: meets both wall ends
    (line! g "M4 0 L4 128 M124 0 L124 128" ink/ink 6)
    (fill! g (box 34 0 60 128) (dark c 0.55))
    (part! g (box 40 2 48 124) c {:line 4 :depth 6})
    (line! g "M64 5 L64 123" (dark c 0.5) 3.4)
    (doseq [y [22 98]] (part! g (box 42 y 44 11) (dark c 0.18) {:line 3 :depth 3}))
    (part! g (oval 64 64 6 7) [196 164 92] {:line 3.4 :depth 3})))

(defn- log! [g x y len deg]
  (let [a (turned (round (- (double x) (/ (double len) 2)) (- (double y) 8) len 16 14) x y deg)]
    (part! g a bark {:depth 6 :line 4})
    (clipped g a #(line! g (turned (box (- (double x) (/ (double len) 2)) (- (double y) 1) len 0.6) x y deg) (dark bark 0.4) 2.2))))

(defn- fire-place!
  "A ring of stones round black ground, with (what!) drawn in the middle of it."
  [g what!]
  (let [r (rnd 41 0)
        stones (vec (for [k (range 11)] [(* (long k) (/ 360.0 11)) (between r 8.5 11.5)]))
        stone! (fn [[deg s]]
                 (let [[x y] (pt 64 0 46 deg) y (+ 92 (* 0.5 (double y)))]
                   (part! g (oval x y s (* 0.8 (double s))) (mix [120 116 118] [150 146 142] (/ (double deg) 360.0)) {:depth 4 :line 4})))]
    (fill! g (oval 64 94 42 20) [48 40 42])
    (doseq [s (filter #(> (double (first %)) 180) stones)] (stone! s))
    (what!)
    (doseq [s (filter #(<= (double (first %)) 180) stones)] (stone! s))))

(defn campfire! "Four flame frames over a ring of stones." [g i]
  (let [t (* 90.0 (long i))
        sway   (fn [k] (* 6.0 (Math/sin (Math/toRadians (+ t (* 70.0 (double k)))))))
        flame  (fn [w h k]
                 (let [w (double w) top (- 98 (+ (double h) (* 5.0 (Math/cos (Math/toRadians (+ t (* 110.0 (double k)))))))) s (sway k)]
                   (p "M%.1f 98 C%.1f 74 %.1f 70 %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f C%.1f 66 %.1f 72 %.1f 98 C%.1f 108 %.1f 108 %.1f 98 Z"
                      (- 64 w) (- 58 w) (- 66 (* 0.4 w)) (- 60 (* 0.55 w)) (+ top 20)
                      (- 64 (* 0.2 w)) (+ top 26) (+ 60 s) (+ top 14) (+ 64 s) top
                      (+ 68 (* 0.7 w) s) (+ 66 w) (+ 64 w) (+ 64 (* 0.6 w)) (- 64 (* 0.6 w)) (- 64 w))))]
    (fire-place! g (fn []
                     (log! g 56 94 62 24) (log! g 73 94 62 -26)
                     (part! g (flame 25 72 0) [214 92 38] {:line 4 :depth 0.1 :dark 0.0 :light 0.0})
                     (fill! g (flame 18 54 1) [240 150 52])
                     (fill! g (flame 10 34 2) [255 224 132])
                     (log! g 64 101 66 2)))))

(defn campfire-out! "Ash and burned ends of wood in the same ring." [g _]
  (let [end! (fn [x y len deg]
               (let [x (double x) y (double y) len (double len)]
                 (part! g (turned (round (- x (/ len 2)) (- y 8) len 15 12) x y deg) [70 60 58] {:depth 5 :line 4})
                 (line! g (turned (box (- x (/ len 3)) (- y 2) (/ len 2) 0.6) x y deg) [134 124 120] 2.4)))]
    (fire-place! g (fn []
                     (fill! g (oval 64 95 34 15) [112 106 104])
                     (fill! g (oval 60 93 21 9) [150 144 140])
                     (end! 50 90 38 24) (end! 80 92 36 -30) (end! 64 102 32 4)))))

;; --- furniture ----------------------------------------------------------------

(def linen [226 218 200])

(defn research-bench!
  "Two tiles wide, drawn from the front: whoever works here stands behind it." [g _]
  (let [top (light timber 0.10) front (dark timber 0.20)]
    (doseq [x [150 222]] (part! g (box x 78 18 42) front {:depth 4}))
    (part! g (box 16 74 92 46) front)                                        ; drawers
    (doseq [y [80 100]]
      (line! g (round 24 y 76 15 5) (dark timber 0.55) 3)
      (part! g (oval 62 (+ (long y) 7.5) 5 4) [206 174 96] {:line 2.6 :depth 2}))
    (part! g (round 8 34 240 46 9) top {:depth 5})                           ; the table
    (clipped g (round 8 34 240 46 9)
             #(do (doseq [y [48 62]] (line! g (p "M8 %.0f L248 %.0f" y y) (dark timber 0.30) 2.4))
                  (fill! g (box 8 72 240 10) (dark timber 0.34))))
    (part! g (turned (box 26 40 40 26) 46 53 -9) linen {:line 3.4 :depth 3})  ; notes
    (doseq [y [48 54 60]] (line! g (turned (box 32 y 27 0.1) 46 53 -9) [120 112 104] 2.2))
    (part! g "M92 42 C104 34 118 36 126 42 L126 68 C116 62 104 62 92 68 Z" linen {:line 3.8 :depth 3})   ; an open book
    (part! g "M160 42 C148 34 134 36 126 42 L126 68 C136 62 148 62 160 68 Z" linen {:line 3.8 :depth 5})
    (doseq [d ["M99 48 Q110 43 119 47" "M99 55 Q110 50 119 54" "M133 47 Q142 43 153 48" "M133 54 Q142 50 153 55"]]
      (line! g d [120 112 104] 2.2))
    (part! g "M178 30 L190 30 L190 42 C200 46 202 52 202 58 C202 66 194 68 184 68 C174 68 166 66 166 58 C166 52 168 46 178 42 Z" [104 142 152] {:line 3.8}) ; a flask
    (part! g (round 175 24 18 9 4) [176 132 84] {:line 3.2 :depth 2})
    (part! g (box 219 34 13 28) [236 226 196] {:line 3.4 :depth 4})          ; a candle
    (fill! g "M225.5 12 C232 20 233 26 225.5 32 C218 26 219 20 225.5 12 Z" [240 172 70])
    (part! g (oval 225.5 64 15 6) steel {:line 3.2 :depth 2})))

(def ^:private blankets [[146 74 66] [78 104 138] [104 124 76]])
(def ^:private mattress (round 18 28 92 206 12))

(defn- blanket! [g i top]
  (let [c (nth blankets i)
        a (p "M17 %.0f Q64 %.0f 111 %.0f L112 226 Q64 234 16 226 Z" (+ (double top) 6) (- (double top) 4) (+ (double top) 6))]
    (part! g a c {:line 4})
    (clipped g a #(do (doseq [y [138 168 198]] (line! g (p "M16 %.0f Q64 %.0f 112 %.0f" y (+ (long y) 5) y) (light c 0.24) 5 0.8))
                      (line! g (p "M14 %.0f Q64 %.0f 114 %.0f" (+ (double top) 12) (+ (double top) 2) (+ (double top) 12)) linen 11)
                      (line! g (p "M14 %.0f Q64 %.0f 114 %.0f" (+ (double top) 19) (+ (double top) 9) (+ (double top) 19)) (dark c 0.4) 2.6)))))

(defn- footboard! [g]
  (part! g (round 8 222 112 28 7) (dark timber 0.14))
  (line! g "M14 230 L114 230" (light timber 0.24) 3))

(defn bed!
  "Two tiles tall, headboard up the screen. Variants differ by blanket." [g i]
  (part! g (round 12 20 104 222 8) (dark timber 0.22))                       ; the frame
  (part! g mattress (dark linen 0.08) {:line 3.6 :depth 5})
  (part! g (round 8 8 112 24 9) timber)                                      ; the headboard
  (doseq [x [36 64 92]] (line! g (p "M%.0f 12 L%.0f 28" x x) (dark timber 0.44) 2.8))
  (part! g (round 28 38 72 42 26) (light linen 0.4) {:line 3.8 :depth 6})
  (line! g "M42 66 Q64 72 86 66" (dark linen 0.2) 2.4)
  (blanket! g i 96)
  (footboard! g))

(defn bed-cover!
  "What goes back over somebody asleep in `bed!`: the same blanket, tucked up to the
   chin and raised over the body." [g i]
  (blanket! g i 88)
  (let [c (nth blankets i)]
    (line! g "M42 116 C36 150 40 190 46 214" (dark c 0.32) 4 0.7)
    (line! g "M86 116 C92 150 88 190 82 214" (dark c 0.42) 5 0.7)
    (line! g "M52 118 C48 146 50 180 54 204" (light c 0.30) 4 0.6))
  (footboard! g))

;; --- what was here before: index 0 shut, 1 open --------------------------------

(defn old-crate! "Banded planks; open, its lid leans on it and there is straw left." [g i]
  (let [wood [146 112 76] band [98 98 102] body (round 18 44 92 70 6)]
    (if (zero? (long i))
      (do (part! g body wood)
          (line! g "M22 68 L106 68 M22 90 L106 90" (dark wood 0.44) 3)
          (part! g (round 12 26 104 26 6) (light wood 0.10))
          (line! g "M20 39 L108 39" (dark wood 0.36) 2.6)
          (doseq [x [30 86]]
            (part! g (box x 24 12 90) band {:line 3 :depth 3})
            (doseq [y [34 62 102]] (fill! g (oval (+ (long x) 6) y 2.6 2.6) (light band 0.5))))
          (part! g (round 54 46 20 22 4) (light band 0.12) {:line 3.4 :depth 3}))
      (do (part! g "M8 60 L34 14 L48 20 L24 70 Z" (light wood 0.10))
          (part! g (round 20 36 90 34 6) (dark wood 0.62) {:depth 2})
          (doseq [[x y d] [[38 58 -20] [56 54 14] [74 60 -8] [92 54 24] [64 62 4]]]
            (line! g (let [[a b] (pt x y 15 d)] (p "M%.1f %.1f L%.1f %.1f" x y a b)) [206 178 108] 4))
          (part! g (round 18 62 94 52 6) wood)
          (line! g "M22 88 L108 88" (dark wood 0.44) 3)
          (doseq [x [30 86]] (part! g (box x 62 12 52) band {:line 3 :depth 3}))))))

(defn casket!
  "Two tiles tall, the head up the screen. Shut, somebody might be behind the glass; open,
   the lid has slid down and there is only the padding." [g i]
  (let [shell [122 136 148] pane (round 32 34 64 96 30) shut? (zero? (long i))]
    (part! g (round 12 10 104 236 26) (dark shell 0.34))
    (part! g (round 20 18 88 218 22) shell)
    (part! g pane (if shut? [74 142 158] (light linen 0.1)) {:line 4 :depth 5})
    (if shut?
      (do (clipped g pane #(do (fill! g (oval 64 72 17 21) [58 112 128])            ; a head, and shoulders
                               (fill! g (oval 64 132 30 34) [58 112 128])
                               (line! g "M42 60 L62 38 M44 84 L80 42" [206 242 244] 5 0.6)))
          (fill! g (box 34 152 60 5) (dark shell 0.4))
          (fill! g (box 34 166 60 5) (dark shell 0.4)))
      (do (part! g (round 40 44 48 28 12) (light linen 0.4) {:line 3 :depth 3})
          (line! g "M44 88 L84 88 M44 106 L84 106" (dark linen 0.24) 3)
          (part! g (round 26 140 76 78 18) (light shell 0.10))
          (part! g (round 38 150 52 40 14) [92 150 160] {:line 3 :depth 3})))
    (part! g (round 46 204 36 20 6) (dark shell 0.5) {:line 3 :depth 2})
    (fill! g (oval 56 214 4.4 4.4) (if shut? glow-ice [92 98 104]))
    (fill! g (oval 72 214 4.4 4.4) (if shut? [150 226 130] [92 98 104]))))

(defn gravestone! "Three stones, none quite upright any more." [g i]
  (let [c [142 140 142]
        [stone lean] (nth [["M34 108 L34 48 C34 14 94 14 94 48 L94 108 Z" -3]
                           ["M32 108 L36 28 L92 24 L96 108 Z" 4]
                           ["M52 108 L52 66 L30 66 L30 42 L52 42 L52 18 L76 18 L76 42 L98 42 L98 66 L76 66 L76 108 Z" -5]]
                          (long i))
        body (turned stone 64 108 lean)]
    (fill! g (oval 64 108 46 10) [92 76 56])
    (part! g body c {:depth 9})
    (clipped g body #(do (when (< (long i) 2)
                           (line! g "M50 52 L78 52 M46 66 L82 66 M52 80 L76 80" (dark c 0.46) 4))
                         (fill! g (oval 44 106 18 9) moss)
                         (fill! g (oval 90 34 12 8) (light moss 0.1))))
    (doseq [[x k] [[26 -3] [100 4] [88 -2]]]
      (line! g (p "M%.0f 114 L%.1f 98" x (+ (long x) (long k))) (dark moss 0.1) 5))))

;; --- items: index 0 one, 1 a few, 2 a pile -----------------------------------

(defn- each-of [i sets f] (doseq [s (nth sets (min (long i) (dec (count sets))))] (apply f s)))

(defn wood! [g i]
  (let [end [196 156 106]
        one (fn [x y]
              (let [x (double x) y (double y)]
                (part! g (round (- x 40) (- y 11) 74 22 20) bark {:depth 7 :line 4.4})
                (line! g (p "M%.1f %.1f L%.1f %.1f M%.1f %.1f L%.1f %.1f" (- x 28) (- y 3) (- x 4) (- y 3) (- x 16) (+ y 4) (+ x 12) (+ y 4)) (dark bark 0.42) 2.4)
                (part! g (oval (+ x 31) y 9 11) end {:depth 3 :line 4})
                (line! g (oval (+ x 31) y 4.6 6) (dark end 0.4) 1.8)))]
    (each-of i [[[64 78]] [[58 92] [70 92] [64 70]] [[54 100] [74 100] [60 78] [72 78] [64 56]]] one)))

(defn- chunk! [g seed x y s]
  (let [r (rnd 52 seed) x (double x) y (double y) s (double s) c (mix [120 116 118] [150 144 138] (.nextDouble r))
        ps (vec (for [k (range 8)] (let [[a b] (pt 0 0 (* s (between r 0.84 1.12)) (+ (* 45 (long k)) (between r -10 10)))]
                                     [(+ x (double a)) (+ y (* 0.8 (double b)))])))
        m  [(+ x (* s (between r -0.15 0.1))) (- y (* s (between r 0.1 0.3)))]
        a  (poly ps)]
    (part! g a c {:depth 0.1 :dark 0.0 :light 0.0})
    (clipped g a (fn []
                   (fill! g (poly [m (ps 7) (ps 0) (ps 1) (ps 2)]) (dark c 0.22))
                   (fill! g (poly [m (ps 2) (ps 3)]) (dark c 0.40))
                   (fill! g (poly [m (ps 4) (ps 5) (ps 6)]) (light c 0.26))
                   (doseq [k [2 4 7]] (line! g (p "M%.1f %.1f L%.1f %.1f" (m 0) (m 1) ((ps k) 0) ((ps k) 1)) (dark c 0.5) 2.2))))))
(defn stone-chunks! [g i]
  (each-of i [[[1 64 76 33]] [[2 44 84 27] [3 84 88 25] [4 64 62 24]]
              [[5 38 94 25] [6 88 96 26] [7 63 100 24] [8 50 68 24] [9 78 70 23] [10 64 46 20]]]
           (fn [seed x y s] (chunk! g seed x y s))))

(defn- tin! "A lidded tin with a paper label: one packaged meal." [g x y]
  (let [x (double x) y (double y) c [72 126 146] paper [228 214 178]
        label (box (- x 11) (- y 3) 22 21)]
    (part! g (round (- x 23) (- y 10) 46 32 8) c {:depth 6 :line 4})
    (fill! g label paper)
    (fill! g (box (- x 11) (+ y 12) 22 6) (dark paper 0.22))
    (fill! g (oval x (+ y 5.5) 5.4 5.4) [196 112 56])
    (part! g (round (- x 26) (- y 19) 52 14 8) (light c 0.16) {:depth 4 :line 4})))
(defn meals! [g i]
  (each-of i [[[64 76]] [[36 96] [92 98] [64 62]] [[36 98] [92 100] [36 66] [92 68] [64 34]]]
           (fn [x y] (tin! g x y))))

(defn berries! "A handful, a heap, a big heap." [g i]
  (let [rows (nth [[[92 [46 64 82]] [80 [55 73]]]
                   [[100 [32 50 68 86 98]] [87 [40 58 76 90]] [74 [50 68 82]] [62 [60 74]]]
                   [[108 [20 38 56 74 92 108]] [94 [27 45 63 81 99]] [80 [35 53 71 89]] [66 [44 62 80]] [53 [54 72]] [41 [63]]]]
                  (long i))
        r    (rnd 34 i)]
    (doseq [[y xs] (reverse rows) x xs]
      (berry! g (+ (long x) (between r -2 2)) (+ (long y) (between r -2 2)) 10.5))
    (leaf! g (nth [76 88 78] i) (nth [72 58 40] i) 24 -24 [104 142 74])))

(defn- sack! "An open cloth sack of rice, `k` times its full size." [g x y k]
  (let [c [208 184 142] k (double k)
        at (fn [s & xs]                                             ; a path around the middle of the sack
             (apply p s (map (fn [[a b]] (+ (* k (double a)) (double b))) (partition 2 (interleave xs (cycle [x y]))))))
        body (at "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f L%.1f %.1f Q%.1f %.1f %.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z"
                 -16 -10, -24 2 -27 12 -29 26, -26 30 -20 27, 20 27, 26 30 29 26, 27 12 24 2 16 -10)]
    (part! g body c {:line 4 :depth (* 7 k)})
    (clipped g body #(do (line! g (at "M%.1f %.1f Q%.1f %.1f %.1f %.1f" -34 13 0 20 34 13) [168 82 66] (* 6 k))
                         (line! g (at "M%.1f %.1f L%.1f %.1f M%.1f %.1f L%.1f %.1f" -9 -6 -12 6 8 -6 11 7) (dark c 0.34) 2.4)))
    (part! g (at "M%.1f %.1f C%.1f %.1f %.1f %.1f %.1f %.1f Z" -17 -9 -12 -30 12 -30 17 -9)
           [248 244 232] {:line 4 :depth (* 5 k)})
    (doseq [[a b] [[-7 -15] [1 -19] [6 -14]]] (line! g (at "M%.1f %.1f L%.1f %.1f" a b (+ (long a) 3) (- (long b) 1.5)) [168 156 134] 2.4))
    (part! g (at "M%.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Q%.1f %.1f %.1f %.1f Z"
                 -21 -13, 0 -5 21 -13, 25 -7 19 -4, 0 4 -19 -4, -25 -7 -21 -13) (light c 0.22) {:line 3.6 :depth 3})))
(defn rice! [g i]
  (each-of i [[[64 74 1.0]] [[64 50 0.9] [36 90 0.9] [92 91 0.9]]
              [[64 34 0.78] [43 64 0.78] [85 65 0.78] [27 96 0.78] [64 98 0.78] [101 96 0.78]]]
           (fn [x y k] (sack! g x y k))))

(defn potatoes! [g i]
  (each-of i [[[1 64 80 23]] [[2 48 70 16] [3 78 72 16] [4 34 92 16] [5 64 94 17] [6 94 94 16]]
              [[7 64 34 15] [8 50 50 16] [9 78 52 16] [10 38 70 16] [11 65 72 16] [12 92 70 16]
               [13 26 94 16] [14 53 96 17] [15 80 95 16] [16 104 96 15]]]
           (fn [seed x y s] (tuber! g seed x y s))))

(defn corn! "One ear lying down, then ears leaning together." [g i]
  (each-of i [[[40 90 58 -20]] [[64 80 50 -92] [42 98 50 -112] [84 98 50 -70]]
              [[42 66 46 -104] [86 66 46 -76] [64 62 48 -90] [29 102 46 -106] [99 102 46 -74] [50 108 48 -97] [78 108 48 -83]]]
           (fn [x y len deg] (cob! g x y len deg))))

;; --- decals: 32 x 32 units, drawn at a quarter tile ---------------------------

(defn tuft! [g i]
  (let [r (rnd 61 i)]
    (doseq [k (range 5)]
      (let [d (- (long k) 2)]
        (line! g (p "M%.1f 28 Q%.1f %.1f %.1f %.1f" (+ 16 (* 2.2 d)) (+ 16 (* 2.4 d)) 18 (+ 16 (* 5.2 d)) (between r 6 14))
               (if (even? (long k)) [54 84 42] [166 190 104]) 2.8)))))
(defn bloom! [petal]
  (fn [g i]
    (let [r (rnd 62 i)]
      (dotimes [k 2]
        (let [x (+ 10 (* 12 k) (between r -1 1)) y (between r 9 16)]
          (line! g (p "M%.1f 29 Q%.1f 22 %.1f %.1f" (+ 14 (* 3 k)) (+ 14 (* 3 k)) x y) [80 112 56] 2)
          (doseq [q (range 5)] (let [[a b] (pt x y 3.6 (* 72 (long q)))] (fill! g (oval a b 2.9 2.9) (if (< (long q) 2) (dark petal 0.2) petal))))
          (fill! g (oval x y 1.9 1.9) (if (= petal [236 200 92]) [150 96 44] [232 190 84])))))))
(defn pebble! [g i]
  (let [r (rnd 63 i)]
    (dotimes [k 3]
      (let [x (+ 7 (* 9 k)) y (between r 14 24) s (between r 3 5)]
        (fill! g (oval (+ x 1) (+ y 1.6) s (* 0.8 s)) [52 46 48] 0.55)
        (fill! g (oval x y s (* 0.76 s)) [146 140 134])
        (fill! g (oval (- x 1) (- y 1) (* 0.5 s) (* 0.36 s)) [186 180 170])))))

;; near-white: the particle layer tints one drawing into several species
(defn butterfly! [g i]
  (let [w (if (zero? (long i)) 1.0 0.5)
        wing (fn [d] (plus (oval (+ 16 (* d w 6.6)) 12 (* w 6) 6) (oval (+ 16 (* d w 5.4)) 20 (* w 4.6) 4.6)))]
    (doseq [d [-1 1]] (part! g (wing d) [250 248 240] {:line 1.6 :depth 2}))
    (line! g "M16 9 L16 25" [58 48 50] 2.6)
    (line! g "M16 9 Q14 5 12 4 M16 9 Q18 5 20 4" [58 48 50] 1.2)))
(defn smoke! [g i]
  (let [r (rnd 65 i)
        puffs (vec (for [k (range 6)] (let [[x y] (pt 32 32 (between r 7 12) (* 60 (long k)))] [x y (between r 10 14)])))]
    ;; soft by stacking faint discs: smoke is the one thing with no outline
    (doseq [k (range 7) [x y s] puffs]
      (fill! g (oval x y (* (double s) (- 1.0 (* 0.12 (long k)))) (* (double s) (- 1.0 (* 0.12 (long k))))) [236 236 238] 0.09))))

;; --- icons: 128 x 128 units ----------------------------------------------------

(defn- handle! [g x1 y1 x2 y2]
  (let [d (p "M%.1f %.1f L%.1f %.1f" x1 y1 x2 y2)]
    (line! g d ink/ink 21) (line! g d timber 13) (line! g d (light timber 0.3) 3.5)))
(defn- house! [g]
  (part! g (box 28 58 72 52) [186 170 142])
  (part! g (box 54 76 20 34) [92 66 50] {:depth 4})
  (part! g "M64 14 L116 62 L102 70 L64 36 L26 70 L12 62 Z" [150 84 62]))

(defn- corners! "What marks the icon of a zone." [g rgb]
  (doseq [d ["M12 34 L12 12 L34 12" "M94 12 L116 12 L116 34" "M116 94 L116 116 L94 116" "M34 116 L12 116 L12 94"]]
    (line! g d ink/ink 14) (line! g d rgb 7.5)))

(def icons
  {:tab-architect (fn [g _] (handle! g 64 48 64 112) (part! g "M18 20 L46 20 L50 26 L78 26 C94 24 108 16 116 8 C114 24 108 32 118 46 C104 42 94 46 80 48 L50 48 L46 56 L18 56 Z" steel))
   :tab-work      (fn [g _]
                    (part! g (round 24 20 80 96 12) [150 110 70]) (part! g (box 34 32 60 74) [236 228 206] {:line 3})
                    (part! g (round 46 10 36 20 8) steel)
                    (doseq [y [50 68 86]] (line! g (p "M54 %.0f L84 %.0f" y y) [110 102 98] 5) (fill! g (oval 44 y 3.6 3.6) [98 140 82])))
   :tab-menu      (fn [g _] (doseq [y [26 55 84]] (part! g (round 18 y 92 18 12) [198 196 188])))
   :wall          (fn [g _] (clipped g (round 12 20 104 92 8) #(stone-wall! g 0)) (line! g (round 12 20 104 92 8) ink/ink 6))
   :wood-wall     (fn [g _] (clipped g (round 12 20 104 92 8) #(wood-wall! g 0)) (line! g (round 12 20 104 92 8) ink/ink 6))
   :door          (fn [g _] (part! g (box 26 10 76 108) [116 108 108]) (part! g (box 38 20 52 98) [142 96 58])
                    (line! g "M56 22 L56 116 M72 22 L72 116" (dark [142 96 58] 0.5) 3.4) (part! g (oval 80 70 5.5 5.5) [206 174 96] {:line 3 :depth 2}))
   :campfire      campfire!
   :research-bench (fn [g _]
                     (doseq [x [20 92]] (part! g (box x 66 16 48) (dark timber 0.2) {:depth 4}))
                     (part! g (round 8 48 112 26 7) timber)
                     (part! g "M28 22 C42 12 56 16 64 24 L64 52 C54 44 40 44 28 50 Z" linen {:depth 4})
                     (part! g "M100 22 C86 12 72 16 64 24 L64 52 C74 44 88 44 100 50 Z" linen {:depth 6}))
   :bed           (fn [g _]
                    (part! g (round 10 20 18 92 6) timber) (part! g (round 102 52 16 60 6) timber)
                    (part! g (box 22 72 86 24) (dark timber 0.2)) (part! g (round 26 46 34 24 14) (light linen 0.4))
                    (part! g "M50 58 Q78 46 106 58 L106 82 L50 82 Z" (blankets 0)))
   :tab-research  (fn [g _]
                    (part! g "M50 16 L78 16 L78 50 L110 100 C114 110 108 116 98 116 L30 116 C20 116 14 110 18 100 L50 50 Z" [206 216 214])
                    (part! g "M38 76 L90 76 L106 101 C109 108 105 111 98 111 L30 111 C23 111 19 108 22 101 Z" [84 150 160] {:line 3})
                    (part! g (round 42 8 44 14 6) [176 132 84])
                    (doseq [[x y r] [[52 92 6] [72 98 4.6] [66 84 3.6]]] (fill! g (oval x y r r) [214 236 232])))
   :stockpile     (fn [g _]
                    (corners! g [228 200 96])
                    (part! g (box 34 38 60 56) [168 122 76]) (line! g "M36 56 L92 56 M36 76 L92 76 M50 40 L50 92 M78 40 L78 92" (dark [168 122 76] 0.4) 3.4))
   :grow-zone     (fn [g _]
                    (corners! g [152 200 96])
                    (part! g (round 27 38 74 62 10) [134 96 68])
                    (line! g "M46 42 L46 96 M64 42 L64 96 M82 42 L82 96" (dark [134 96 68] 0.5) 5)
                    (doseq [[x y] [[46 66] [82 66] [64 94]]]
                      (line! g (p "M%.0f %.0f L%.0f %.0f" x y x (- (long y) 14)) ink/ink 10)
                      (line! g (p "M%.0f %.0f L%.0f %.0f" x y x (- (long y) 14)) [142 188 80] 4.6)
                      (doseq [deg [-150 -30]] (broad-leaf! g x (- (long y) 13) 19 deg [156 206 90]))))
   :roof-area     (fn [g _] (house! g))
   :no-roof       (fn [g _] (house! g) (line! g "M20 108 L108 20" ink/ink 21) (line! g "M20 108 L108 20" [206 66 54] 13))
   :chop          (fn [g _] (handle! g 88 44 34 114) (part! g "M58 40 C52 24 58 10 72 6 L112 38 C110 54 98 64 82 62 C80 52 70 42 58 40 Z" steel))
   :harvest       (fn [g _]
                    (line! g "M30 66 C30 8 98 8 98 66" ink/ink 13) (line! g "M30 66 C30 8 98 8 98 66" timber 6)
                    (doseq [[x y] [[36 58] [58 52] [80 54] [98 60] [47 66] [70 64] [88 68]]] (berry! g x y 11))
                    (part! g "M18 68 L110 68 L98 112 C96 116 92 118 88 118 L40 118 C36 118 32 116 30 112 Z" [176 132 84])
                    (line! g "M24 86 L104 86 M29 102 L99 102 M46 70 L50 116 M64 70 L64 116 M82 70 L78 116" (dark [176 132 84] 0.4) 3.4))
   :mine          (fn [g _] (handle! g 64 34 64 110) (part! g "M12 58 C22 28 43 14 64 14 C85 14 106 28 116 58 C102 42 83 34 64 34 C45 34 26 42 12 58 Z" steel))
   :open          (fn [g _]
                    (part! g "M12 50 L30 14 L112 26 L100 50 Z" (light [146 112 76] 0.12))
                    (part! g (round 20 56 88 56 6) [146 112 76])
                    (part! g (box 34 56 12 56) [98 98 102] {:line 3 :depth 3})
                    (part! g (box 82 56 12 56) [98 98 102] {:line 3 :depth 3}))
   :deconstruct   (fn [g _]
                    (clipped g (minus (box 10 30 88 86) "M60 26 L74 48 L60 62 L80 78 L70 96 L104 100 L104 26 Z") #(stone-wall! g 0))
                    (line! g (minus (box 10 30 88 86) "M60 26 L74 48 L60 62 L80 78 L70 96 L104 100 L104 26 Z") ink/ink 6)
                    (chunk! g 3 100 58 15) (chunk! g 4 108 98 13) (chunk! g 6 90 24 11))})
