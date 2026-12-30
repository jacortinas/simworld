(ns farming.art
  "The crops, on the field and in store. Functions [g i] like those in sim.art.things: 128 units to a tile, y down."
  (:require
   [sim.art.ink    :as ink :refer [box clipped fill! line! mix oval part! plus turned]]
   [sim.art.things :refer [between blade! broad-leaf! dark each-of light p pt rnd]]
   [sim.plug       :as plug]))

(set! *warn-on-reflection* true)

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

;; --- in store -----------------------------------------------------------------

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

(run! #(plug/add! :image %)
      [{:id :rice-plant       :draw rice-plant!       :grid [4 3] :cell [128 144]}
       {:id :potato-plant     :draw potato-plant!     :grid [4 3] :cell [128 144]}
       {:id :corn-plant       :draw corn-plant!       :grid [4 3] :cell [128 208]}
       {:id :strawberry-plant :draw strawberry-plant! :grid [4 3] :cell [128 128]}
       {:id :rice             :draw rice!             :grid [3 1]}
       {:id :potatoes         :draw potatoes!         :grid [3 1]}
       {:id :corn             :draw corn!             :grid [3 1]}])
