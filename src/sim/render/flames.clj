(ns sim.render.flames
  "Where flames and sparks are drawn at some moment, PURE: nothing is kept or moved along, all of it
   follows from the fires and the world's time, so it stops on pause and costs only what is in
   sight. Cells and fractions of them, y down as on the map.")

(set! *warn-on-reflection* true)

(def ^:const ^:private frames 6)
(def ^:const ^:private a-frame-ms 95)

(defn- chance
  "A number from 0 to 1 that hangs on nothing but `x`, `y` and `n`. No dice of the game."
  ^double [^long x ^long y ^long n]
  (let [v (* 43758.5453 (Math/sin (+ (* 12.9898 x) (* 78.233 y) (* 37.719 n))))]
    (- v (Math/floor v))))

(defn- row ^long [^double size] (cond (< size 0.5) 0 (< size 1.1) 1 :else 2))

(defn flame
  "One flame for a fire of `size` at [x y], cells: which picture of the graphic, how large and how
   mirrored. `n` tells those of one cell apart."
  [x y size now-ms n]
  (let [size (double size) kx (long x) ky (long y) row (row size)
        c    (chance kx ky n)]
    {:index (+ (* (long frames) row)
               (rem (+ (quot (long now-ms) (long a-frame-ms)) (long (* 97.0 c))) (long frames)))
     :scale (* (+ 0.88 (* 0.24 (chance kx ky (+ (long n) 7))))
               (+ 0.75 (* 0.25 (min 1.0 (/ size (double (case row 0 0.5, 1 1.1, 1.75)))))))
     :flip? (< 0.5 c)
     :x (double x) :y (double y)}))

(defn on-cell
  "The flames of the fire of `size` on `cell`, the hindmost first: one, and two for a large one."
  [[x y] size now-ms]
  (let [x (long x) y (long y)
        off (fn [n] (* 0.36 (- (chance x y n) 0.5)))]
    (if (< 1.1 (double size))
      [(flame (+ x (double (off 3))) (- y 0.34) (* 0.62 (double size)) now-ms 1)
       (flame (+ x (double (off 4))) (+ y 0.04) size now-ms 2)]
      [(flame (+ x (double (off 4))) (- y 0.08) size now-ms 2)])))

;; ---------------------------------------------------------------------------

(def ^:const ^:private spark-ms "From one spark of a fire to its next." 900)
(def ^:const ^:private flight-ms 1500)

(defn sparks
  "The sparks over the fire of `size` on `cell`: [[x y alpha] ...]. A large one throws more."
  [[x y] size now-ms]
  (let [x (long x) y (long y) now (+ (long now-ms) (long (* (double spark-ms) (chance x y 11))))
        n (quot now (long spark-ms))]
    (for [k     (range (inc (quot (long flight-ms) (long spark-ms))))
          :let  [i   (- n (long k))
                 f   (/ (double (- now (* i (long spark-ms)))) (double flight-ms))]
          :when (and (< f 1.0) (< (chance x y (+ 100 (rem i 1000))) (* 0.6 (double size))))
          :let  [c   (chance x y (+ 2100 (rem i 1000)))
                 dir (- c 0.5)]]
      [(+ x 0.5 (* 0.5 dir) (* dir 1.6 f) (* 0.12 (Math/sin (+ (* 9.0 f) (* 20.0 c)))))
       (- y (* f (+ 1.3 (* 1.4 c))) -0.4)
       (* (min 1.0 (* 6.0 f)) (- 1.0 (* f f)))])))
