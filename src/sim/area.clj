(ns sim.area
  "PURE: rectangles of cells, [x y w h]: the ground of a house, what lies round it, who is inside.")

(set! *warn-on-reflection* true)

(defn grow
  "Rectangle `area` with `n` cells more on every side."
  [[x y w h] n]
  (let [n (long n)]
    [(- (long x) n) (- (long y) n) (+ (long w) (* 2 n)) (+ (long h) (* 2 n))]))

(defn inside?
  "Is `cell` in rectangle `area`?"
  [[x y w h] [cx cy]]
  (and (<= (long x) (long cx)) (< (long cx) (+ (long x) (long w)))
       (<= (long y) (long cy)) (< (long cy) (+ (long y) (long h)))))

(defn middle
  "The cell in the middle of `area`."
  [[x y w h]]
  [(+ (long x) (quot (long w) 2)) (+ (long y) (quot (long h) 2))])

(defn cells
  "Every cell of `area`, row by row."
  [[x y w h]]
  (for [dy (range h) dx (range w)] [(+ (long x) (long dx)) (+ (long y) (long dy))]))
