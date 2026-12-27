(ns sim.render.light-tiles
  "Which lights reach which part of the screen, PURE. The light buffer is cut into tiles, and the
   shader goes, for each pixel once, through the lights of its tile (sim.render.layers.lighting).

   The strong ones come first, for as soon as a pixel has all the light the buffer can hold, the
   rest is not looked at: so a crowd with a hundred torches costs little more than a camp.

   The lists stand one after the other in :list, four numbers of lights to a pixel of the texture
   that carries them, each list beginning with a new pixel. :heads has for each tile where its list
   begins, in pixels, low byte and high byte, and how many lights there are.")

(set! *warn-on-reflection* true)

(def ^:const list-side "Of the square texture that carries the lists: so many pixels." 256)
(def ^:const ^:private most-in-tile 160)

(definterface Reached (^void accept [^long light ^long tile ^boolean strong]))

(defn side
  "How many pixels of the buffer a tile has on a side, when a cell of the map has `cell-px`: about
   one cell, so that far away, where a light is small, tiles are small too."
  ^long [cell-px]
  (cond (< (double cell-px) 12.0) 16 (< (double cell-px) 24.0) 32 :else 64))

(defn tiles
  "For a buffer of `width` x `height` pixels in tiles of `side`: {:across :down :heads :list :used},
   :used being how many pixels of the list are. Pixel [px py] lies at [fx + sx px, fy + sy py] in cells.
   `lights` are {:at [x y] :shake [dx dy] :radius}, in the order in which the shader knows them."
  [lights [width height] side [sx sy] [fx fy]]
  (let [side   (long side)
        across (quot (+ (long width) (dec side)) side)
        down   (quot (+ (long height) (dec side)) side)
        n      (* across down)
        sx     (double sx) sy (double sy) fx (double fx) fy (double fy)
        tw     (Math/abs (* side sx)) th (Math/abs (* side sy))
        many   (count lights)
        lx     (double-array many) ly (double-array many) lr (double-array many)
        strong (int-array n) all (int-array n)
        ;; f, with the light, the tile, and whether the light is strong there
        each   (fn [f]
                 (dotimes [i many]
                   (let [x (aget lx i) y (aget ly i) r (aget lr i)
                         ;; from cells to tiles; an axis may run the other way
                         a (/ (- (- x r) fx) (* sx side)) b (/ (- (+ x r) fx) (* sx side))
                         c (/ (- (- y r) fy) (* sy side)) d (/ (- (+ y r) fy) (* sy side))
                         x0 (max 0 (long (Math/floor (min a b)))) x1 (min (dec across) (long (Math/floor (max a b))))
                         y0 (max 0 (long (Math/floor (min c d)))) y1 (min (dec down) (long (Math/floor (max c d))))
                         near (* 0.25 r r)]
                     (loop [ty y0]
                       (when (<= ty y1)
                         (let [my (Math/abs (- (+ fy (* sy side (+ 0.5 ty))) y))]
                           (loop [tx x0]
                             (when (<= tx x1)
                               (let [mx (Math/abs (- (+ fx (* sx side (+ 0.5 tx))) x))
                                     ex (max 0.0 (- mx (* 0.5 tw))) ey (max 0.0 (- my (* 0.5 th)))]
                                 (when (< (+ (* ex ex) (* ey ey)) (* r r))
                                   (.accept ^Reached f i (+ tx (* across ty))
                                            (< (+ (* mx mx) (* my my)) near)))
                                 (recur (inc tx))))))
                         (recur (inc ty)))))))]
    (dotimes [i many]
      (let [{[x y] :at [dx dy] :shake :keys [radius]} (nth lights i)]
        (aset lx i (+ (double x) (double dx)))
        (aset ly i (+ (double y) (double dy)))
        (aset lr i (double radius))))
    (each (reify Reached (accept [_ _ t s?]
                           (when s? (aset strong t (inc (aget strong t))))
                           (aset all t (inc (aget all t))))))
    (let [begins (int-array n)
          room   (* (long list-side) (long list-side))
          used   (loop [t 0 at 0]
                   (if (< t n)
                     (let [k    (min (long most-in-tile) (aget all t) (* 4 (max 0 (- room at))))]
                       (aset begins t (int at))
                       (aset all t (int k))
                       (recur (inc t) (+ at (quot (+ k 3) 4))))
                     at))
          out    (byte-array (* 4 (long used)))
          heads  (byte-array (* 4 n))
          ;; where the next strong one goes, and the next other one
          first_ (int-array n) then (int-array n)]
      (dotimes [t n]
        (let [at (aget begins t)]
          (aset heads (* 4 t) (unchecked-byte at))
          (aset heads (+ 1 (* 4 t)) (unchecked-byte (bit-shift-right at 8)))
          (aset heads (+ 2 (* 4 t)) (unchecked-byte (aget all t)))
          (aset then t (aget strong t))))
      (each (reify Reached (accept [_ i t s?]
                             (let [^ints of (if s? first_ then) k (aget of t)]
                               (aset of t (inc k))
                               (when (< k (aget all t))
                                 (aset out (+ k (* 4 (aget begins t))) (unchecked-byte i)))))))
      {:across across :down down :heads heads :list out :used used})))
