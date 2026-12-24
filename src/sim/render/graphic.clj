(ns sim.render.graphic
  "Pure render-side helpers for graphic defs. No GL here: sim.render.sprites turns
   an image cell into a TextureRegion and the layers issue the draw. Headless-
   tested, the same pure-core / untested-GL split as every layer.

   Which image (source-for), which cell of it (cell-index, fed by cell-seed and
   links), where it goes (draw-rect), and which way a walker faces (facing-for).")

(set! *warn-on-reflection* true)

(defn facing-for
  "Compass facing (:north up the screen) for a pawn's in-flight :move segment
   {:from [fx fy] :to [tx ty]}, or :south (toward the viewer) when idle. Horizontal
   motion dominates, so diagonals face east or west. Grid y grows down the screen."
  [move]
  (let [{[fx fy] :from [tx ty] :to} move
        dx (if move (- (long tx) (long fx)) 0)
        dy (if move (- (long ty) (long fy)) 0)]
    (cond
      (pos? dx) :east
      (neg? dx) :west
      (neg? dy) :north
      :else     :south)))

(defn source-for
  "The image path of `graphic` at `facing` (its :facings override, else :image)."
  [graphic facing]
  (or (get-in graphic [:facings facing :image]) (:image graphic)))

(defn cell-seed
  "A well-mixed non-negative number for cell (x, y): the :seed that picks a variant.
   By position, not id or draw order, so neighbours differ and nothing reshuffles."
  ^long [x y]
  (let [h (unchecked-multiply (bit-xor (unchecked-multiply (long x) 73856093)
                                       (unchecked-multiply (long y) 19349663))
                              -7046029254386353131)]
    (bit-and (bit-xor h (unsigned-bit-shift-right h 32)) 0x7fffffff)))

(defn links
  "The :links index of cell (x, y): a bit per neighbour that `(joined? nx ny)` says it
   connects to. North 1, south 2, east 4, west 8, the order sim.art.things draws in."
  ^long [joined? x y]
  (let [x (long x) y (long y)]
    (cond-> 0
      (joined? x (dec y)) (+ 1)
      (joined? x (inc y)) (+ 2)
      (joined? (inc x) y) (+ 4)
      (joined? (dec x) y) (+ 8))))

(defn cell-index
  "Which cell of `graphic`'s :grid to draw. `which` holds what the caller knows:
   :seed, :links, :count (stack size), :stage, :now-ms, :opened?, or :index to choose outright."
  ^long [{:keys [grid pick fps steps]} which]
  (if-not grid
    0
    (let [n (* (long (nth grid 0)) (long (nth grid 1)))
          i (or (:index which)
                (case pick
                  :seed  (:seed which 0)
                  :links (:links which 0)
                  :stack (let [c           (long (:count which 1))
                               [few many] (or steps [2 6])]
                           (cond (< c (long few)) 0 (< c (long many)) 1 :else 2))
                  :stage (let [cols (long (nth grid 0))]
                           (+ (* cols (long (:stage which 0))) (rem (long (:seed which 0)) cols)))
                  :time  (quot (long (* (double (:now-ms which 0)) (double (or fps 1)))) 1000)
                  :opened (if (:opened? which) 1 0)
                  0))]
      (mod (long i) n))))

(defn cells-to-draw
  "The cells whose bottom-left corners a building at `pos` of `size` [w h] draws
   `graphic` from: every cell of its footprint, or for a :whole? picture just the
   bottom-left one, from which it covers them all."
  [graphic [x y] [w h]]
  (let [x (long x) y (long y) w (long w) h (long h)]
    (if (:whole? graphic)
      [[x (+ y (dec h))]]
      (for [dy (range h) dx (range w)] [(+ x (long dx)) (+ y (long dy))]))))

(defn draw-rect
  "World-pixel [x y w h] to draw `graphic` at, given the layer-computed bottom-left
   anchor [px py] (already Y-flipped) and the pixel `tile-size`. :draw-size [sw sh]
   (tile units, default [1 1]) scales the quad; :draw-offset [ox oy] (tile units,
   default [0 0]) shifts it. A [1 2] sprite grows two tiles tall from the anchor,
   so it extends upward. `scale` (default 1) shrinks it about the middle of its foot."
  ([graphic anchor tile-size] (draw-rect graphic anchor tile-size 1.0))
  ([graphic [px py] tile-size scale]
   (let [ts      (double tile-size)
         k       (double scale)
         [sw sh] (:draw-size graphic [1 1])
         [ox oy] (:draw-offset graphic [0 0])
         w       (* (double sw) ts)]
     [(+ (double px) (* (double ox) ts) (* 0.5 (- 1.0 k) w))
      (+ (double py) (* (double oy) ts))
      (* k w)
      (* k (double sh) ts)])))
