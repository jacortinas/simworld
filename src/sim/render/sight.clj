(ns sim.render.sight
  "How far a light gets in every direction. PURE.

   Around a light we go out in `rays` directions and write down for each how far it is to the
   first wall, how thick that is, and how far to the first body in between. The graphics card
   then has to look up one number for a pixel to know whether the light reaches it
   (sim.render.layers.lighting). That is a shadow map with a single row.

   One light is a row of `rays` texels of four bytes:
     R G  the distance to the wall, in 1/256 of a cell, high byte first
     B    how long the ray stays inside of the wall, in 1/16 of a cell, and in the lowest bit
          which way the wall faces: 1 if the ray came in through its left or right side
     A    the distance to the first body, 255 being the end of the light, or none
   A second row, `nearest`, lets the card skip most of the work: how far it is at least to
   whatever stands in the way in a direction or beside it.
   Directions go from 0 to a full turn; the map's y grows downwards, so they turn clockwise.

   What is built fills its cells. A MOUNTAIN does not: it is drawn round and ragged
   (sim.render.rock), so a ray looks for that same edge, and the shadow starts where the rock is
   seen to end."
  (:require
   [sim.render.rock :as rock]))

(set! *warn-on-reflection* true)

(def ^:const rays 1024)
(def ^:const ^:private thickest 7.5)      ; cells; further in no light gets anyway
(def ^:const nothing 250.0)               ; the distance to a wall when there is none

(def ^:private ^"[D" cosines (double-array (map #(Math/cos (/ (* 2.0 Math/PI (+ 0.5 (double %))) rays)) (range rays))))
(def ^:private ^"[D" sines   (double-array (map #(Math/sin (/ (* 2.0 Math/PI (+ 0.5 (double %))) rays)) (range rays))))

(def ^:const ^:private sliver
  "A bump of rock no thicker than this, in cells, stops no light, or it would throw a streak of
   shadow along the whole cliff."
  0.2)

(defn- depth-at
  "How far inside the rock the ray is at `t`, by the samples `edge` of the cell it is in, see
   sim.render.rock/outline. `ray` is [x y dx dy], and the corner of the cell."
  ^double [^floats edge ^doubles ray ^double t]
  (let [n  (long rock/edge-steps)
        u  (* n (- (+ (aget ray 0) (* t (aget ray 2))) (aget ray 4)))
        v  (* n (- (+ (aget ray 1) (* t (aget ray 3))) (aget ray 5)))
        u  (max 0.0 (min (double n) u))
        v  (max 0.0 (min (double n) v))
        i  (min (dec n) (long u)) j (min (dec n) (long v))
        fu (- u i) fv (- v j)
        k  (+ i (* j (inc n)))
        l  (+ k (inc n))]
    (+ (* (- 1.0 fv) (+ (* (- 1.0 fu) (aget edge k)) (* fu (aget edge (inc k)))))
       (* fv (+ (* (- 1.0 fu) (aget edge l)) (* fu (aget edge (inc l))))))))

(defn- crossing
  "Where on its way from `from` to the end of the cell, the last number of `ray`, the ray is
   first in the rock (`want` 1.0) or first out of it (-1.0); -1.0 if nowhere."
  ^double [^floats edge ^doubles ray ^double from ^double want]
  (let [end   (aget ray 6)
        start (+ from 0.01)]                 ; so that it always gets on
    (if (>= start end)
      -1.0
      (let [v (depth-at edge ray start)]
        (if (pos? (* want v))
          start
          (loop [t start v v]
            (if (>= t end)
              -1.0
              (let [t2 (min end (+ t 0.125))
                    v2 (depth-at edge ray t2)]
                (if (pos? (* want v2))
                  (+ t (* (- t2 t) (/ v (- v v2))))
                  (recur t2 v2))))))))))

(defn- put-wall!
  "Write into `row` for ray `i` a wall at `enter` that is `thick`, rounded down: a shadow may
   start a hair under what throws it, but not a hair behind."
  [^bytes row i enter thick side]
  (let [d (long (* 256.0 (double enter)))
        k (* 4 (long i))]
    (aset row k       (unchecked-byte (bit-shift-right d 8)))
    (aset row (+ k 1) (unchecked-byte (bit-and d 255)))
    (aset row (+ k 2) (unchecked-byte (bit-or (bit-shift-left (long (* 16.0 (max 0.0 (min (double thickest) (double thick))))) 1)
                                              (long side))))
    (aset row (+ k 3) (unchecked-byte 255))))

(defn- worth-it
  "Which of the rays from (x, y) can end in anything within `far` cells: those that point at a cell
   that stops light, or that the edge of the mountain runs through. The others need not be
   walked, and in the open that is all of them."
  ^booleans [{:keys [^booleans stops ^objects edges width]} x y far]
  (let [x      (double x) y (double y) far (double far)
        width  (long width)
        height (quot (alength stops) width)
        n      (long rays)
        per    (/ n (* 2.0 Math/PI))
        out    (boolean-array n)
        own-x  (long (Math/floor x)) own-y (long (Math/floor y))
        x0 (max 0 (long (Math/floor (- x far)))) x1 (min (dec width) (long (Math/floor (+ x far))))
        y0 (max 0 (long (Math/floor (- y far)))) y1 (min (dec height) (long (Math/floor (+ y far))))]
    (loop [cx x0 cy y0]
      (cond (< y1 cy) out
            (< x1 cx) (recur x0 (inc cy))
            :else
            (let [i (+ cx (* width cy))]
              (when (or (aget stops i) (and edges (some? (aget edges i))))
                (let [dx (- (+ cx 0.5) x) dy (- (+ cy 0.5) y)]
                  (if (and (<= (Math/abs (- cx own-x)) 1) (<= (Math/abs (- cy own-y)) 1))
                    ;; right beside the light it can take up half of all there is to see
                    (java.util.Arrays/fill out true)
                    (let [mid  (* per (Math/atan2 dy dx))
                          ;; no corner is further than 0.7072 from the middle
                          wide (+ 1.0 (* per (Math/asin (min 1.0 (/ 0.7072 (Math/hypot dx dy))))))
                          to   (long (Math/ceil (+ mid wide)))]
                      (loop [k (long (Math/floor (- mid wide)))]
                        (when (<= k to)
                          (aset out (Math/floorMod k n) true)
                          (recur (inc k))))))))
              (recur (inc cx) cy))))))

(defn walls
  "The row of a light at [x y] (in cells, with fractions) that reaches `radius` cells, with no
   bodies in it. `width` is that of the map, `stops` a flag for every cell that light ends at.
   `edges` has the samples of the cells that the edge of the mountain runs through, where the
   ray has to look for it; nil if there is none. The cell the light is in stops nothing, or a
   torch in a doorway would go out."
  ^bytes [{:keys [^booleans stops ^objects edges width] :as cells} [x y] radius]
  (let [width  (long width)
        height (quot (alength stops) width)
        x      (double x)
        y      (double y)
        far    (+ 1.0 (double radius))
        row    (byte-array (* 4 (long rays)))
        ray    (double-array 7)
        ^doubles cs cosines
        ^doubles sn sines
        worth   (worth-it cells x y far)
        none    (unchecked-byte (long nothing))]
    (aset ray 0 x)
    (aset ray 1 y)
    (dotimes [i rays]
      (if-not (aget worth i)
        (let [k (* 4 i)]
          (aset row k none)
          (aset row (+ k 3) (unchecked-byte 255)))
        (let [dx (aget cs i)
              dy (aget sn i)
              sx (if (pos? dx) 1 -1)
              sy (if (pos? dy) 1 -1)
              ;; how far along the ray it is from one line of the grid to the next
              step-x (Math/abs (/ 1.0 dx))
              step-y (Math/abs (/ 1.0 dy))
              ;; a slope faces no side; this one changes over where both come to the same
              slope  (if (< (Math/abs dy) (Math/abs dx)) 1 0)
              cx (long (Math/floor x))
              cy (long (Math/floor y))
              to-x (* step-x (if (pos? sx) (- (+ cx 1.0) x) (- x cx)))
              to-y (* step-y (if (pos? sy) (- (+ cy 1.0) y) (- y cy)))
              across? (< to-x to-y)
              out     (if across? to-x to-y)]      ; where it leaves the light's own cell
          (aset ray 2 dx)
          (aset ray 3 dy)
          ;; `t` is how far we are, in cell (cx, cy), which we came into through its left or right
          ;; side if `came` is 1. In a wall `enter` is where that began, and `rough` 1 if in rock.
          (loop [cx    (if across? (+ cx sx) cx)
                 cy    (if across? cy (+ cy sy))
                 to-x  (if across? (+ to-x step-x) to-x)
                 to-y  (if across? to-y (+ to-y step-y))
                 t     out
                 came  (if across? 1 0)
                 enter -1.0, side 0, rough 0]
            (let [on-map?  (and (<= 0 cx) (< cx width) (<= 0 cy) (< cy height))
                  c        (+ cx (* cy width))
                  edge     (when (and on-map? edges) (aget edges c))
                  in?      (<= 0.0 enter)
                  thin?    (and (= 1 rough) (< (- t enter) sliver))]
              (cond
                (and in? (< thickest (- t enter)))
                (put-wall! row i enter thickest side)

                (and (not in?) (or (< far t) (not on-map?)))
                (let [k (* 4 i)]
                  (aset row k       (unchecked-byte (long nothing)))
                  (aset row (+ k 3) (unchecked-byte 255)))

                (and in? (nil? edge) (not thin?) (not (and on-map? (aget stops c))))
                (put-wall! row i enter (- t enter) side)

                :else
                (let [across? (< to-x to-y)
                      end     (if across? to-x to-y)
                      at      (if (nil? edge)
                                -1.0
                                (do (aset ray 4 (double cx)) (aset ray 5 (double cy)) (aset ray 6 end)
                                    (crossing edge ray t (if in? -1.0 1.0))))]
                  (if (<= 0.0 at)
                    ;; the edge of the rock, in the middle of this cell
                    (cond
                      (not in?)                                    (recur cx cy to-x to-y at came at (long slope) 1)
                      (and (= 1 rough) (< (- at enter) sliver))    (recur cx cy to-x to-y at came -1.0 0 0)
                      :else                                        (put-wall! row i enter (- at enter) side))
                    (let [solid? (and on-map? (nil? edge) (aget stops c))
                          start? (and solid? (not in?))
                          stop?  (and in? (nil? edge) (not solid?))]
                      (recur (if across? (+ cx sx) cx)
                             (if across? cy (+ cy sy))
                             (if across? (+ to-x step-x) to-x)
                             (if across? to-y (+ to-y step-y))
                             end
                             (if across? 1 0)
                             (if start? t (if stop? -1.0 enter))
                             (if start? came side)
                             (if (or start? stop?) 0 rough)))))))))))
    row))

(defn same-near?
  "Is there nothing in two maps `a` and `b`, as `walls` takes them, by which a light at [x y]
   that reaches `radius` could tell the one from the other?"
  [a b [x y] radius]
  (or (identical? a b)
      (let [width (long (:width a))
            ^booleans sa (:stops a) ^booleans sb (:stops b)
            ^objects ea (:edges a) ^objects eb (:edges b)]
        (and (= width (long (:width b))) (= (alength sa) (alength sb))
             (let [height (quot (alength sa) width)
                   ;; a ray ends in the first wall past its reach, or when it was in one for long
                   far (+ 3.0 (double radius) (double thickest))
                   x0 (max 0 (long (- (double x) far))) x1 (min (dec width) (long (+ (double x) far)))
                   y0 (max 0 (long (- (double y) far))) y1 (min (dec height) (long (+ (double y) far)))]
               (loop [cx x0 cy y0]
                 (cond (< y1 cy) true
                       (< x1 cx) (recur x0 (inc cy))
                       :else     (let [i (+ cx (* width cy))]
                                   (and (= (aget sa i) (aget sb i))
                                        (or (nil? ea) (identical? (aget ea i) (aget eb i)))
                                        (recur (inc cx) cy))))))))))

(defn with-bodies
  "A copy of `row` with `bodies` in it, each [x y half-width] in cells, for a light at [lx ly].
   A body is as broad from every side. One that is all but in the fire throws no shadow, as it
   would take away half of the light."
  ^bytes [^bytes row [lx ly] radius bodies]
  (let [row (aclone row)
        lx  (double lx) ly (double ly) radius (double radius)
        n   (long rays)
        per (/ n (* 2.0 Math/PI))]
    (doseq [[bx by half] bodies]
      (let [dx (- (double bx) lx) dy (- (double by) ly)
            d  (Math/hypot dx dy)]
        (when (and (< 0.45 d) (< d radius))
          (let [mid  (* per (Math/atan2 dy dx))
                wide (* per (Math/asin (min 1.0 (/ (double half) d))))
                dist (long (Math/floor (* 254.0 (/ d radius))))]
            (loop [i (long (Math/ceil (- mid wide 0.5)))]
              (when (<= i (- (+ mid wide) 0.5))
                (let [k (+ 3 (* 4 (Math/floorMod i n)))]
                  (when (< dist (bit-and 255 (aget row k)))
                    (aset row k (unchecked-byte dist))))
                (recur (inc i))))))))
    row))

(def ^:const beside
  "How far to either side of its own direction, in radians, the shader looks for what throws a
   shadow (sim.render.layers.lighting)."
  0.15)

(defn- least
  "For each of `xs`, which go round in a circle, the least of those up to `reach` places away."
  ^ints [^ints xs ^long reach]
  (let [n    (alength xs)
        at   (fn ^long [^long i] (aget xs (Math/floorMod i n)))
        out  (int-array n)
        line (int-array (+ n (* 2 reach)))]       ; places whose numbers go up: the first is the least
    (loop [i (- reach), from 0, to 0]
      (when (< i (+ n reach))
        (let [x    (long (at i))
              from (if (and (< from to) (< (aget line from) (- i (* 2 reach)))) (inc from) from)
              to   (long (loop [to to] (if (and (< from to) (<= x (long (at (aget line (dec to)))))) (recur (dec to)) to)))]
          (aset line to (int i))
          (when (<= reach i) (aset out (- i reach) (int (at (aget line from)))))
          (recur (inc i) from (inc to)))))
    out))

(defn nearest
  "The row that goes with `row`, of a light that reaches `radius` cells: for each direction R G how
   far it is to the nearest wall or body within `beside` of it, B A the same for walls alone, in
   1/256 of a cell, high byte first, rounded down. Closer to the light than that a pixel is in
   nobody's shadow, nor in the soft edge of one."
  ^bytes [^bytes row radius]
  (let [n     (long rays)
        reach (+ 2 (long (Math/ceil (* n (/ (double beside) (* 2.0 Math/PI))))))
        walls (int-array n)
        all   (int-array n)
        step  (/ (* 256.0 (double radius)) 254.0)]
    (dotimes [i n]
      (let [k    (* 4 i)
            wall (bit-or (bit-shift-left (bit-and 255 (aget row k)) 8) (bit-and 255 (aget row (+ k 1))))
            body (bit-and 255 (aget row (+ k 3)))]
        (aset walls i (int wall))
        (aset all i (int (if (= 255 body) wall (min wall (long (* step body))))))))
    (let [^ints all (least all reach) ^ints walls (least walls reach)
          out (byte-array (* 4 n))]
      (dotimes [i n]
        (let [k (* 4 i) a (aget all i) w (aget walls i)]
          (aset out k       (unchecked-byte (bit-shift-right a 8)))
          (aset out (+ k 1) (unchecked-byte (bit-and a 255)))
          (aset out (+ k 2) (unchecked-byte (bit-shift-right w 8)))
          (aset out (+ k 3) (unchecked-byte (bit-and w 255)))))
      out)))

(defn toward
  "What `row` says of direction (dx, dy): {:wall :thick :side? :body}, distances in cells, as the
   shader reads it. For tests."
  [^bytes row radius dx dy]
  (let [i (long (Math/floor (* rays (/ (Math/atan2 dy dx) (* 2.0 Math/PI)))))
        k (* 4 (Math/floorMod i (long rays)))
        b (fn [o] (bit-and 255 (aget row (+ k (long o)))))]
    {:wall  (+ (double (b 0)) (/ (double (b 1)) 256.0))
     :thick (/ (double (bit-shift-right (long (b 2)) 1)) 16.0)
     :side? (odd? (b 2))
     :body  (when (< (long (b 3)) 255) (* (double radius) (/ (double (b 3)) 254.0)))}))
