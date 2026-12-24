(ns sim.render.rock
  "PURE pixels of living mountain rock: sloped, broken outlines instead of a
   staircase of square cells.

   THE IDEA. Blur the map's rock / not-rock squares and call everything above a
   threshold rock. Outer corners round off, inner corners fill in and a staircase
   becomes a slope, all from one rule. The same field read a little further south
   says where the top of the rock ends and its front face begins.

   Every pixel is a function of its position on the map, the seed and the cells
   around it, so neighbouring cells always meet and no two stretches repeat. A cell
   reads two cells out (its fog asks one further than its rock), which is what
   sim.render.terrain-cache/dirty-rects allows for.

   Units are sim.art.ink's: 128 per tile, y down. The colors are its shading rule."
  (:require
   [sim.art.ink :as ink]
   [sim.fog     :as fog]
   [sim.tile    :as tile]))

(set! *warn-on-reflection* true)

(def ^:const ^:private blur
  "Reach of the blur. blur + face-height must stay within 128, or a pixel would
   depend on rock two cells away."
  84.0)
(def ^:const ^:private face-height 42.0)
(def ^:const ^:private threshold 0.55)   ; above a half, so a straight edge sits just inside its cell
(def ^:const ^:private steepness 90.0)   ; turns blur value into units, near an edge
(def ^:const ^:private slab-size 84.0)

;; --- noise over map units -----------------------------------------------------

(defn- hash01
  "0..1 for a lattice point."
  ^double [^long seed ^long x ^long y ^long salt]
  (let [h (unchecked-add (unchecked-add (unchecked-multiply x 73856093) (unchecked-multiply y 19349663))
                         (unchecked-add seed (unchecked-multiply salt 83492791)))
        h (unchecked-multiply (bit-xor h (unsigned-bit-shift-right h 31)) -7046029254386353131)
        h (unchecked-multiply (bit-xor h (unsigned-bit-shift-right h 29)) -4658895280553007687)]
    (/ (double (bit-and (bit-xor h (unsigned-bit-shift-right h 32)) 0xffffff)) 16777216.0)))

(defn- noise
  "Smooth noise, -1..1, with features one unit of (x, y) apart."
  ^double [^long seed ^double x ^double y ^long salt]
  (let [ix (long (Math/floor x)) iy (long (Math/floor y))
        fx (- x ix) fy (- y iy)
        fx (* fx fx (- 3.0 (* 2.0 fx))) fy (* fy fy (- 3.0 (* 2.0 fy)))
        a (hash01 seed ix iy salt)       b (hash01 seed (inc ix) iy salt)
        c (hash01 seed ix (inc iy) salt) d (hash01 seed (inc ix) (inc iy) salt)
        t (+ a (* fx (- b a))) u (+ c (* fx (- d c)))]
    (- (* 2.0 (+ t (* fy (- u t)))) 1.0)))

(defn- slab
  "Boulders pressed together. Writes [distance to the nearest crack, the boulder's
   own 0..1 number] for the point (x, y), in slabs, into `out`."
  [^long seed ^double x ^double y ^doubles out]
  (let [ix (long (Math/floor x)) iy (long (Math/floor y))]
    (loop [k 0 near 1e9 next-near 1e9 id 0.0]
      (if (= k 9)
        (do (aset out 0 (- (Math/sqrt next-near) (Math/sqrt near)))
            (aset out 1 id))
        (let [cx (+ ix (dec (rem k 3))) cy (+ iy (dec (quot k 3)))
              dx (- (+ cx 0.12 (* 0.76 (hash01 seed cx cy 11))) x)
              dy (- (+ cy 0.12 (* 0.76 (hash01 seed cx cy 12))) y)
              d  (+ (* dx dx) (* dy dy))]
          (if (< d near)
            (recur (inc k) d near (hash01 seed cx cy 13))
            (recur (inc k) near (min d next-near) id)))))))

;; --- the blurred map -----------------------------------------------------------

(defn- below
  "How much of the blur, centered on 0, lies below `d`: 0 to 1."
  ^double [^double d]
  (let [t (/ d blur)]
    (cond (<= t -1.0) 0.0
          (>= t 1.0)  1.0
          (neg? t)    (* 0.5 (+ 1.0 t) (+ 1.0 t))
          :else       (- 1.0 (* 0.5 (- 1.0 t) (- 1.0 t))))))

(defn- around
  "1.0 / 0.0 for each of the 3x3 cells around (x, y) that `pred` accepts. Past the
   edge of the map the border cell simply continues."
  ^doubles [grid x y pred]
  (let [w (long (:width grid)) h (long (:height grid)) x (long x) y (long y)]
    (double-array (for [dy [-1 0 1] dx [-1 0 1]]
                    (if (pred (max 0 (min (dec w) (+ x (long dx)))) (max 0 (min (dec h) (+ y (long dy))))) 1.0 0.0)))))

(defn- field
  "The blurred 3x3 `cells` at (u, v), units from the middle cell's top left."
  ^double [^doubles cells ^double u ^double v]
  (let [l (below (- u)) r (- 1.0 (below (- 128.0 u))) m (- 1.0 l r)
        t (below (- v)) b (- 1.0 (below (- 128.0 v))) c (- 1.0 t b)]
    (+ (* t (+ (* l (aget cells 0)) (* m (aget cells 1)) (* r (aget cells 2))))
       (* c (+ (* l (aget cells 3)) (* m (aget cells 4)) (* r (aget cells 5))))
       (* b (+ (* l (aget cells 6)) (* m (aget cells 7)) (* r (aget cells 8)))))))

;; --- color ---------------------------------------------------------------------

(def fog-rgb
  "Buried rock: dark enough to say unexplored, light enough to read as solid mass."
  [34 32 34])
(def ^:private ^"[D" rock-c  (double-array [114 109 110]))
(def ^:private ^"[D" face-c  (double-array [38 32 42]))
(def ^:private ^"[D" fog-c   (double-array fog-rgb))
(def ^:private ^"[D" glow-c  (double-array ink/glow))
(def ^:private ^"[D" shade-c (double-array ink/shade))
(def ^:private ^"[D" ink-c   (double-array ink/ink))

(defn- clamp01 ^double [^double v] (cond (< v 0.0) 0.0 (> v 1.0) 1.0 :else v))
(defn- toward "Blend the rgb in `c` toward `rgb` by `t`." [^doubles c ^doubles rgb ^double t]
  (aset c 0 (+ (aget c 0) (* t (- (aget rgb 0) (aget c 0)))))
  (aset c 1 (+ (aget c 1) (* t (- (aget rgb 1) (aget c 1)))))
  (aset c 2 (+ (aget c 2) (* t (- (aget rgb 2) (aget c 2))))))

;; The painting steps, each darkening or lightening the color in `c`. Small functions
;; on purpose: a map is baked once, cold, and the JVM compiles small ones sooner.

(defn- paint-slabs!
  "Bent slabs with cracks that come and go: even ones look paved."
  [seed wx wy rag ^doubles c ^doubles cell]
  (let [seed (long seed) wx (double wx) wy (double wy) rag (double rag)]
    (slab seed (+ (/ wx slab-size) (* 0.026 rag)) (+ (/ wy (* 0.8 slab-size)) (* 0.03 rag)) cell)
    (toward c glow-c (* 0.10 (aget cell 1)))
    (when (< (aget cell 0) 0.07)
      (toward c shade-c (* 0.38 (- 1.0 (/ (aget cell 0) 0.07))
                           (clamp01 (+ 0.35 (* 1.6 (noise seed (/ wx 60.0) (/ wy 60.0) 3)))))))
    (toward c shade-c (* 0.10 (clamp01 (noise seed (/ wx 30.0) (/ wy 22.0) 4))))))

(defn- paint-edge!
  "Light on edges facing up and left, shade on those facing right; `in` units inside."
  [rocks u v in ^doubles c]
  (let [u (double u) v (double v) in (double in)
        gx (- (field rocks (+ u 4.0) v) (field rocks (- u 4.0) v))
        gy (- (field rocks u (+ v 4.0)) (field rocks u (- v 4.0)))
        s  (/ (+ gx gy) (+ 1e-6 (* 1.4142 (Math/sqrt (+ (* gx gx) (* gy gy))))))
        t  (clamp01 (- 1.0 (/ (- in 5.0) 13.0)))]
    (if (pos? s) (toward c glow-c (* 0.30 s t)) (toward c shade-c (* -0.34 s t)))))

(defn- paint-face!
  "The front of the rock, `t` of the way opaque: darker, and cracked downward."
  [seed wx wy t ^doubles c ^doubles cell]
  (slab (inc (long seed)) (/ (double wx) 30.0) (/ (double wy) 110.0) cell)
  (toward c face-c (* (double t) (+ 0.52 (* 0.10 (aget cell 1))
                                    (* 0.22 (clamp01 (- 1.0 (/ (aget cell 0) 0.12))))))))

(defn- pack "RGBA8888 of the rock color `c` at opacity `body` over a shadow at `under`."
  ^long [^doubles c ^double body ^double under]
  (let [a  (+ body under)
        r  (Math/round (/ (+ (* body (aget c 0)) (* under (aget shade-c 0))) a))
        g  (Math/round (/ (+ (* body (aget c 1)) (* under (aget shade-c 1))) a))
        b  (Math/round (/ (+ (* body (aget c 2)) (* under (aget shade-c 2))) a))]
    (bit-or (bit-shift-left r 24) (bit-shift-left g 16) (bit-shift-left b 8) (Math/round (* 255.0 a)))))

(defn- pixel
  "The RGBA8888 pixel `step` units wide at (u, v) of the cell whose corner is at map
   units (ox, oy). `c` and `cell` are scratch."
  [seed rocks fogs ox oy u v step ^doubles c ^doubles cell]
  (let [seed (long seed) u (double u) v (double v) step (double step)
        wx   (+ (double ox) u) wy (+ (double oy) v)
        rag  (+ (* 7.0 (noise seed (/ wx 46.0) (/ wy 46.0) 1))
                (* 3.5 (noise seed (/ wx 17.0) (/ wy 17.0) 2)))
        ;; units inside the outline (negative outside), and inside the top's rim
        in     (+ rag (* steepness (- (field rocks u v) threshold)))
        body   (clamp01 (+ 0.5 (/ in step)))
        shadow (* 0.42 (clamp01 (+ 1.0 (/ in 26.0))))]
    (when (pos? body)
      (let [rim  (+ (* 0.6 rag) (* steepness (- (field rocks u (+ v face-height)) threshold)))
            face (clamp01 (- 0.5 (/ rim step)))
            f    (+ (field fogs u v) (* 0.008 rag))]
        (System/arraycopy rock-c 0 c 0 3)
        (paint-slabs! seed wx wy rag c cell)
        (when (< in 20.0) (paint-edge! rocks u v in c))
        (when (pos? face) (paint-face! seed wx wy face c cell))
        (when (< (- step) rim (+ 2.0 step)) (toward c glow-c 0.24))
        (toward c ink-c (* 0.92 (clamp01 (- 1.0 (/ (- in 4.0) step)))))
        ;; the dark inside: a dim border, then black well before the buried cell itself
        (toward c fog-c (max (* 0.45 (clamp01 (/ f 0.14))) (clamp01 (/ (- f 0.11) 0.05))))))
    (if (pos? (+ body shadow)) (pack c body (* shadow (- 1.0 body))) 0)))

(defn- rock?
  "Rock, as far as the colony can tell: a cave nobody has broken into must not show in the
   shape of the rock around it."
  [grid x y]
  (or (tile/opaque? (tile/tile-at grid x y)) (fog/fogged? grid x y)))

(defn shows?
  "Could any pixel of cell (x, y) show rock or its shadow? Hidden cells do not: the
   fog layer fills them."
  [grid x y]
  (and (not (fog/fogged? grid x y))
       (boolean (some #(= 1.0 %) (around grid x y #(rock? grid %1 %2))))))

(defn cell-pixels
  "Cell (x, y) as n*n RGBA8888 ints, row by row from the top. Clear where the ground
   shows, a soft shadow just outside the rock."
  ^ints [grid seed x y n]
  (let [n     (long n)
        rocks (around grid x y #(rock? grid %1 %2))
        fogs  (around grid x y #(fog/fogged? grid %1 %2))
        ox    (* 128.0 (long x)) oy (* 128.0 (long y))
        step  (/ 128.0 n)
        out   (int-array (* n n))
        c     (double-array 3)
        cell  (double-array 2)]
    (dotimes [i (* n n)]
      (aset out i (unchecked-int (long (pixel seed rocks fogs ox oy
                                              (* step (+ 0.5 (rem i n))) (* step (+ 0.5 (quot i n)))
                                              step c cell)))))
    out))
