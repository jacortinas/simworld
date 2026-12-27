(ns sim.render.rock
  "PURE pixels of living mountain rock: sloped, broken outlines instead of a
   staircase of square cells.

   THE IDEA. Blur the map's rock / not-rock squares and call everything above a
   threshold rock. Outer corners round off, inner corners fill in and a staircase
   becomes a slope, all from one rule. The same field read a little further south
   says where the top of the rock ends and its front face begins.

   Light has to end where the rock does and not at the side of a cell, or its shadow comes
   loose from it: `outline` is the same edge, for sim.render.sight.

   Every pixel is a function of its position on the map, the seed and the cells
   around it, so neighbouring cells always meet and no two stretches repeat. A cell
   reads two cells out (its fog asks one further than its rock), which is what
   sim.render.terrain-cache/dirty-rects allows for.

   Units are sim.art.ink's: 128 per tile, y down. The colors are its shading rule."
  (:require
   [sim.art.ink :as ink]
   [sim.defs    :as defs]
   [sim.derived :as derived]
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

(defn- field
  "The blurred 3x3 `cells` at (u, v), units from the middle cell's top left."
  ^double [^doubles cells ^double u ^double v]
  (let [l (below (- u)) r (- 1.0 (below (- 128.0 u))) m (- 1.0 l r)
        t (below (- v)) b (- 1.0 (below (- 128.0 v))) c (- 1.0 t b)]
    (+ (* t (+ (* l (aget cells 0)) (* m (aget cells 1)) (* r (aget cells 2))))
       (* c (+ (* l (aget cells 3)) (* m (aget cells 4)) (* r (aget cells 5))))
       (* b (+ (* l (aget cells 6)) (* m (aget cells 7)) (* r (aget cells 8)))))))

;; --- the edge -----------------------------------------------------------------

(defn- ragged
  "How far the edge strays at a point of the map, in units."
  ^double [^long seed ^double wx ^double wy]
  (+ (* 7.0 (noise seed (/ wx 46.0) (/ wy 46.0) 1))
     (* 3.5 (noise seed (/ wx 17.0) (/ wy 17.0) 2))))

(defn- inside
  "Units inside the outline, negative outside of it, at (u, v) of the middle one of `rocks`."
  ^double [^doubles rocks ^double u ^double v ^double rag]
  (+ rag (* steepness (- (field rocks u v) threshold))))

;; --- color ---------------------------------------------------------------------

(def fog-rgb
  "Buried rock: dark enough to say unexplored, light enough to read as solid mass."
  [34 32 34])
(def ^:private afar-rgb
  "The same from afar. A third of what is seen can be buried rock then, and if it were as dark as close
   up, the whole map would seem to get darker on the way out."
  [76 73 79])
(defn unseen-rgb
  "The color of what nobody has seen, 0 to 255 each, from `afar`, 0 to 1 (sim.render.detail)."
  [afar]
  (mapv #(+ (double %1) (* (double afar) (- (double %2) (double %1)))) fog-rgb afar-rgb))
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
        rag  (ragged seed wx wy)
        ;; units inside the outline (negative outside), and inside the top's rim
        in     (inside rocks u v rag)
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

(defonce ^:private rocks-cache (atom nil))

(defn- rock-cells
  "For every cell, in tile order: is it rock, as far as the colony can tell? A cave nobody has
   broken into must not show in the shape of the rock around it."
  ^booleans [{:keys [width tiles] :as grid}]
  (let [fogs   (fog/fogged-cells grid)
        write! (fn [^booleans out i] (let [i (int i)] (aset out i (boolean (or (aget fogs i) (tile/opaque? (nth tiles i)))))))]
    (derived/kept rocks-cache [tiles fogs width (defs/content)]
                  (fn [_] (let [out (boolean-array (count tiles))] (dotimes [i (alength out)] (write! out i)) out))
                  (fn [^booleans old cells _]
                    (let [out (aclone old)]
                      (derived/each-cell cells 0 #(write! out %))
                      (derived/or-same old out))))))

(defn- flags-around
  "1.0 / 0.0 for the flags `cells` of the 3x3 cells around (x, y). Past the edge of the map the
   border cell simply continues."
  ^doubles [{:keys [width height]} ^booleans cells x y]
  (let [w (long width) h (long height) x (long x) y (long y)
        out (double-array 9)]
    (dotimes [k 9]
      (let [cx (max 0 (min (dec w) (+ x (dec (rem k 3)))))
            cy (max 0 (min (dec h) (+ y (dec (quot k 3)))))]
        (when (aget cells (+ cx (* w cy))) (aset out k 1.0))))
    out))

(defn shows?
  "Could any pixel of cell (x, y) show rock or its shadow? Hidden cells do not: the
   fog layer fills them."
  [grid x y]
  (and (not (fog/fogged? grid x y))
       (boolean (some #(= 1.0 %) (flags-around grid (rock-cells grid) x y)))))

(defn cell-pixels
  "Cell (x, y) as n*n RGBA8888 ints, row by row from the top. Clear where the ground
   shows, a soft shadow just outside the rock."
  ^ints [grid seed x y n]
  (let [n     (long n)
        rocks (flags-around grid (rock-cells grid) x y)
        fogs  (flags-around grid (fog/fogged-cells grid) x y)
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

;; --- the edge, for the light ---------------------------------------------------

(def ^:const edge-steps "Samples of the edge along one side of a cell." 8)

(defn- edge
  "`inside` over cell (x, y), (edge-steps + 1) squared samples, row by row from the top and with
   both borders in it."
  ^floats [grid seed x y ^doubles rocks]
  (let [n    (inc (long edge-steps))
        step (/ 128.0 (double edge-steps))
        ox   (* 128.0 (long x)) oy (* 128.0 (long y))
        seed (long seed)
        out  (float-array (* n n))]
    (dotimes [i (* n n)]
      (let [u (* step (rem i n)) v (* step (quot i n))]
        (aset out i (float (inside rocks u v (ragged seed (+ ox u) (+ oy v)))))))
    out))

(defn- mixed? [^doubles rocks]
  (let [sum (areduce rocks i s 0.0 (+ s (aget rocks i)))] (< 0.0 sum 9.0)))

(defonce ^:private outlines (atom nil))

(defn outline
  "Where the rock ends, for the whole map in tile order: {:rocks :edges}. A flag for every cell
   that is rock (or hidden), and for every cell that the edge may run through its samples,
   above 0 in the rock; nil for the others, which are all rock or have none. When cells were
   dug away only those around them are made again."
  [{:keys [width height] :as grid} seed]
  (let [w      (long width) h (long height)
        rocks  (rock-cells grid)
        write! (fn [^objects edges i]
                 (let [i (long i) x (rem i w) y (quot i w)
                       by (flags-around grid rocks x y)]
                   (aset edges i (when (mixed? by) (edge grid seed x y by)))))]
    (derived/kept outlines [rocks (long seed) w h]
                  (fn [_]
                    (let [edges (object-array (* w h))]
                      (dotimes [i (* w h)] (write! edges i))
                      {:rocks rocks :edges edges}))
                  (fn [{:keys [edges]} cells _]
                    (let [edges (aclone ^objects edges)]
                      (derived/each-cell (derived/round cells w h) 0 #(write! edges %))
                      {:rocks rocks :edges edges})))))
