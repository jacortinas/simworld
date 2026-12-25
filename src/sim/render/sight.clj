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
   Directions go from 0 to a full turn; the map's y grows downwards, so they turn clockwise.")

(set! *warn-on-reflection* true)

(def ^:const rays 1024)
(def ^:const ^:private thickest 7.5)      ; cells; further in no light gets anyway
(def ^:const nothing 250.0)               ; the distance to a wall when there is none

(def ^:private ^"[D" cosines (double-array (map #(Math/cos (/ (* 2.0 Math/PI (+ 0.5 (double %))) rays)) (range rays))))
(def ^:private ^"[D" sines   (double-array (map #(Math/sin (/ (* 2.0 Math/PI (+ 0.5 (double %))) rays)) (range rays))))

(defn walls
  "The row of a light at [x y] (in cells, with fractions) that reaches `radius` cells, with no
   bodies in it. `stops` is a flag for every cell of the map, `width` to a line. The cell the
   light is in stops nothing, or a torch in a doorway would go out."
  ^bytes [^booleans stops width [x y] radius]
  (let [width  (long width)
        height (quot (alength stops) width)
        x      (double x)
        y      (double y)
        far    (+ 1.0 (double radius))
        row    (byte-array (* 4 (long rays)))
        ^doubles cs cosines
        ^doubles sn sines]
    (dotimes [i rays]
      (let [dx (aget cs i)
            dy (aget sn i)
            sx (if (pos? dx) 1 -1)
            sy (if (pos? dy) 1 -1)
            ;; how far along the ray it is from one line of the grid to the next
            step-x (Math/abs (/ 1.0 dx))
            step-y (Math/abs (/ 1.0 dy))
            cx (long (Math/floor x))
            cy (long (Math/floor y))]
        (loop [cx cx, cy cy
               to-x (* step-x (if (pos? sx) (- (+ cx 1.0) x) (- x cx)))
               to-y (* step-y (if (pos? sy) (- (+ cy 1.0) y) (- y cy)))
               enter -1.0, side 0]
          (let [across? (< to-x to-y)
                t       (if across? to-x to-y)
                cx      (if across? (+ cx sx) cx)
                cy      (if across? cy (+ cy sy))
                on-map? (and (<= 0 cx) (< cx width) (<= 0 cy) (< cy height))
                wall?   (and on-map? (aget stops (+ cx (* cy width))))
                inside? (<= 0.0 enter)]
            (cond
              ;; out of the wall again, or so deep in that it does not matter
              (and inside? (or (not wall?) (< thickest (- t enter))))
              (let [d (long (* 256.0 enter))
                    k (* 4 i)]
                (aset row k       (unchecked-byte (bit-shift-right d 8)))
                (aset row (+ k 1) (unchecked-byte (bit-and d 255)))
                (aset row (+ k 2) (unchecked-byte (bit-or (bit-shift-left (long (* 16.0 (min (double thickest) (- t enter)))) 1) side)))
                (aset row (+ k 3) (unchecked-byte 255)))

              (and (not inside?) (or (< far t) (not on-map?)))
              (let [k (* 4 i)]
                (aset row k       (unchecked-byte (long nothing)))
                (aset row (+ k 3) (unchecked-byte 255)))

              :else
              (recur cx cy
                     (if across? (+ to-x step-x) to-x)
                     (if across? to-y (+ to-y step-y))
                     (if (and wall? (not inside?)) t enter)
                     (if (and wall? (not inside?)) (if across? 1 0) side)))))))
    row))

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
