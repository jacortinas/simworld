(ns sim.render.contact
  "Where the ground is darker because something stands on it: ambient occlusion. PURE.

   Less of the sky reaches the ground beside a wall, and least of all an inner corner. That
   soft dark edge is what tells the eye that the two touch; without it a house is a paper
   cutout on the grass. RimWorld has the same as its edge shadows, for buildings whose def asks
   for them; OURS come by themselves, and furniture has a narrower one.

   ONE RULE, that of the mountains (sim.render.rock, which paints its own edge): blur what
   stands there, and how much of the blur lies on a spot is how dark it is. Beside a straight
   wall that is a half, in an inner corner three quarters, at an outer corner a quarter.
   Nobody has to look for corners. It is done in two ways:

   WALLS AND DOORS fill whole cells and join, so they have to be added up. `cover` says which
   cells they are, and the shader of sim.render.layers.lighting works the blur out for every
   pixel from the four cells nearest to it. So it is as smooth at any zoom, and nothing has to
   be made again but `cover`, when something was built.

   FURNITURE, STACKS OF GOODS AND PEOPLE have any size and mostly stand alone. They get the
   picture of one blurred square (`softness`), pulled in `patches` to where they touch the
   ground (`furniture-box`, `stack-box`, `person-box`), for sim.render.layers.shadows. That is
   measured from their picture (`drawn`), so new ones need no numbers. Plants stand on a point
   and have a round shadow, see sim.render.zsort/shadow-rect."
  (:require
   [sim.defs         :as defs]
   [sim.derived      :as derived]
   [sim.entity       :as entity]
   [sim.fog          :as fog]
   [sim.render.walls :as walls]
   [sim.tile         :as tile]))

(set! *warn-on-reflection* true)

(def ^:const wall-reach
  "How far from a wall the ground is darker, in cells. No more than a half: the shader only
   asks the nearest neighbor on each side."
  0.46)
(def ^:const wall-strength
  "How dark a spot would be that is walled in altogether; beside a straight wall it is half."
  0.84)
(def ^:const box-reach "The same for furniture, which is lower." 0.20)
(def ^:const box-strength "How dark it is at the edge of furniture, and between its legs." 0.36)
(def ^:const ^:private foot-depth
  "How far back a stack of goods reaches on the ground, in tiles, as one sees only its front."
  0.30)
(def ^:const ^:private door-cover
  "A door counts for less than a wall, 0 to 1: it is thinner, and stands open now and then."
  0.7)

;; --- walls and doors ----------------------------------------------------------

(defonce ^:private terrain (atom nil))

(defn- terrain-cover
  "`cover` of the bare map, without what was built on it."
  [{:keys [width tiles] :as grid}]
  (let [fogs   (fog/fogged-cells grid)
        write! (fn [{:keys [^bytes solid ^bytes takes]} i]
                 (let [i (int i) seen? (not (aget fogs i))
                       wall? (and seen? (walls/joins? (:graphic (defs/terrain (nth tiles i)))))]
                   (aset solid i (unchecked-byte (if wall? 255 0)))
                   (aset takes i (unchecked-byte (if (and seen? (not wall?)) 255 0)))))]
    (derived/kept terrain [tiles fogs width (defs/content)]
                  (fn [_]
                    (let [made {:solid (byte-array (count tiles)) :takes (byte-array (count tiles))}]
                      (dotimes [i (count tiles)] (write! made i))
                      made))
                  (fn [{:keys [solid takes]} cells _]
                    (let [made {:solid (aclone ^bytes solid) :takes (aclone ^bytes takes)}]
                      (derived/each-cell cells 0 #(write! made %))
                      made)))))

(defn cover
  "What the shader has to know of every cell, in tile order, as byte arrays:
   :solid  how much of a wall stands there, 0 to 255. Mountain counts for none, as its edge is
           painted with it; nor does a wall that nobody has seen, which this would give away.
   :takes  255 where there is ground to darken, 0 on walls that are terrain. A built wall is
           drawn later, over its own dark. Rock takes it: its corners are round, and grass
           shows in them."
  [world]
  (let [{:keys [width] :as grid}      (:grid world)
        {:keys [^bytes solid takes]} (terrain-cover grid)
        solid (aclone solid)]
    (doseq [b     (entity/buildings world)
            :let  [door? (:portal? b)]
            :when (and (entity/built? b) (or door? (walls/joins? (:graphic b))))
            [x y] (entity/footprint b)
            :when (and (tile/tile-at grid x y) (not (fog/fogged? grid x y)))]
      (aset solid (+ (long x) (* (long width) (long y)))
            (unchecked-byte (if door? (long (* 255.0 door-cover)) 255))))
    {:solid solid :takes takes}))

;; --- furniture ----------------------------------------------------------------

(defn wall?
  "Is `e` a wall or a door, whose shadow is made by the light and not one by one?"
  [e]
  (boolean (and (= :building (:kind e))
                (or (:portal? e) (walls/joins? (:graphic e))))))

(defn box?
  "Is `e` a piece of furniture that sits flat on the floor: any building that is no wall, no
   door and no fire?"
  [e]
  (boolean (and (= :building (:kind e))
                (not (wall? e))
                (not (:flame? (:light (defs/thing (:def e))))))))

(defn- below
  "How much of a blur that reaches one to each side lies below `t`: 0 to 1."
  ^double [^double t]
  (cond (<= t -1.0) 0.0
        (>= t 1.0)  1.0
        (neg? t)    (* 0.5 (+ 1.0 t) (+ 1.0 t))
        :else       (- 1.0 (* 0.5 (- 1.0 t) (- 1.0 t)))))

(defn softness
  "How dark it is at (u, v), each 0 to 1, of the picture of one corner: outside at 0, a full
   reach inside at 1, and the edge of the furniture in the middle. No darker inside than at
   the edge, or it would be black between the legs of a table."
  ^double [^double u ^double v]
  (min 1.0 (* 2.0 (below (- (* 2.0 u) 1.0)) (below (- (* 2.0 v) 1.0)))))

(defn drawn
  "The part of a picture of `w` by `h` pixels that has anything in it, [x0 y0 x1 y1] in
   fractions of it from its top left, or nil; and after that [from to], how wide the lowest
   third of that is: a mushroom stands on its stalk. (alpha x y) is 0 to 255."
  [w h alpha]
  (let [w (long w) h (long h)
        there? (fn [x y] (< 127 (long (alpha x y))))
        row?   (fn [y] (some #(there? % y) (range w)))
        col?   (fn [x ys] (some #(there? x %) ys))
        across (fn [ys] [(/ (double (first (filter #(col? % ys) (range w)))) w)
                         (/ (inc (double (first (filter #(col? % ys) (range (dec w) -1 -1))))) w)])]
    ;; from every side up to the first line with something in it
    (when-let [y0 (first (filter row? (range h)))]
      (let [y1 (first (filter row? (range (dec h) -1 -1)))
            [x0 x1] (across (range y0 (inc (long y1))))]
        [x0 (/ (double y0) h) x1 (/ (inc (double y1)) h)
         (across (range (- (long y1) (quot (- (long y1) (long y0)) 3)) (inc (long y1))))]))))

(defn furniture-box
  "Where furniture `e` is drawn, [x0 y0 x1 y1] in world pixels, y up. `part` is what its
   picture fills of its cells, see `drawn`."
  [e part tile-size grid-height]
  (let [ts       (double tile-size)
        [tx ty]  (:pos e)
        [sw sh]  (:size e [1 1])
        wide     (* ts (double sw))
        high     (* ts (double sh))
        left     (* ts (double tx))
        top      (* ts (- (double grid-height) (double ty)))
        [px0 py0 px1 py1] (or part [0.0 0.0 1.0 1.0])]
    [(+ left (* wide (double px0))) (- top (* high (double py1)))
     (+ left (* wide (double px1))) (- top (* high (double py0)))]))

(defn stack-box
  "Where a stack that is drawn at [x y w h] touches the ground, as in `furniture-box`. One sees
   it from the front, so that is only the foot of the picture."
  [[x y w h] part tile-size]
  (let [[_ py0 _ py1 [from to]] (or part [0.0 0.0 1.0 1.0 [0.0 1.0]])
        x (double x) y (double y) w (double w) h (double h)
        foot (+ y (* h (- 1.0 (double py1))))]
    [(+ x (* w (double from))) foot
     (+ x (* w (double to))) (min (+ foot (* (double foot-depth) (double tile-size)))
                                   (+ y (* h (- 1.0 (double py0)))))]))

(defn person-box
  "The same for somebody whose body is drawn at [x y w h]: their shoes, or all of them if they
   are `lying?`. Shoes stand closer together than shoulders."
  [[x y w h] lying? tile-size]
  (let [x (double x) y (double y) w (double w) h (double h)]
    (if lying?
      [x y (+ x w) (+ y (* 0.5 h))]
      [(+ x (* 0.12 w)) y (+ x (* 0.88 w)) (+ y (* 0.5 (double foot-depth) (double tile-size)))])))

(def ^:const patch-numbers "How many numbers put-patches! writes." 72)

(defn put-patches!
  "Write the shadow round a box [x0 y0 x1 y1] on the ground, in world pixels, to `out`: nine times
   x y w h u0 v0 u1 v1, the picture of `softness` in every corner, turned to it, and its edge
   drawn out in between. A box too small for the whole picture gets less of its inside."
  [^doubles out [x0 y0 x1 y1] tile-size]
  (let [r     (* (double tile-size) (double box-reach))
        line  (double-array 24)
        ;; along one axis three times: from, to, texture-from, texture-to
        along (fn [^long at a b]
                (let [a (double a) b (double b)
                      in  (min r (* 0.5 (- b a)))
                      far (+ 0.5 (* 0.5 (/ in r)))]
                  (aset line at (- a r))         (aset line (+ at 1) (+ a in)) (aset line (+ at 3) far)
                  (aset line (+ at 4) (+ a in))  (aset line (+ at 5) (- b in)) (aset line (+ at 6) far) (aset line (+ at 7) far)
                  (aset line (+ at 8) (- b in))  (aset line (+ at 9) (+ b r))  (aset line (+ at 10) far)))]
    (along 0 x0 x1)
    (along 12 y0 y1)
    (dotimes [row 3]
      (dotimes [col 3]
        (let [k (* 8 (+ col (* 3 row))) x (* 4 col) y (+ 12 (* 4 row))]
          (aset out k       (aget line x))
          (aset out (+ k 1) (aget line y))
          (aset out (+ k 2) (- (aget line (+ x 1)) (aget line x)))
          (aset out (+ k 3) (- (aget line (+ y 1)) (aget line y)))
          (aset out (+ k 4) (aget line (+ x 2)))
          (aset out (+ k 5) (aget line (+ y 2)))
          (aset out (+ k 6) (aget line (+ x 3)))
          (aset out (+ k 7) (aget line (+ y 3))))))
    out))

(defn patches
  "The same as nine [x y w h u0 v0 u1 v1]."
  [box tile-size]
  (mapv vec (partition 8 (put-patches! (double-array patch-numbers) box tile-size))))
