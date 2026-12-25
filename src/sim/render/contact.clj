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

   FURNITURE has any size and mostly stands alone. It gets the picture of one blurred square
   (`softness`), pulled to the size it is drawn at in `patches`, for sim.render.layers.shadows.
   That size is measured from its picture (`drawn`), so new furniture needs no numbers."
  (:require
   [sim.defs         :as defs]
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
(def ^:const ^:private door-cover
  "A door counts for less than a wall, 0 to 1: it is thinner, and stands open now and then."
  0.7)

;; --- walls and doors ----------------------------------------------------------

(defn- terrain-cover
  "`cover` of the bare map, without what was built on it."
  [{:keys [width height] :as grid}]
  (let [w     (long width)
        n     (* w (long height))
        solid (byte-array n)
        takes (byte-array n)]
    (dotimes [i n]
      (let [x (rem i w) y (quot i w)]
        (when-not (fog/fogged? grid x y)
          (aset (if (walls/joins? (:graphic (defs/terrain (tile/tile-at grid x y)))) solid takes)
                i (unchecked-byte 255)))))
    {:solid solid :takes takes}))

(defonce ^:private terrain (atom nil))   ; {:grid :cover}: a wall more leaves the map as it was

(defn- terrain-cover-of [grid]
  (:cover (if (identical? grid (:grid @terrain))
            @terrain
            (reset! terrain {:grid grid :cover (terrain-cover grid)}))))

(defn cover
  "What the shader has to know of every cell, in tile order, as byte arrays:
   :solid  how much of a wall stands there, 0 to 255. Mountain counts for none, as its edge is
           painted with it; nor does a wall that nobody has seen, which this would give away.
   :takes  255 where there is ground to darken, 0 on walls that are terrain. A built wall is
           drawn later, over its own dark. Rock takes it: its corners are round, and grass
           shows in them."
  [world]
  (let [{:keys [width] :as grid}      (:grid world)
        {:keys [^bytes solid takes]} (terrain-cover-of grid)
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

(defn box?
  "Is `e` a piece of furniture that sits flat on the floor: any building that is no wall, no
   door and no fire?"
  [e]
  (boolean (and (= :building (:kind e))
                (not (:portal? e))
                (not (walls/joins? (:graphic e)))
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
   fractions of it from its top left, or nil. (alpha x y) is 0 to 255."
  [w h alpha]
  (let [w (long w) h (long h)
        [x0 y0 x1 y1] (reduce (fn [[x0 y0 x1 y1] [x y]] [(min (long x0) (long x)) (min (long y0) (long y))
                                                         (max (long x1) (inc (long x))) (max (long y1) (inc (long y)))])
                              [w h 0 0]
                              (for [y (range h) x (range w) :when (< 127 (long (alpha x y)))] [x y]))]
    (when (< (long x0) (long x1))
      [(/ (double x0) w) (/ (double y0) h) (/ (double x1) w) (/ (double y1) h)])))

(defn patches
  "The shadow of furniture `e`, in world pixels: nine [x y w h u0 v0 u1 v1], the picture of
   `softness` in every corner, turned to it, and its edge drawn out in between. `part` is what
   its picture fills of its cells, see `drawn`."
  [e part tile-size grid-height]
  (let [ts       (double tile-size)
        [tx ty]  (:pos e)
        [sw sh]  (:size e [1 1])
        r        (* ts (double box-reach))
        wide     (* ts (double sw))
        high     (* ts (double sh))
        left     (* ts (double tx))
        top      (* ts (- (double grid-height) (double ty)))
        [px0 py0 px1 py1] (or part [0.0 0.0 1.0 1.0])
        x0       (+ left (* wide (double px0)))
        x1       (+ left (* wide (double px1)))
        y0       (- top (* high (double py1)))
        y1       (- top (* high (double py0)))
        ;; along one axis: [from to texture-from texture-to]
        along    (fn [a b] (let [a (double a) b (double b)]
                             [[(- a r) (+ a r) 0.0 1.0] [(+ a r) (- b r) 1.0 1.0] [(- b r) (+ b r) 1.0 0.0]]))]
    (for [[ya yb va vb] (along y0 y1)
          [xa xb ua ub] (along x0 x1)]
      [xa ya (- (double xb) (double xa)) (- (double yb) (double ya)) ua va ub vb])))
