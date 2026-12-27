(ns sim.render.zsort
  "Depth sorting for the ONE standing-object pass: who is a standing object, and
   in what order they draw.

   Before this ns the world drew in a FIXED layer stack (flora, then items, then
   buildings, then pawns), which is only correct while every sprite is exactly one
   tile: the moment art grows taller than its cell (a 1x2 sunflower), a layered
   plant draws over a pawn standing in FRONT of it. The rule here is uniform
   instead: screen depth decides, always. Entities are sorted by their drawn
   screen row, far to near, and blitted in that order.

   Membership is deliberately narrow. A PAWN, a plant and a BUILT structure are
   objects with a silhouette, so they occlude each other. A ground item LIES on
   the floor with nothing to occlude (sorting it would let a pawn's feet vanish
   behind a berry) and a BLUEPRINT is a designation, a UI affordance over the
   world that must stay legible under a pawn standing on it. Those two keep their
   own flat layers, below and above the sorted pass respectively. Content can
   opt a thing-def in with :standing? true (a barrel, a sculpture) without
   touching this code. A stack that lies in a bush is drawn once more over it, or nobody
   would find it there.

   Pure, like sim.render.interp and sim.render.cull: no GL, headless-tested. The
   layer (sim.render.layers.standing) is the dumb walker over what this returns,
   and the shadow sub-pass consumes the SAME vector, so the sort happens once per
   frame and feeds two passes."
  (:require
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.health        :as health]
   [sim.render.blocks :as blocks]
   [sim.render.crowd  :as crowd]
   [sim.render.graphic :as graphic]
   [sim.render.interp :as interp])
  (:import
   (java.util ArrayList Arrays)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(defn standing?
  "Is `e` a standing object (a body in the depth sort) rather than a flat
   ground/overlay thing? Pawns and flora always; a building only once BUILT (a
   blueprint is a designation); anything else only by the :standing? content
   opt-in. A carried item (:pos nil) is never standing: it has no map position to
   sort by. Reads :kind off the instance (entity/template-keys copies it), so no
   defs lookup is needed on the per-frame path."
  [e]
  (boolean
   (and (:pos e)
        (case (:kind e)
          (:pawn :tree) true
          :building     (entity/built? e)
          (:standing? e)))))

(defn- key-at
  ^long [y above id]
  (+ (bit-shift-left (+ (* 2 (long (* 4096.0 (double y)))) (long above)) 32) (long id)))

(defn sort-key
  "The place of `e` in the order of drawing, as one number: how far down the map it is drawn, then
   layer, then id. Ascending is far to near.

   Within a row, plants and the buildings one can walk onto (a bed, a door) draw before
   everything else, so that whoever is on them shows.

   Depth comes from interp/interp-cell, in 4096ths of a cell, so a gliding pawn re-sorts smoothly
   mid-step instead of popping at the cell boundary, and an oversized sprite still sorts at its
   BASE cell (a pawn one row in front of a sunflower correctly draws over its stem).

   The id tie-break is load-bearing: two entities on the same row would otherwise
   take their order from wherever they were found and could swap frame
   to frame, which reads as z-fighting."
  ^long [e]
  (key-at (nth (interp/interp-cell e) 1)
          (case (:kind e)
            :tree     0
            :building (if (:blocks-path? e) 1 0)
            1)
          (:id e)))

(deftype ^:private Placed [^long key e]
  Comparable
  (compareTo [_ other] (Long/compare key (.-key ^Placed other))))

(defn far-to-near
  "The entities in the list `found`, each of them alone or as a Placed, in the order in which they
   are drawn."
  [^ArrayList found]
  (let [n       (.size found)
        ordered (object-array n)]
    (dotimes [i n] (let [e (.get found i)] (aset ordered i (if (instance? Placed e) e (Placed. (sort-key e) e)))))
    (Arrays/sort ordered)
    (mapv (fn [^Placed p] (.-e p)) ordered)))

(defn expand-bounds
  "Inclusive tile bounds grown by `n` cells on every side. NOT clamped to the
   grid: callers only use it as a membership test, and clamping would defeat the
   margin at exactly the map edges where it matters."
  [[x0 y0 x1 y1] n]
  (let [n (long n)]
    [(- (long x0) n) (- (long y0) n) (+ (long x1) n) (+ (long y1) n)]))

(defn- add-still!
  "Add to `found` what stands within the cells `b` and is on a shelf, for which (wanted? e) holds."
  [^ArrayList found world b wanted?]
  (let [index (blocks/of world)
        add!  (fn [e] (when (and (standing? e) (wanted? e)) (.add found e)))]
    (blocks/each-on index :trees b
                    (fn [t]
                      (add! t)
                      (when (and (wanted? t) (:standable? (defs/thing (:def t))))
                        (run! #(.add found %) (entity/items-at world (:pos t))))))
    (blocks/each-on index :buildings b add!)
    (blocks/each-on index :upright b add!)))

(defn standing-entities
  "The culled, depth-sorted vector of standing entities for this frame. `bounds`
   is the cull rect from sim.render.cull; membership is tested against it grown by
   blocks/reach so oversized sprites anchored just off-screen still draw.

   Looks only at the blocks in view (sim.render.blocks) and at the people, not at the world.
   Computed ONCE per frame in the play screen and handed to both the shadow and
   body passes.

   `wanted?`, if given, says which of them. Far away what stands still comes from a picture
   (sim.render.scenery), and only what moves is drawn one by one."
  ([world bounds] (standing-entities world bounds any?))
  ([world bounds wanted?]
   (let [[x0 y0 x1 y1 :as b] (expand-bounds bounds blocks/reach)
         x0     (long x0) y0 (long y0) x1 (long x1) y1 (long y1)
         found  (ArrayList.)
         people (crowd/all (crowd/of world))]
     (dotimes [i (alength people)]
       (let [^Person p (aget people i) e (.-e p) pos (:pos e) x (long (nth pos 0)) y (long (nth pos 1))]
         (when (and (<= x0 x x1) (<= y0 y y1) (wanted? e))
           (.add found (Placed. (key-at (.-y p) 1 (.-id p)) e)))))
     (add-still! found world b wanted?)
     (far-to-near found))))

(defn still-entities
  "The same without the people."
  [world bounds wanted?]
  (let [found (ArrayList.)]
    (add-still! found world (expand-bounds bounds blocks/reach) wanted?)
    (far-to-near found)))

;; ---------------------------------------------------------------------------
;; Blob shadows. The shape math is pure and lives here (next to the sort that
;; feeds it) so sim.render.layers.shadows stays a dumb walker: one texture, one
;; quad per entity, one flush.
;; ---------------------------------------------------------------------------

(def ^:const shadow-width
  "Shadow width as a fraction of a tile, for a 1-wide sprite. Narrower than the
   cell so neighbouring shadows never merge into a continuous band."
  0.72)

(def ^:const shadow-height
  "Shadow height as a fraction of a tile. Much flatter than it is wide: a blob
   shadow reads as ground contact only when the ellipse looks like a top-down
   view of a puddle, not a circle."
  0.30)

(defn- foot
  "How far up its cell, in tiles, `e` touches the ground. The MIDDLE of the shadow lies here,
   or it hangs behind the trunk. Pictures leave a small margin under a trunk or a shoe; one of
   several stalks, some further back, says where their middle is with :foot in its graphic.
   Whoever lies down does so across the middle of the cell."
  ^double [e graphic]
  (double (if (and (= :pawn (:kind e)) (or (:carried-by e) (health/lying? e)))
            0.2
            (:foot graphic 0.05))))

(defn size
  "How large `e` is drawn, 1.0 being its whole picture: plants differ a little by their cell,
   and a young one is small, from the graphic's :sprout-size up."
  ^double [e]
  (if (= :tree (:kind e))
    (let [[x y]  (:pos e)
          jitter (+ 0.86 (* 0.02 (rem (quot (graphic/cell-seed x y) 64) 8)))        ; 0.86 .. 1.00
          growth (min 1.0 (double (:growth e 1.0)))
          sprout (double (:sprout-size (defs/graphic (:graphic e)) 0.35))]
      (* jitter (+ sprout (* (- 1.0 sprout) growth))))
    1.0))

(defn shadow-rect
  "World-pixel [x y w h] of `e`'s blob shadow, its middle where the drawn foot meets the
   ground. It is as large as `e` is drawn, and scales with the graphic's :draw-size width, so a
   2-wide plant casts a 2-wide shadow while its HEIGHT (which grows upward, away from the
   ground) never widens the blob. Follows a glider, since the anchor comes from
   interp/draw-pos."
  [e tile-size grid-height]
  (let [ts      (double tile-size)
        [px py] (interp/draw-pos e tile-size grid-height)
        gr      (defs/graphic (:graphic e))
        [sw _]  (:draw-size gr [1 1])
        [ox _]  (:draw-offset gr [0 0])
        k       (size e)
        w       (* k (double sw) ts shadow-width)
        h       (* k ts shadow-height)
        cx      (+ (double px) (* (double ox) ts) (/ (* (double sw) ts) 2.0))]
    [(- cx (/ w 2.0))
     (- (+ (double py) (* k ts (foot e gr))) (/ h 2.0))
     w h]))
