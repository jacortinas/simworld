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
   [sim.letters       :as letters]
   [sim.render.cull   :as cull]
   [sim.render.graphic :as graphic]
   [sim.render.interp :as interp]))

(set! *warn-on-reflection* true)

(def ^:const margin-cells
  "Cells of slack added to the cull bounds before testing membership. An oversized
   sprite is anchored at its BASE cell, so a plant whose base sits just past the
   top edge still paints into the viewport; culling on the base cell alone would
   pop it out. 3 covers today's tallest art (1x2) with room to spare; if flora
   ever exceeds 3 tiles this must grow with it (or be derived from the max
   :draw-size height across the loaded graphic defs)."
  3)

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

(defn sort-key
  "Draw-order key for `e`: [screen-depth layer id]. `sort-by` this and the result is
   far-to-near, ties broken by id ASCENDING.

   Within a row, plants and the buildings one can walk onto (a bed, a door) draw before
   everything else, so that whoever is on them shows.

   The depth term is the NEGATED py from interp/draw-pos. In the y-up world
   camera a LARGER py is further up the screen, hence further away, hence drawn
   first; negating turns 'descending py' into an ascending sort. py comes from
   draw-pos, so a gliding pawn re-sorts smoothly mid-step instead of popping at
   the cell boundary, and an oversized sprite still sorts at its BASE cell (a
   pawn one row in front of a sunflower correctly draws over its stem).

   The id tie-break is load-bearing: two entities on the same row would otherwise
   take their order from the concat of the per-kind indexes and could swap frame
   to frame, which reads as z-fighting."
  [e tile-size grid-height]
  (let [[_ py] (interp/draw-pos e tile-size grid-height)]
    [(- (double py))
     (case (:kind e)
       :tree     0
       :building (if (:blocks-path? e) 1 0)
       1)
     (long (:id e))]))

(defn expand-bounds
  "Inclusive tile bounds grown by `n` cells on every side. NOT clamped to the
   grid: callers only use it as a membership test, and clamping would defeat the
   margin at exactly the map edges where it matters."
  [[x0 y0 x1 y1] n]
  (let [n (long n)]
    [(- (long x0) n) (- (long y0) n) (+ (long x1) n) (+ (long y1) n)]))

(defn standing-entities
  "The culled, depth-sorted vector of standing entities for this frame. `bounds`
   is the cull rect from sim.render.cull; membership is tested against it grown by
   margin-cells so oversized sprites anchored just off-screen still draw.

   O(visible log visible): the sort is over what survives the cull, not the world.
   Computed ONCE per frame in the play screen and handed to both the shadow and
   body passes."
  [world bounds tile-size grid-height]
  (let [b     (expand-bounds bounds margin-cells)
        near? #(cull/in-bounds? b (:pos %))
        trees (filterv near? (entity/trees world))]
    (->> (concat (entity/pawns world) (letters/waiting world) (entity/buildings world) (entity/items world))
         (filter #(and (standing? %) (near? %)))
         (concat trees
                 (mapcat #(when (:standable? (defs/thing (:def %)))
                            (entity/items-at world (:pos %)))
                         trees))
         (sort-by #(sort-key % tile-size grid-height))
         vec)))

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
