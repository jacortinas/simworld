(ns sim.render.snapshot
  "Headless software renderer: rasterize a world to a PNG with Java2D, with NO
   libGDX window and NO GL context. A second pure projection of the world (the
   GL layers are the first), built for self-validation: construct a scene, tick
   it, snapshot it, and look at the image. It mirrors the GL compositor's layer
   ORDER and the (height-1-y) anchor.

   Coordinate note: sim.render.interp/draw-pos returns image-top-left pixels here
   directly. The GL world is y-up anchored bottom-left and the image is y-down
   anchored top-left; those two flips cancel, so draw-pos's py is exactly the
   image row. The same interpolation the GL renderer uses (gliding pawns) is
   reused with no conversion.

   This is a READ-only view (like every layer): it never returns or mutates a
   world. Runs in any plain JVM (java.awt is headless-capable), so a dev script
   can drive it without a display."
  (:require
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.gloom         :as gloom]
   [sim.roof          :as roof]
   [sim.tile          :as tile]
   [sim.zone          :as zone]
   [sim.render.daynight :as daynight]
   [sim.render.roof-shade :as roof-shade]
   [sim.render.ground :as ground]
   [sim.render.light  :as light]
   [sim.render.interp :as interp]
   [sim.render.rock   :as rock]
   [sim.render.zsort  :as zsort])
  (:import
   (java.awt Color BasicStroke RadialGradientPaint RenderingHints)
   (java.awt.image BufferedImage)
   (java.io File)
   (javax.imageio ImageIO)))

(set! *warn-on-reflection* true)

(def ^:const default-tile-px 16)

;; ---------------------------------------------------------------------------
;; Colors. Content (terrain) comes from the def DB; entity colors are a small
;; fixed palette chosen for legibility in a snapshot, NOT the real sprites
;; (that's the GL renderer's job). Unknown material -> magenta, so a content gap
;; SHOWS rather than hides.
;; ---------------------------------------------------------------------------

(defn- ->color
  "[r g b] floats in 0..1 (optional alpha 0..1) -> java.awt.Color."
  (^Color [rgb] (->color rgb 1.0))
  (^Color [[r g b] a]
   (Color. (float r) (float g) (float b) (float a))))

(def ^:private material-colors
  {:wood  (Color. 139 90 43)
   :stone (Color. 130 130 138)
   :food  (Color. 72 126 146)
   :berries (Color. 205 60 55)})

(def ^:private unknown-color (Color. 220 40 200))   ; magenta: a content gap shows

(def ^:private wall-color      (Color. 58 58 70))
(def ^:private door-color      (Color. 150 105 55))
(def ^:private ghost-stroke    (Color. 40 200 255))            ; cyan blueprint outline
(def ^:private ghost-fill      (Color. 40 200 255 60))         ; translucent cyan
(def ^:private ready-fill      (Color. 70 220 120 70))         ; green once fully delivered
(def ^:private work-bar-color  (Color. 80 230 130))
(def ^:private deliver-bar-bg  (Color. 0 0 0 120))
(def ^:private pawn-fill       (Color. 235 235 235))
(def ^:private pawn-outline    (Color. 25 25 25))
(def ^:private grid-line       (Color. 0 0 0 28))

;; ---------------------------------------------------------------------------
;; Layer draws. Each takes the Graphics2D + world + tile px + grid height and
;; paints in place, mirroring the GL layer order: terrain, zones, items,
;; buildings (built + blueprints), pawns.
;; ---------------------------------------------------------------------------

(defn- cell-top-left
  "Image top-left [px py] of integer cell [x y]. Equals interp/draw-pos for a
   settled entity; the y-flip puts world y=0 at the bottom of the image."
  [x y ts height]
  [(* (long x) (long ts)) (* (- (long height) (long y) 1) (long ts))])

(defn- draw-terrain
  "Flat base fill per cell, varied by the SAME pure sim.render.ground/jitter-color
   the GL bake uses, so a snapshot is a faithful judge of the ground treatment
   (that parity is the whole reason the jitter math lives in a pure ns).
   `grid-lines?` overlays a faint per-cell rect: a debugging aid for reading cell
   coordinates, and OFF by default precisely because it draws the grid the ground
   treatment exists to hide."
  [^java.awt.Graphics2D g world ts height grid-lines?]
  (let [grid  (:grid world)
        width (long (:width grid))
        seed  (ground/ground-seed world)]
    (dotimes [y height]
      (dotimes [x width]
        (let [t       (tile/tile-at grid x y)
              td      (defs/terrain t)
              [px py] (cell-top-left x y ts height)]
          (.setColor g (->color (ground/jitter-color seed x y (tile/terrain-color t)
                                                     (boolean (:mottle? td)))))
          (.fillRect g px py ts ts)
          (when grid-lines?
            (.setColor g grid-line)
            (.drawRect g px py ts ts)))))))

(defn- draw-fringes
  "Terrain edge blending: over each cell, a fade band per incoming fringe
   (sim.render.ground/blend-edges), tinted with the NEIGHBOR's jittered color so
   the band matches the ground it extends. Java2D gets a GradientPaint from
   `fringe-alpha` at the shared border to fully transparent inward, a
   plain stand-in for the ragged masks the GL path uses, on the four sides only. A separate
   pass over the whole grid, mirroring the GL layer's sub-pass order (fringes
   over ALL base fills, under any detail)."
  [^java.awt.Graphics2D g world ts height]
  (let [grid  (:grid world)
        width (long (:width grid))
        ts    (long ts)
        seed  (ground/ground-seed world)
        depth (max 1 (long (* ts (double ground/fringe-depth))))]
    (dotimes [y height]
      (dotimes [x width]
        (doseq [{:keys [dir cell terrain]} (when-not (tile/opaque? (tile/tile-at grid x y)) ; rock is a flat square here
                                             (ground/blend-edges grid x y))
              :when (#{:n :s :w :e} dir)]
          (let [[nx ny] cell
                rgb     (ground/jitter-color seed nx ny (tile/terrain-color terrain)
                                             (boolean (:mottle? (defs/terrain terrain))))
                solid   (->color rgb ground/fringe-alpha)
                clear   (->color rgb 0.0)
                [px py] (cell-top-left x y ts height)
                ;; cell-top-left descends with world y, so the :n neighbor (y-1)
                ;; sits BELOW this rect in image rows and :s sits above. The GL
                ;; layer maps the same two edges the other way up (y-up camera).
                [rx ry rw rh from to]
                (case dir
                  :n [px (- (+ py ts) depth) ts depth [px (+ py ts)] [px (- (+ py ts) depth)]]
                  :s [px py ts depth [px py] [px (+ py depth)]]
                  :w [px py depth ts [px py] [(+ px depth) py]]
                  :e [(- (+ px ts) depth) py depth ts [(+ px ts) py] [(- (+ px ts) depth) py]])]
            (.setPaint g (java.awt.GradientPaint. (float (first from)) (float (second from)) solid
                                                  (float (first to))   (float (second to))   clear))
            (.fillRect g rx ry rw rh)))))
    (.setPaint g Color/BLACK)))

(def ^:private clutter-colors
  "Decal id prefix -> dot color. The snapshot deliberately does NOT draw the real
   sprites (it has no sprite loader): what it exists to judge is DENSITY and
   distribution, and a dot at the exact placement answers that. Sprite fidelity is
   the GL renderer's business."
  {"tuft"   (Color. 46 92 40)
   "bloom"  (Color. 246 236 170)
   "pebble" (Color. 150 150 158)})

(defn- draw-clutter
  "Ground-clutter scatter (sim.render.ground/clutter-at) as small dots at the same
   seeded sub-cell offsets the GL bake blits sprites at. Drawn between terrain and
   fog, mirroring the bake's own ordering."
  [^java.awt.Graphics2D g world ts height]
  (let [grid  (:grid world)
        width (long (:width grid))
        ts    (long ts)
        seed  (ground/ground-seed world)
        dot   (max 2 (quot ts 6))]
    (dotimes [y height]
      (dotimes [x width]
        (doseq [{:keys [graphic offset]} (ground/clutter-at seed grid x y)]
          (let [[dx dy] offset
                [px py] (cell-top-left x y ts height)
                kind    (some (fn [[k c]] (when (re-find (re-pattern k) (name graphic)) c))
                              clutter-colors)]
            (.setColor g (or kind unknown-color))
            (.fillRect g (+ px (long (* (double dx) ts)))
                       (+ py (long (* (double dy) ts)))
                       dot dot)))))))

(def ^:private fog-color (let [[r g b] rock/fog-rgb] (Color. (int r) (int g) (int b))))

(defn- draw-unknown
  "Paint every cell black that nobody has seen, shut up in the rock or in the dark
   (sim.gloom/hidden?). The last of all that belongs to the world, so that neither the
   night nor a light colors it. No culling here: the snapshot draws the whole map."
  [^java.awt.Graphics2D g world ts height]
  (let [width   (long (:width (:grid world)))
        hidden? (gloom/hider world)]
    (.setColor g fog-color)
    (dotimes [y height]
      (dotimes [x width]
        (when (hidden? (tile/idx width x y))
          (let [[px py] (cell-top-left x y ts height)]
            (.fillRect g px py ts ts)))))))

(def ^:private roof-colors
  (update-vals roof-shade/overlay-colors
               (fn [[r g b a]] (Color. (float r) (float g) (float b) (float a)))))

(defn- draw-roof
  "Roof (indoor/outdoor) overlay: tint roofed cells, :thick vs :thin distinctly.
   OFF by default (a dev-validation aid); enable with {:roofs? true}. Mirrors the
   GL roof layer, drawn just above fog."
  [^java.awt.Graphics2D g world ts height]
  (when-let [rg (:roof-grid world)]
    (let [width (long (:width rg))]
      (dotimes [y height]
        (dotimes [x width]
          (when-let [v (roof/roof-at rg x y)]
            (let [[px py] (cell-top-left x y ts height)]
              (.setColor g (roof-colors v))
              (.fillRect g px py ts ts))))))))

(defn- draw-zones [^java.awt.Graphics2D g world ts height]
  (doseq [{:keys [cells] :as z} (zone/zones world)
          [x y] cells]
    (.setColor g (let [[r gr b a] (:color (zone/kind z) zone/plain-color)] (Color. (float r) (float gr) (float b) (float a))))
    (let [[px py] (cell-top-left x y ts height)]
      (.fillRect g px py ts ts))))

(defn- draw-item [^java.awt.Graphics2D g it ts height]
  (let [ts      (long ts)
        pad     (max 2 (quot ts 4))
        sz      (- ts (* 2 pad))
        [px py] (interp/draw-pos it ts height)]
    (.setColor g (get material-colors (:material it) unknown-color))
    (.fillRect g (+ (long px) pad) (+ (long py) pad) sz sz)))

(defn- draw-items
  "Ground items as a FLAT pass below the bodies. A :standing? item is skipped:
   it rides the sorted pass instead (the GL split, mirrored)."
  [^java.awt.Graphics2D g world ts height]
  (doseq [it (entity/items world)
          :when (and (:pos it) (not (:standing? it)))]
    (draw-item g it ts height)))

(def ^:private flora-fill    (Color. 46 110 44))
(def ^:private flora-outline (Color. 22 58 24))

(defn- draw-tree
  "One flora entity as a green blob at its (possibly interpolated) anchor, sized
   by its :growth so a sapling reads smaller than a mature tree. The blob's HEIGHT
   follows the graphic def's :draw-size, so a 1x2 sunflower paints two tiles tall
   and a snapshot can judge whether a pawn is correctly occluded by it. The GL
   renderer draws the real sprite; this is the density-and-placement view.

   Growth direction: draw-pos is the BASE cell's row, and the image is the GL
   view mirrored vertically, so the extra tiles of an oversized sprite extend
   DOWN the image (rows increasing) even though they extend UP on screen. Both
   describe the same cells, which is why the rect is simply [py, py + sh*ts]."
  [^java.awt.Graphics2D g t ts height]
  (let [ts      (long ts)
        [px py] (interp/draw-pos t ts height)
        gr      (defs/graphic (:graphic t))
        [sw sh] (:draw-size gr [1 1])
        growth  (min 1.0 (max 0.25 (double (:growth t 1.0))))
        w       (long (* (double sw) ts growth))
        h       (long (* (double sh) ts growth))
        x       (+ (long px) (quot (- ts w) 2))
        y       (long py)]
    (.setColor g flora-fill)
    (.fillOval g x y w h)
    (.setColor g flora-outline)
    (.drawOval g x y w h)))

(defn- draw-progress-bar
  "A thin work-progress bar across the bottom of a footprint rect."
  [^java.awt.Graphics2D g px py w h frac]
  (let [bar-h (max 2 (quot (long h) 6))
        by    (- (+ (long py) (long h)) bar-h)
        fw    (long (* (long w) (min 1.0 (max 0.0 (double frac)))))]
    (.setColor g deliver-bar-bg)
    (.fillRect g px by w bar-h)
    (.setColor g work-bar-color)
    (.fillRect g px by fw bar-h)))

(defn- draw-building
  "One building: a solid slab when built, a ghosted rect with a work bar when it
   is still a blueprint."
  [^java.awt.Graphics2D g b ts height]
  (let [ts      (long ts)
        cells   (entity/footprint b)
        [ox oy] (reduce (fn [[mnx mny] [x y]] [(min mnx x) (min mny y)]) [Long/MAX_VALUE Long/MAX_VALUE] cells)
        [w h]   (:size b [1 1])
        [px _]  (cell-top-left ox oy ts height)
        ;; footprint top-left in image space is the MAX world-y row's top
        top-py  (second (cell-top-left ox (+ (long oy) (long h) -1) ts height))
        rw      (* (long w) ts)
        rh      (* (long h) ts)]
    (.setStroke g (BasicStroke. (float (max 1.0 (/ ts 12.0)))))
    (cond
      (entity/built? b)
      (do (.setColor g (if (= :door (:def b)) door-color wall-color))
          (.fillRect g px top-py rw rh))

      (entity/blueprint? b)
      (let [d         (defs/thing (:def b))
            cost      (:cost d {})
            delivered (:delivered b {})
            fully?    (every? (fn [[m n]] (>= (long (get delivered m 0)) (long n))) cost)
            work-to   (long (:work-to-build d 1))
            work-done (long (:work-done b 0))]
        (.setColor g (if fully? ready-fill ghost-fill))
        (.fillRect g px top-py rw rh)
        (.setColor g ghost-stroke)
        (.drawRect g px top-py (dec rw) (dec rh))
        (draw-progress-bar g px top-py rw rh (/ (double work-done) (double work-to)))))))

(defn- draw-blueprints
  "The unbuilt blueprints, as their own pass ABOVE the sorted bodies (the GL
   compositor's rule: a designation stays legible under a pawn standing on it)."
  [^java.awt.Graphics2D g world ts height]
  (doseq [b (entity/blueprints world)]
    (draw-building g b ts height)))

(defn- draw-pawn [^java.awt.Graphics2D g p ts height]
  (let [ts      (long ts)
        pad     (max 1 (quot ts 6))
        d       (- ts (* 2 pad))
        [px py] (interp/draw-pos p ts height)]
    (.setStroke g (BasicStroke. (float (max 1.0 (/ ts 10.0)))))
    (.setColor g pawn-fill)
    (.fillOval g (+ (long px) pad) (+ (long py) pad) d d)
    (.setColor g pawn-outline)
    (.drawOval g (+ (long px) pad) (+ (long py) pad) d d)))

(def ^:private shadow-color (Color. 0 0 0 66))   ; matches the GL blob alpha (~0.26)

(defn- draw-shadows
  "The blob sub-pass over the same sorted vector, using the same pure
   sim.render.zsort/shadow-rect. Java2D gives a HARD-edged oval where GL gives a
   gradient; acceptable, because what a snapshot judges is placement and density,
   and the softness is judged in the app."
  [^java.awt.Graphics2D g standing ts height]
  (.setColor g shadow-color)
  (doseq [e standing]
    (let [[x y w h] (zsort/shadow-rect e ts height)]
      (.fillOval g (long x) (long y) (long w) (long h)))))

(defn- draw-standing
  "The depth-sorted body pass, mirroring sim.render.layers.standing: the SAME
   sim.render.zsort ordering over the whole map (a snapshot has no viewport, so
   the cull bounds are the grid). This is what makes a snap able to judge
   occlusion at all, which the old fixed items/buildings/pawns sequence could not."
  [^java.awt.Graphics2D g world ts height]
  (let [bounds   [0 0 (dec (long (:width (:grid world)))) (dec (long height))]
        standing (zsort/standing-entities world bounds)]
    (draw-shadows g standing ts height)
    (doseq [e standing]
      (case (:kind e)
        :pawn     (draw-pawn g e ts height)
        :tree     (draw-tree g e ts height)
        :building (draw-building g e ts height)
        (draw-item g e ts height)))))

;; ---------------------------------------------------------------------------
;; Public API
;; ---------------------------------------------------------------------------

(defn- draw-daynight
  "Composite the SAME sim.render.daynight tint over the whole image, at an
   explicit day-fraction. Opt-in (default off) so existing snaps are unchanged
   and the depth work stays judgeable in flat daylight."
  [^java.awt.Graphics2D g f w h]
  (let [[r gr b a] (daynight/tint-at f)]
    (when (pos? (double a))
      (.setColor g (->color [r gr b] a))
      (.fillRect g 0 0 (long w) (long h)))))

(def ^:private ^:const glow-stops 8)

(defn- glow-paint
  "A RadialGradientPaint mirroring the GL glow texture: alpha peaks at the center
   and reaches EXACTLY zero at the radius, via the same smoothstep^exp falloff
   sim.render.sprites/radial-texture bakes. Without the falloff the snapshot would
   paint a flat disc and read as a far heavier light than the game draws."
  [cx cy r rgb peak]
  (let [^floats fs (float-array (map #(float (max 1.0e-4 (/ (double %) (dec glow-stops))))
                                     (range glow-stops)))
        ^"[Ljava.awt.Color;" cs
        (into-array Color
                    (for [i (range glow-stops)]
                      (let [d (/ (double i) (double (dec glow-stops)))
                            t (- 1.0 d)
                            s (* t t (- 3.0 (* 2.0 t)))]
                        (->color rgb (* (double peak) (Math/pow s 2.6))))))]
    (RadialGradientPaint. (float cx) (float cy) (float r) fs cs)))

(defn- draw-glows
  "A soft warm pool per light, after the tint, scaled by the same
   sim.render.daynight/glow-scale the GL pass uses. Java2D composites normally
   rather than additively, so this understates the bloom where two pools overlap:
   what the snapshot judges is RADIUS, placement and falloff, and the bloom is
   judged in the app."
  [^java.awt.Graphics2D g world f ts height]
  (let [scale (daynight/glow-scale f)
        ts    (long ts)]
    (when (pos? scale)
      (doseq [{:keys [pos radius color intensity]}
              (light/lights world [0 0 Integer/MAX_VALUE Integer/MAX_VALUE])]
        (let [[cx cy] pos
              r       (* (double radius) ts)
              [px py] (cell-top-left cx cy ts height)
              ccx     (+ (long px) (/ (double ts) 2.0))
              ccy     (+ (long py) (/ (double ts) 2.0))]
          (.setPaint g (glow-paint ccx ccy r color (min 1.0 (* 0.55 (double intensity) scale))))
          (.fillOval g (long (- ccx r)) (long (- ccy r)) (long (* 2 r)) (long (* 2 r)))))
      (.setPaint g Color/BLACK))))

(defn- draw-ui-rect
  "Draw one UI button-spec {:rect [x y w h] :label :fill} over the world image.
   Rects are UI-cam coords (Y-up, origin bottom-left), flipped to image space so a
   bottom-left-anchored widget lands bottom-left of the image. Lets a UI overlay
   (the build menu, future work-priority grid) be validated by eye, since the GL
   widgets can't run headlessly."
  [^java.awt.Graphics2D g img-h {:keys [rect label fill]}]
  (let [[x y w h] rect
        x (long x) w (long w) h (long h)
        top (- (long img-h) (+ (long y) h))]
    (.setColor g (if fill (->color (subvec fill 0 3) (nth fill 3 1.0)) (Color. 41 41 51)))
    (.fillRect g x top w h)
    (.setColor g (Color. 140 128 102))
    (.drawRect g x top w h)
    (when label
      (.setColor g Color/WHITE)
      (.drawString g ^String (str label) (+ x 5) (+ top (- h 7))))))

(defn render-image
  "Rasterize `world` to a BufferedImage. opts:
   {:tile-px N :ui-rects [...] :roofs? bool :grid-lines? bool :daynight 0..1}.
   :daynight (optional) composites the ambient tint at that day-fraction (0.0 =
   midnight); nil (the default) renders flat daylight.
   :ui-rects (optional) is a seq of {:rect [x y w h] :label :fill [r g b a]} UI
   button-specs drawn over the world, for validating UI overlays by eye.
   :roofs? (optional) tints roofed cells (indoor/outdoor; thick vs thin).
   :grid-lines? (optional) outlines every cell (off by default: the ground
   treatment exists to hide the grid, so drawing it back defeats the judgement).
   Pure; opens no window. The layer order mirrors the GL compositor."
  (^BufferedImage [world] (render-image world {}))
  (^BufferedImage [world {:keys [tile-px ui-rects roofs? grid-lines? daynight]
                          :or {tile-px default-tile-px}}]
   (let [grid   (:grid world)
         width  (long (:width grid))
         height (long (:height grid))
         ts     (long tile-px)
         img    (BufferedImage. (* width ts) (* height ts) BufferedImage/TYPE_INT_ARGB)
         g      (.createGraphics img)]
     (.setRenderingHint g RenderingHints/KEY_ANTIALIASING RenderingHints/VALUE_ANTIALIAS_ON)
     (draw-terrain   g world ts height grid-lines?)
     (draw-fringes   g world ts height)
     (draw-clutter   g world ts height)
     (when roofs? (draw-roof g world ts height))
     (draw-zones      g world ts height)
     (draw-items      g world ts height)
     (draw-standing   g world ts height)
     (draw-blueprints g world ts height)
     (when daynight
       (draw-daynight g daynight (.getWidth img) (.getHeight img))
       (draw-glows    g world daynight ts height))
     (draw-unknown    g world ts height)
     (doseq [r ui-rects] (draw-ui-rect g (.getHeight img) r))
     (.dispose g)
     img)))

(defn write-png!
  "Render `world` and write it as a PNG to `path` (creating parent dirs).
   Returns the absolute path. opts as render-image."
  ([world path] (write-png! world path {}))
  ([world path opts]
   (let [f (File. ^String path)]
     (when-let [parent (.getParentFile f)] (.mkdirs parent))
     (ImageIO/write (render-image world opts) "png" f)
     (.getAbsolutePath f))))
