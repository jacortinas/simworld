(ns sim.render.sprites
  "Sprite-sheet loading + region lookup for the 32rogues tileset.

   Each sheet (`32rogues/*.png`) is a grid of 32px cells. We:
     1. PRELOAD each sheet as a GPU `Texture` once (on the GL thread, from
        gdx `create`), because uploading to the GPU mid-frame would stutter.
     2. Slice cells into `TextureRegion`s on demand and CACHE them: a region
        is just (texture + source rect), cheap, but we still cache to avoid
        allocating one per tile per frame.

   Cell coords are 0-based [col row]. The sibling `.txt` files map the
   tileset's `<row>.<letter>` labels to contents (row 1-indexed, a=col 0).
   The cell refs now live in resources/defs/graphics.edn (the lookup tables
   that used to sit here were transcribed from 32rogues/tiles.txt and
   32rogues/rogues.txt).

   Asset path note: `Gdx.files.internal` resolves relative to the working
   directory on desktop, and we always launch from `sim/` (where deps.edn
   lives), so `\"32rogues/...\"` resolves. Move the sheets under resources/ and
   switch to `.classpath` if that ever stops holding."
  (:require
   [sim.defs :as defs]
   [sim.render.graphic :as graphic])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:const sprite-size 32)

(def ^:private sheet-files
  {:tiles    "32rogues/tiles.png"
   :rogues   "32rogues/rogues.png"
   :items    "32rogues/items.png"
   :animated "32rogues/animated-tiles.png"})

;; GL resources. defonce so the atoms survive ns reload; load!/dispose! manage
;; their contents against the window's GL-context lifetime.
(defonce ^:private sheets       (atom {}))   ; sheet-key -> Texture
(defonce ^:private region-cache (atom {}))   ; [sheet col row] -> TextureRegion
(defonce ^:private images     (atom {}))   ; image path -> Texture
(defonce ^:private flip-cache (atom {}))   ; base TextureRegion -> flipped copy
(defonce ^:private ramps      (atom nil))  ; {:textures [...] :regions {:n :s :e :w}}

;; ---------------------------------------------------------------------------
;; The alpha ramp: a RUNTIME-GENERATED gradient, the terrain edge-blend's only
;; asset. It lives here rather than in the layer because it is a GL resource with
;; the same load!/dispose! lifetime as the sheets (the 1px pixel texture's
;; sibling, one step up in complexity).
;; ---------------------------------------------------------------------------

(def ^:private ^:const ramp-steps 16)

(defn- ramp-texture
  "White fading from fully opaque to fully transparent over `ramp-steps` texels:
   1 x N running top-to-bottom when `vertical?`, else N x 1 left-to-right.
   LINEAR filtered on purpose, unlike every Nearest sprite sheet: this is the
   hybrid art rule in one texture, smoothness allowed for low-frequency
   atmosphere (a fade) and never for the pixel objects sitting on top of it."
  ^Texture [vertical?]
  (let [n  (int ramp-steps)
        pm (Pixmap. (if vertical? (int 1) n) (if vertical? n (int 1)) Pixmap$Format/RGBA8888)]
    (dotimes [i n]
      (let [a (- 1.0 (/ (double i) (double (dec n))))
            c (Color/rgba8888 (float 1.0) (float 1.0) (float 1.0) (float a))]
        (if vertical? (.drawPixel pm (int 0) (int i) c) (.drawPixel pm (int i) (int 0) c))))
    (let [t (Texture. pm)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pm)
      t)))

(defn- load-ramps!
  "Build the two ramp textures and the four edge-oriented regions over them.
   SpriteBatch paints a region's TOP image row at the TOP of the destination
   rect, so the unflipped vertical ramp is opaque at the top (:n) and its
   v-flipped copy is opaque at the bottom (:s); likewise the horizontal ramp is
   opaque at the left (:w) and its mirror at the right (:e)."
  []
  (let [v (ramp-texture true)
        h (ramp-texture false)]
    (reset! ramps
            {:textures [v h]
             :regions  {:n (TextureRegion. v)
                        :s (doto (TextureRegion. v) (.flip false true))
                        :w (TextureRegion. h)
                        :e (doto (TextureRegion. h) (.flip true false))}})))

(defn alpha-ramp
  "The fade region for a cell edge (:n/:s/:e/:w), opaque against that edge and
   transparent away from it. nil before load! (so a headless caller degrades)."
  ^TextureRegion [dir]
  (get-in @ramps [:regions dir]))

(defn- graphic-image-paths
  "Every :image path referenced by the loaded graphic defs (top-level + facings)."
  []
  (->> (defs/ids :graphic)
       (map defs/graphic)
       (mapcat (fn [g] (keep :image (cons g (vals (:facings g))))))
       distinct))

(defn- load-images!
  "Load every graphic :image as a Nearest-filtered Texture, cached by path.
   GL thread only (called from load!)."
  []
  (reset! flip-cache {})
  (reset! images
          (into {}
                (map (fn [path]
                       (let [t (Texture. (.internal Gdx/files ^String path))]
                         (.setFilter t Texture$TextureFilter/Nearest
                                     Texture$TextureFilter/Nearest)
                         [path t])))
                (graphic-image-paths))))

(defn load!
  "Load every sheet as a Texture. MUST run on the GL thread (gdx `create`).
   Nearest filtering keeps the pixel art crisp instead of blurry under zoom."
  []
  (reset! region-cache {})
  (reset! sheets
          (into {}
                (map (fn [[k path]]
                       (let [t (Texture. (.internal Gdx/files ^String path))]
                         (.setFilter t Texture$TextureFilter/Nearest
                                     Texture$TextureFilter/Nearest)
                         [k t])))
                sheet-files))
  (load-images!)
  (load-ramps!))

(defn dispose!
  "Free the GPU textures. Call from gdx `dispose`."
  []
  (doseq [[_ ^Texture t] @sheets] (.dispose t))
  (reset! sheets {})
  (reset! region-cache {})
  (doseq [[_ ^Texture t] @images] (.dispose t))
  (reset! images {})
  (reset! flip-cache {})
  (doseq [^Texture t (:textures @ramps)] (.dispose t))
  (reset! ramps nil))

(defn region
  "Cached TextureRegion for cell (col,row) of `sheet-key`, or nil if the sheet is
   not loaded (degrade, matching graphic-region's contract). Source pixels are
   measured from the sheet's TOP-LEFT: (col*32, row*32)."
  ^TextureRegion [sheet-key col row]
  (let [k [sheet-key col row]]
    (or (@region-cache k)
        (when-let [^Texture t (@sheets sheet-key)]
          (let [r (TextureRegion. t
                                  (int (* (long col) sprite-size))
                                  (int (* (long row) sprite-size))
                                  (int sprite-size) (int sprite-size))]
            (swap! region-cache assoc k r)
            r)))))

(defn- image-region
  "Cached full-texture TextureRegion for a loaded image path, or nil if the path
   was not loaded (degrade, matching graphic-region's contract)."
  ^TextureRegion [path]
  (let [k [:image path]]
    (or (@region-cache k)
        (when-let [^Texture t (@images path)]
          (let [r (TextureRegion. t)]
            (swap! region-cache assoc k r)
            r)))))

(defn- flipped
  "A distinct horizontally-flipped copy of `r`, cached by `r`'s identity so the
   shared source region is never mutated."
  ^TextureRegion [^TextureRegion r]
  (or (@flip-cache r)
      (let [f (doto (TextureRegion. r) (.flip true false))]
        (swap! flip-cache assoc r f)
        f)))

(defn graphic-region
  "TextureRegion to draw for `graphic-def` at `facing` and wall-clock `now-ms`.
   Resolves the source + flip via sim.render.graphic/source-for, reads pixels from
   a sheet cell or a loaded image, steps an animated cell's column by time
   (sim.render.graphic/frame), and mirrors for a derived :right facing. Returns nil
   if the source can't resolve (the layer degrades). The param is `graphic-def` to
   avoid shadowing the `graphic` ns alias."
  ^TextureRegion [graphic-def facing now-ms]
  (let [[source flip?] (graphic/source-for graphic-def facing)
        base (cond
               (:cell source)
               (let [[sheet col row] (:cell source)
                     col (if-let [{:keys [frames fps]} (:anim graphic-def)]
                           (graphic/frame now-ms fps frames)
                           col)]
                 (region sheet col row))
               (:image source)
               (image-region (:image source)))]
    (when base
      (if flip? (flipped base) base))))

(defn draw-graphic!
  "Blit the graphic referenced by `graphic-id` at world-pixel anchor [px py],
   untinted. Resolves the graphic def, its TextureRegion (at `facing` + wall-clock
   `now-ms`), and the draw-rect, then issues the SpriteBatch draw. A no-op
   (degrade) when the graphic id or its region can't resolve — the render-path
   contract every layer shares. `facing` defaults to :down; only a directional
   graphic reads it (source-for ignores facing otherwise), so non-pawn layers omit
   it. This is the one blit shared by the terrain/flora/items/pawns layers; it
   sets the tint to white per draw so a layer can't inherit a stale color.

   GL (the .draw), so it lives on the untested side of the pure-core / GL split —
   the size/flip/facing math it calls (graphic/draw-rect, source-for) stays pure
   and headless-tested."
  ([batch graphic-id anchor tile-size now-ms]
   (draw-graphic! batch graphic-id anchor tile-size now-ms :down))
  ([^SpriteBatch batch graphic-id anchor tile-size now-ms facing]
   (when-let [gr (defs/graphic graphic-id)]
     (when-let [region (graphic-region gr facing now-ms)]
       (let [[gx gy gw gh] (graphic/draw-rect gr anchor tile-size)]
         (.setColor batch Color/WHITE)
         (.draw batch region (float gx) (float gy) (float gw) (float gh)))))))

(defn draw-decal!
  "Blit a ground-clutter decal: `graphic-id` at world-pixel anchor [px py],
   horizontally MIRRORED when `flip?`. Mirroring doubles the silhouettes a small
   authored pool provides, which is what keeps a 0.30-density scatter from
   reading as a repeating stamp. draw-graphic! can only mirror through a
   pawn-style :right facing, and a decal has no facing, so its flip is an
   explicit argument. Same untested-GL side as the other blits."
  [^SpriteBatch batch graphic-id anchor tile-size flip? now-ms]
  (when-let [gr (defs/graphic graphic-id)]
    (when-let [base (graphic-region gr :down now-ms)]
      (let [^TextureRegion r (if flip? (flipped base) base)
            [gx gy gw gh]    (graphic/draw-rect gr anchor tile-size)]
        (.setColor batch Color/WHITE)
        (.draw batch r (float gx) (float gy) (float gw) (float gh))))))

(defn draw-graphic-tinted!
  "Like draw-graphic! but blits with `color` as the tint (a translucent ghost, a
   colored highlight) instead of white, then resets the batch to white so a later
   layer can't inherit the tint. The one tinted blit; same untested-GL side as
   draw-graphic! (the size/flip/facing math it calls stays pure)."
  ([batch graphic-id anchor tile-size color now-ms]
   (draw-graphic-tinted! batch graphic-id anchor tile-size color now-ms :down))
  ([^SpriteBatch batch graphic-id anchor tile-size ^Color color now-ms facing]
   (when-let [gr (defs/graphic graphic-id)]
     (when-let [region (graphic-region gr facing now-ms)]
       (let [[gx gy gw gh] (graphic/draw-rect gr anchor tile-size)]
         (.setColor batch color)
         (.draw batch region (float gx) (float gy) (float gw) (float gh))
         (.setColor batch Color/WHITE))))))

(defn draw-graphic-clipped!
  "Draw `keep` fraction (0..1) of `graphic-id` at world-pixel anchor [px py],
   retracting along `axis`: :x narrows the width (a horizontal door sliding into
   the wall, revealing the floor beside it), :y narrows the height (a vertical
   door). Used for a door retracting open with keep = 1 - open-fraction and axis =
   the wall axis (sim.door/orientation). The region is CLIPPED (a copy with a
   reduced dimension), not squished, so the art keeps its proportions; `facing`
   selects an orientation-specific sprite once the graphic has :facings (ignored
   by a plain single-image graphic today). No-op when keep <= 0 or the graphic
   can't resolve. GL side of the door-open visual; the keep math and the axis
   choice live in sim.door (open-fraction / orientation)."
  [^SpriteBatch batch graphic-id px py tile-size keep axis facing now-ms]
  (when (pos? (double keep))
    (when-let [gr (defs/graphic graphic-id)]
      (when-let [^TextureRegion base (graphic-region gr facing now-ms)]
        (let [k  (double keep)
              ts (double tile-size)]
          (.setColor batch Color/WHITE)
          (if (= axis :y)
            (let [clip (doto (TextureRegion. base)       ; copy, never mutate the cached base
                         (.setRegionHeight (int (Math/round (* (double (.getRegionHeight base)) k)))))]
              (.draw batch clip (float px) (float py) (float ts) (float (* ts k))))
            (let [clip (doto (TextureRegion. base)
                         (.setRegionWidth (int (Math/round (* (double (.getRegionWidth base)) k)))))]
              (.draw batch clip (float px) (float py) (float (* ts k)) (float ts)))))))))

