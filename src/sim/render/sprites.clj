(ns sim.render.sprites
  "Every graphic def's image, on the GPU, and the one blit that draws them.

   At load each image is cut into its :grid cells and the cells are packed onto
   shared atlas pages, so drawing a mixed scene does not switch texture per object.
   The art is smooth, drawn at 128 px per 32-unit tile, so it is sampled linearly
   with mipmaps. That makes neighbouring cells of a page blend into each other at
   their edges, which would show as seams between joined walls; so every cell is
   packed with its own edge pixels repeated around it (`gutter`).

   Colonists are not here (sim.render.people composes them). GL thread only.

   Asset path note: `Gdx.files.internal` resolves relative to the working directory
   on desktop, and the game launches from the project root, where graphics/ lives."
  (:require
   [sim.defs :as defs]
   [sim.render.contact :as contact]
   [sim.render.detail  :as detail]
   [sim.render.graphic :as graphic])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.files FileHandle)
   (com.badlogic.gdx.graphics Color GL20 Pixmap Pixmap$Blending Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d PixmapPacker SpriteBatch TextureAtlas TextureRegion)
   (java.io File)))

(set! *warn-on-reflection* true)

;; GL resources. defonce so the atoms survive ns reload; load!/dispose! manage
;; their contents against the window's GL-context lifetime.
(defonce ^:private atlas   (atom nil))  ; {:atlas TextureAtlas :cells {path [TextureRegion ...]} :drawn {path [x0 y0 x1 y1]}}
(defonce ^:private radials (atom nil))  ; {:textures [...] :regions {:blob ..} :corner Texture}

;; ---------------------------------------------------------------------------
;; The radial gradient of the blob shadow, and the soft corner of furniture's.
;; RUNTIME-GENERATED (20 lines of math beats an asset dependency) and linear filtered.
;; ---------------------------------------------------------------------------

(def ^:private ^:const radial-size 64)

(defn- radial-texture
  "A `size` x `size` white RGBA texture whose alpha falls from 1 at the center to
   EXACTLY 0 at the inscribed circle, via smoothstep raised to `falloff-exp`.
   Reaching zero before the texture edge is the point: the quad is square, so any
   residual alpha at the rim would show the shadow clipping as a box. A
   larger exponent concentrates the core and lengthens the tail."
  ^Texture [size falloff-exp]
  (let [n   (int size)
        c   (/ (double (dec n)) 2.0)
        r   (/ (double n) 2.0)
        exp (double falloff-exp)
        pm  (Pixmap. n n Pixmap$Format/RGBA8888)]
    (dotimes [y n]
      (dotimes [x n]
        (let [dx (- (double x) c)
              dy (- (double y) c)
              d  (/ (Math/sqrt (+ (* dx dx) (* dy dy))) r)
              t  (max 0.0 (- 1.0 d))
              s  (* t t (- 3.0 (* 2.0 t)))            ; smoothstep: no visible rim
              a  (Math/pow s exp)]
          (.drawPixel pm (int x) (int y)
                      (Color/rgba8888 (float 1.0) (float 1.0) (float 1.0) (float a))))))
    (let [t (Texture. pm)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pm)
      t)))

(defn- corner-texture
  "The picture of sim.render.contact/softness: how dark it is round one corner of a box."
  ^Texture [size]
  (let [n  (long size)
        pm (doto (Pixmap. (int n) (int n) Pixmap$Format/RGBA8888) (.setBlending Pixmap$Blending/None))
        at (fn ^double [^long i] (/ (double i) (double (dec n))))]
    (dotimes [y n]
      (dotimes [x n]
        (.drawPixel pm (int x) (int y)
                    (Color/rgba8888 (float 1.0) (float 1.0) (float 1.0) (float (contact/softness (at x) (at y)))))))
    (let [t (Texture. pm)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pm)
      t)))

(defn- load-radials!
  "Build the shadow blob: a contact shadow has a defined core."
  []
  (let [b (radial-texture radial-size 2.0)
        c (corner-texture radial-size)]
    (reset! radials {:textures [b c] :regions {:blob (TextureRegion. b)} :corner c})))

(defn corner
  "The soft corner of the shadow under furniture. nil before load!."
  ^Texture [] (:corner @radials))

(defn blob-region
  "The soft radial region used for blob shadows. nil before load! (headless
   callers degrade)."
  ^TextureRegion [] (get-in @radials [:regions :blob]))

(def ^:const ^:private halvings 4)    ; down to 8 px a tile; further away the smallest one has to do
(def ^:const ^:private gutter 16)     ; px: one pixel of the last halving, so no neighbour shows
(def ^:const ^:private page-px 2048)

(defn- cell-pixmap
  "Cell (cx, cy) of `src`, `w` x `h` px, with its edges repeated out into the gutter."
  ^Pixmap [^Pixmap src cx cy w h]
  (let [g   (int gutter)
        w   (int w) h (int h)
        x   (int (* (long cx) w)) y (int (* (long cy) h))
        out (Pixmap. (int (+ w (* 2 g))) (int (+ h (* 2 g))) Pixmap$Format/RGBA8888)]
    (.setBlending out Pixmap$Blending/None)
    (.drawPixmap out src g g x y w h)
    (dotimes [i g]
      (let [i (int i) far-x (int (+ g w i)) far-y (int (+ g h i))]
        (.drawPixmap out src g i x y w (int 1))
        (.drawPixmap out src g far-y x (int (+ y (dec h))) w (int 1))
        (.drawPixmap out src i g x y (int 1) h)
        (.drawPixmap out src far-x g (int (+ x (dec w))) y (int 1) h)))
    (doseq [[sx dx] [[x 0] [(+ x (dec w)) (+ g w)]]
            [sy dy] [[y 0] [(+ y (dec h)) (+ g h)]]]
      (.drawPixmap out src (int sx) (int sy) (int 1) (int 1) (int dx) (int dy) g g))
    out))

(defn- file-of ^FileHandle [^String path]
  (if (.isAbsolute (File. path)) (.absolute Gdx/files path) (.internal Gdx/files path)))    ; that of a mod is absolute

(defn- sheets
  "{path of an image [columns rows]} of all graphics."
  []
  (into {}
        (for [id   (defs/ids :graphic)
              :let [g (defs/graphic id) [cols rows] (:grid g [1 1])]
              path (cons (:image g) (keep :image (vals (:facings g))))]
          [path [cols rows]])))

(defn- made-of "What the atlas would be packed from now: another one if an image is new, gone or drawn anew." []
  (into {} (for [[path grid] (sheets), :let [file (file-of path)]] [path [grid (.lastModified file) (.length file)]])))

(defn- load-images!
  "Pack every cell of every graphic's image. A missing file is skipped, so that
   graphic draws nothing instead of stopping the game."
  []
  (let [packer (PixmapPacker. (int page-px) (int page-px) Pixmap$Format/RGBA8888 (int 0) false)
        from   (made-of)
        loaded (into {}
                     (for [[path [cols rows]] (sheets)
                           :let [file (file-of path)]
                           :when (.exists file)]
                       (let [src (Pixmap. file)
                             w   (quot (.getWidth src) (long cols))
                             h   (quot (.getHeight src) (long rows))
                             part (fn [i]
                                    (let [ox (* w (rem (long i) (long cols))) oy (* h (quot (long i) (long cols)))]
                                      (contact/drawn w h (fn [x y] (bit-and 255 (.getPixel src (int (+ ox (long x))) (int (+ oy (long y)))))))))
                             parts (mapv part (range (* (long cols) (long rows))))]
                         (dotimes [i (* (long cols) (long rows))]
                           (let [c (cell-pixmap src (rem i (long cols)) (quot i (long cols)) w h)]
                             (.pack packer (str path "#" i) c)
                             (.dispose c)))
                         (.dispose src)
                         [path {:cells (* (long cols) (long rows)) :drawn parts}])))
        ^TextureAtlas ta (.generateTextureAtlas packer Texture$TextureFilter/MipMapLinearLinear
                                                Texture$TextureFilter/Linear true)
        trim   (fn [^TextureRegion r]
                 (TextureRegion. r (int gutter) (int gutter)
                                 (int (- (.getRegionWidth r) (* 2 (long gutter))))
                                 (int (- (.getRegionHeight r) (* 2 (long gutter))))))]
    (.dispose packer)
    (doseq [^Texture t (.getTextures ta)]
      (.bind t)
      (.glTexParameteri Gdx/gl20 GL20/GL_TEXTURE_2D detail/GL_TEXTURE_MAX_LEVEL halvings))
    (reset! atlas
            {:atlas ta
             :from  from
             :cells (into {} (map (fn [[path {n :cells}]]
                                    [path (mapv #(trim (.findRegion ta (str path "#" %))) (range n))]))
                          loaded)
             :drawn (update-vals loaded :drawn)})))

(defn drawn
  "What the picture of graphic `id` fills of its place, see sim.render.contact/drawn. `which`
   picks the cell, see graphic-region; the first one if it says nothing."
  [id which]
  (let [gr (defs/graphic id)]
    (get-in @atlas [:drawn (:image gr) (graphic/cell-index gr which)])))

(defn load!
  "Load all art. MUST run on the GL thread (gdx `create`)."
  []
  (load-images!)
  (load-radials!))

(defn again!
  "Pack the images anew, if any is another one than when they were packed. GL thread; nothing without a window."
  []
  (when-let [{:keys [from] old :atlas} @atlas]
    (when-not (= from (made-of))
      (load-images!)
      (.dispose ^TextureAtlas old))))

(defn dispose!
  "Free the GPU textures. Call from gdx `dispose`."
  []
  (when-let [{:keys [^TextureAtlas atlas]} @atlas] (.dispose atlas))
  (reset! atlas nil)
  (doseq [^Texture t (:textures @radials)] (.dispose t))
  (reset! radials nil))

(defn graphic-region
  "The TextureRegion for graphic def `gr`, given what the caller knows about this
   drawing: :facing, plus what graphic/cell-index reads (:seed :links :count
   :now-ms :index). nil when the art is missing (the layer degrades)."
  ^TextureRegion [gr which]
  (get-in @atlas [:cells (graphic/source-for gr (:facing which)) (graphic/cell-index gr which)]))

(defn draw-graphic!
  "THE blit: graphic `graphic-id` at world-pixel anchor [px py]. `which` picks the
   cell (see graphic-region) and may add :color (tint, default white), :scale and
   :flip? (mirror left to right). Leaves the batch white. Unknown or missing art
   draws nothing, the contract every layer shares."
  [^SpriteBatch batch graphic-id anchor tile-size which]
  (when-let [gr (defs/graphic graphic-id)]
    (when-let [region (graphic-region gr which)]
      (let [[x y w h] (graphic/draw-rect gr anchor tile-size (:scale which 1.0))
            x (double x) w (double w)
            ^Color color (:color which Color/WHITE)]
        (.setColor batch color)
        (if (:flip? which)
          (.draw batch region (float (+ x w)) (float y) (float (- w)) (float h))
          (.draw batch region (float x) (float y) (float w) (float h)))
        (.setColor batch Color/WHITE)))))

(defn write-quad!
  "Write what SpriteBatch would for `region` at [x y w h] in the color `bits` into `out`, from its
   place `i` on: 20 numbers. For whoever keeps pictures to draw them again and again."
  [^floats out i ^TextureRegion region [x y w h] bits]
  (let [i (long i) x (float x) y (float y) x2 (+ x (float w)) y2 (+ y (float h)) bits (float bits)
        u (.getU region) v (.getV2 region) u2 (.getU2 region) v2 (.getV region)
        put (fn [k x y u v]
              (let [k (+ i (* 5 (long k)))]
                (aset out k (float x)) (aset out (+ k 1) (float y)) (aset out (+ k 2) bits)
                (aset out (+ k 3) (float u)) (aset out (+ k 4) (float v))))]
    (put 0 x y u v) (put 1 x y2 u v2) (put 2 x2 y2 u2 v2) (put 3 x2 y u2 v)))

(defn made
  "An object that is another one after all art was loaded anew."
  [] (:atlas @atlas))

(defn draw-turned!
  "Blit graphic `graphic-id` with its middle at `mark`'s :x and :y, in tiles from the map's top
   left corner, `size` [w h] in tiles, turned :turn degrees to the left, :flip? mirrored, as
   strong as :alpha. :which picks the cell, like a seed. Leaves the batch white."
  [^SpriteBatch batch graphic-id {:keys [x y turn flip? which alpha]} [w h] tile-size height]
  (when-let [region (some-> (defs/graphic graphic-id) (graphic-region {:seed which}))]
    (let [ts (double tile-size) w (* ts (double w)) h (* ts (double h))
          px (* ts (double x)) py (* ts (- (double height) (double y)))]
      (.setColor batch (float 1.0) (float 1.0) (float 1.0) (float alpha))
      (.draw batch ^TextureRegion region (float (- px (/ w 2))) (float (- py (/ h 2))) (float (/ w 2)) (float (/ h 2))
             (float w) (float h) (float (if flip? -1.0 1.0)) (float 1.0) (float turn))
      (.setColor batch Color/WHITE))))

(defn draw-graphic-clipped!
  "Draw the `keep` fraction (0..1) of a one-tile graphic at [px py], retracting along
   `axis`: :x narrows its width, :y its height. A door sliding into the wall, with
   keep = 1 - open-fraction. The region is CLIPPED, not squeezed, so the art keeps
   its proportions."
  [^SpriteBatch batch graphic-id px py tile-size keep axis facing]
  (when (pos? (double keep))
    (when-let [base (some-> (defs/graphic graphic-id) (graphic-region {:facing facing}))]
      (let [k    (double keep)
            ts   (double tile-size)
            clip (TextureRegion. base)             ; a copy: never mutate the shared one
            cut  (fn [n] (int (Math/round (* k (double n)))))]
        (.setColor batch Color/WHITE)
        (if (= axis :y)
          (do (.setRegionHeight clip (cut (.getRegionHeight base)))
              (.draw batch clip (float px) (float py) (float ts) (float (* ts k))))
          (do (.setRegionWidth clip (cut (.getRegionWidth base)))
              (.draw batch clip (float px) (float py) (float (* ts k)) (float ts))))))))

(def ^:private quad (float-array 20))

(defn draw-shaded!
  "Blit `region` over [px py size size] with its own color at each corner, blended
   across: `colors` is [bottom-left top-left top-right bottom-right], each [r g b]
   0..1. This is what keeps ground tint from showing the cells it is sampled on."
  [^SpriteBatch batch ^TextureRegion region px py size colors]
  (let [x0 (double px) y0 (double py) x1 (+ x0 (double size)) y1 (+ y0 (double size))
        u0 (.getU region) u1 (.getU2 region) v0 (.getV2 region) v1 (.getV region)
        ^floats quad quad
        put (fn [i x y u v]
              (let [i (* 5 (long i)) [r g b] (nth colors (quot i 5))]
                (aset quad i (float x))
                (aset quad (+ i 1) (float y))
                (aset quad (+ i 2) (Color/toFloatBits (float r) (float g) (float b) (float 1.0)))
                (aset quad (+ i 3) (float u))
                (aset quad (+ i 4) (float v))))]
    (put 0 x0 y0 u0 v0) (put 1 x0 y1 u0 v1) (put 2 x1 y1 u1 v1) (put 3 x1 y0 u1 v0)
    (.draw batch (.getTexture region) quad (int 0) (int 20))))
