(ns sim.render.terrain-cache
  "FBO terrain cache: render terrain + rock fog into an offscreen FrameBuffer
   ONCE, then blit one textured quad per frame. Terrain cost drops from
   O(visible cells) per frame to O(1), at full per-cell fidelity at every zoom,
   which retires the terrain block-LOD/detail-gating tradeoff (sim.render.cull
   stays for future ENTITY culling; sim.render.layers.terrain keeps its
   detail?/block params, this ns simply always passes full bounds / true / 1).

   INVALIDATION is the pathgrid/regions/fog trick one layer up: tile/set-tile
   returns a NEW grid map, so (identical? grid cached-grid) is false exactly
   when terrain changed and never otherwise. On a miss the two grids are diffed
   and only the cells around each change are repainted (`dirty-rects`), so mining
   costs a small patch, not the whole map. Rock fog is a pure function of the SAME
   grid, so it bakes into the same texture under the same key; breaking into a sealed
   cave uncovers cells far from the one that was dug, so the diff covers it too.

   TWO-CALL API (the begin/end nesting gotcha): `ensure!` re-renders on a miss
   and must run BEFORE the world batch's begin (it binds the FBO and uses its
   own SpriteBatch); `draw` blits the cached quad and runs INSIDE the world
   batch like any layer. GL-resource-owning ns (like sim.render.sprites), so
   state is a defonce atom touched only on the GL thread.

   Y-FLIP: the FBO camera is y-up over map world-pixels, so the layers' own
   (height-1-y) flip paints the same image the live path painted; an FBO
   texture is then sampled upside down by SpriteBatch convention, so the blit
   goes through a TextureRegion flipped vertically, net flip identity.

   Baked at tile-size (32) px per tile: a 250 x 250 map is already 8000 px square, near the
   largest texture there can be. Close up sim.render.sharp draws finer pieces over it, and
   this picture shows only until they are ready. Terrain is static here: water is baked as
   plain color, and what moves on it is drawn over the blit (sim.render.layers.water)."
  (:require
   [sim.derived               :as derived]
   [sim.fog                   :as fog]
   [sim.render.detail         :as detail]
   [sim.render.ground         :as ground]
   [sim.render.layers.fog     :as fog-layer]
   [sim.render.layers.rock    :as rock]
   [sim.render.layers.terrain :as terrain])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 OrthographicCamera Pixmap$Format
                              Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (com.badlogic.gdx.graphics.glutils FrameBuffer)
   (com.badlogic.gdx.math Matrix4)))

(set! *warn-on-reflection* true)

(defonce ^{:private true
           :doc "{:grid <cached grid> :seed <its ground seed> :fbo :region :batch :w-px :h-px} or nil.
                 GL-thread only; defonce so resources survive hot reloads."}
  cache
  (atom nil))

(defn- alloc!
  "Allocate the FBO + its dedicated batch + the v-flipped region for a map of
   `w-px` x `h-px` world pixels, disposing any previous allocation (a NEW WORLD
   with different dims lands here). :grid nil forces the first render."
  [{:keys [^FrameBuffer fbo ^SpriteBatch batch] :as _old} w-px h-px]
  (when fbo (.dispose fbo))
  (let [fbo    (FrameBuffer. Pixmap$Format/RGBA8888 (int w-px) (int h-px) false)
        region (doto (TextureRegion. ^Texture (.getColorBufferTexture fbo))
                 (.flip false true))]
    {:grid   nil
     :fbo    fbo
     :region region
     :batch  (or batch (SpriteBatch.))
     :w-px   (long w-px)
     :h-px   (long h-px)}))

(def ^:const ^:private max-patches
  "Most changed cells worth patching one by one; past this (a new map, a loaded
   save) one full bake is simpler and no slower."
  256)

(def ^:const ^:private reach "How many cells out a cell's picture looks." 2)

(defn- area ^long [[x0 y0 x1 y1]] (* (inc (- (long x1) (long x0))) (inc (- (long y1) (long y0)))))

(defn- merged
  "`rects` with `rect` in them, as part of another where the two together are no more to paint than
   singly. When somebody breaks into a cave, hundreds lie all but on top of each other."
  [rects [x0 y0 x1 y1 :as rect]]
  (loop [k 0]
    (if (= k (count rects))
      (conj rects rect)
      (let [[a0 b0 a1 b1 :as other] (nth rects k)
            both [(min (long x0) (long a0)) (min (long y0) (long b0)) (max (long x1) (long a1)) (max (long y1) (long b1))]]
        (if (<= (area both) (+ (area rect) (area other)))
          (merged (into (subvec rects 0 k) (subvec rects (inc k))) both)      ; it may reach others now
          (recur (inc k)))))))

(defn dirty-rects
  "Pure: the inclusive [x0 y0 x1 y1] cell rects to repaint so a texture baked from
   grid `old` matches grid `new`: round every cell that changed or came into view, those of
   neighbours joined. nil when only a full bake will do (no comparable old grid, or more than
   max-patches changes).

   Each covers the changed cell and everything within `reach`, clamped to the map.
   That is exact, not a guess: rock looks one cell out for its shape and two for
   its dark edge (is my neighbor fogged, which asks what ITS neighbors see), and so do fringes
   (what ground does the rock beside me stand on). Nothing painted
   for a cell spills past its own border, so repainting a rect never disturbs the
   cells around it."
  [old new]
  (let [w (long (:width new)) h (long (:height new))]
    (when (and (map? old) (= w (:width old)) (= h (:height old)))
      (when-let [cells (derived/changed [(:tiles old) (fog/seen old)] [(:tiles new) (fog/seen new)])]
        (when (<= (.cardinality cells) (long max-patches))
          (let [rects (volatile! [])]
            (derived/each-cell cells 0
                               (fn [i]
                                 (let [x (rem (long i) w) y (quot (long i) w)]
                                   (vswap! rects merged [(max 0 (- x reach)) (max 0 (- y reach))
                                                         (min (dec w) (+ x reach)) (min (dec h) (+ y reach))]))))
            @rects))))))

(defn keep-opaque!
  "Let `batch` leave the alpha of what it paints on at 1. The default blend also mixes alpha, so
   every soft mark would thin the ground and let the window's clear color through."
  [^SpriteBatch batch]
  (.setBlendFunctionSeparate batch GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA
                             GL20/GL_ZERO GL20/GL_ONE))

(defn paint!
  "Everything of the ground in the cells of `bounds`, inside `batch`, at whatever scale its camera
   has. `rock!` puts in the rock, at the one moment for it."
  [world ^SpriteBatch batch tile-size ^Texture pixel bounds rock!]
  (.setColor batch Color/WHITE)
  (terrain/draw world batch tile-size pixel bounds true 1)
  ;; clutter sits ON the ground but UNDER the rock, which leans a little into
  ;; the open cells of an inner corner.
  (terrain/draw-clutter world batch tile-size bounds)
  (rock!)
  (fog-layer/draw world batch tile-size pixel bounds))

(def ^:const ^:private scratch-px 512)
(def ^:const ^:private most-mended "More rects than this, and all mipmaps are made anew." 12)

(defn halved
  "The pixels [x0 y0 x1 y1] (ends not in it) of the next mipmap that show any of these of the one
   before."
  [[x0 y0 x1 y1]]
  [(quot (long x0) 2) (quot (long y0) 2) (quot (inc (long x1)) 2) (quot (inc (long y1)) 2)])

(defn mendable?
  "Can the mipmaps be mended for `rects` alone? Not if they are many, or one is so large that half of
   its pixels have no room in the scratch buffer."
  [rects tile-size]
  (let [most (quot (* 2 (long scratch-px)) (long tile-size))]
    (boolean (and rects
                  (<= (count rects) (long most-mended))
                  (every? (fn [[x0 y0 x1 y1]] (and (< (- (long x1) (long x0)) most) (< (- (long y1) (long y0)) most))) rects)))))

(defonce ^:private scratch (atom nil))

(defn- scratch!
  "The buffer to draw mipmaps in; asked for with the full bake, so that it is there for the first
   cell that is dug."
  ^FrameBuffer []
  (or @scratch (reset! scratch (FrameBuffer. Pixmap$Format/RGBA8888 (int scratch-px) (int scratch-px) false))))

(defn- mend-mipmaps!
  "Bring the mipmaps up to date in the cells of `rects` alone; for the whole of a large map that
   takes longer than everything else in the frame. Each is drawn from the one before into a
   scratch buffer, every pixel the mean of four, and copied over. The last ones, where a pixel is
   several cells and the size no longer an even number, are never looked at and stay."
  [{:keys [^FrameBuffer fbo ^SpriteBatch batch w-px h-px]} rects tile-size]
  (let [^Texture tex (.getColorBufferTexture fbo)
        gl    Gdx/gl20
        ts    (long tile-size)
        side  (int scratch-px)
        ^FrameBuffer scratch (scratch!)
        only! (fn [from to]
                (.bind tex)
                (.glTexParameteri gl GL20/GL_TEXTURE_2D detail/GL_TEXTURE_BASE_LEVEL (int from))
                (.glTexParameteri gl GL20/GL_TEXTURE_2D detail/GL_TEXTURE_MAX_LEVEL (int to)))]
    (.setProjectionMatrix batch (.setToOrtho2D (Matrix4.) (float 0) (float 0) (float side) (float side)))
    (.disableBlending batch)
    (.setColor batch Color/WHITE)
    (.begin scratch)
    (loop [level 1, w (long w-px), h (long h-px)
           areas (for [[x0 y0 x1 y1] rects]           ; cells from the top; pixels from the bottom
                   [(* ts (long x0)) (- (long h-px) (* ts (inc (long y1)))) (* ts (inc (long x1))) (- (long h-px) (* ts (long y0)))])]
      (when (and (even? w) (even? h))
        (let [w (quot w 2) h (quot h 2) areas (map halved areas)]
          (only! (dec level) (dec level))
          (doseq [[x0 y0 x1 y1] areas
                  :let [x0 (long x0) y0 (long y0) wide (- (long x1) x0) high (- (long y1) y0)
                        u (fn [x] (float (/ (double x) w))) v (fn [y] (float (/ (double y) h)))]]
            (.begin batch)
            (.draw batch tex (float 0) (float 0) (float wide) (float high) (float (u x0)) (float (v y0)) (float (u x1)) (float (v y1)))
            (.end batch)
            (.bind tex)
            (.glCopyTexSubImage2D gl GL20/GL_TEXTURE_2D (int level) (int x0) (int y0) (int 0) (int 0) (int wide) (int high)))
          (recur (inc level) w h areas))))
    (.end scratch)
    (.enableBlending batch)
    (only! 0 1000)))

(defn- render!
  "Paint terrain + fog for `world` into the cache's FBO over each of `rects` (full
   detail, block 1), or over the whole map when `rects` is nil, and then make its mipmaps for
   them, so far-zoom samples cleanly instead of shimmering. Must
   run OUTSIDE any other batch's begin.

   Ground decoration (jitter, edge fringes, clutter) makes a bake cost several
   draw calls PER CELL, so a full bake is a visible hitch; its time is logged."
  [{:keys [^FrameBuffer fbo ^SpriteBatch batch w-px h-px] :as c} world tile-size ^Texture pixel rects]
  (let [t0     (System/nanoTime)
        grid   (:grid world)
        cam    (doto (OrthographicCamera.)
                 (.setToOrtho false (float w-px) (float h-px))
                 (.update))]
    (.begin fbo)
    (when (nil? rects)
      (.glClearColor Gdx/gl 0.0 0.0 0.0 1.0)
      (.glClear Gdx/gl GL20/GL_COLOR_BUFFER_BIT))
    (.setProjectionMatrix batch (.combined cam))
    (keep-opaque! batch)
    (.begin batch)
    (try (doseq [bounds (or rects [[0 0 (dec (long (:width grid))) (dec (long (:height grid)))]])]
           (paint! world batch tile-size pixel bounds #(rock/draw world batch tile-size bounds)))
         (finally (.end batch)))
    (.end fbo)
    (if (mendable? rects tile-size)
      (mend-mipmaps! c rects tile-size)
      (let [tex (.getColorBufferTexture fbo)]
        (scratch!)
        (.bind tex)
        (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D)
        (.setFilter tex Texture$TextureFilter/MipMapLinearLinear
                    Texture$TextureFilter/Linear)))
    (when (nil? rects)
      (println (format "[terrain-cache] baked %dx%d cells in %.1f ms"
                       (long (:width grid)) (long (:height grid))
                       (/ (double (- (System/nanoTime) t0)) 1e6))))))

(defn invalidate!
  "Force the NEXT `ensure!` to re-bake even though the grid is unchanged, by
   stamping a sentinel that can never be `identical?` to a real grid.

   Grid identity is the right key for terrain EDITS, but it is blind to CONTENT
   edits: retuning a terrain :color, the ground jitter, the blend priorities or a
   clutter table lives in the Def DB, which the key does not see. So the retune
   loop (edit resources/defs/*.edn -> (reload-defs!) -> look) would show nothing
   until you happened to mine a cell. user/reload-defs! calls this, which closes
   the gap; a mid-game reload re-bakes the whole map once, which is fine because
   a bake is occasional by construction.

   No-op before the first alloc (that ensure! renders anyway). GL-thread state,
   but a plain atom swap, so the REPL may call it from any thread."
  []
  (swap! cache (fn [c] (when c (assoc c :grid ::stale))))
  nil)

(defn ensure!
  "Make the cached texture current for `world`: alloc on first use or a map-size
   change, repaint what changed on a grid-identity miss, no-op otherwise (the every-frame
   fast path is one identical? check). Call BEFORE the world batch's begin
   (the FBO render pass owns the GL target while it runs). Returns what looks different from
   the last call: the rects painted, :all, or nil."
  [world tile-size ^Texture pixel]
  (let [grid (:grid world)
        w-px (long (* (long (:width grid)) (long tile-size)))
        h-px (long (* (long (:height grid)) (long tile-size)))
        c    @cache
        c    (if (and c (= (:w-px c) w-px) (= (:h-px c) h-px))
               c
               (let [c' (alloc! c w-px h-px)] (reset! cache c') c'))]
    (when-not (identical? grid (:grid c))
      ;; the ground decoration hashes off the world's seed, so another world's
      ;; texture can never be patched into this one's
      (let [seed  (ground/ground-seed world)
            rects (when (= seed (:seed c)) (dirty-rects (:grid c) grid))]
        (when-not (and rects (empty? rects))
          (swap! cache assoc :grid nil)         ; until it is done it is the picture of nothing
          (render! c world tile-size pixel rects))
        (swap! cache assoc :grid grid :seed seed)
        (if rects (seq rects) :all)))))

(defn draw
  "Blit the cached terrain+fog as ONE quad at the map's world-pixel rect; the
   world cam's pan/zoom transforms it for free. Runs inside the world batch
   like any layer. `ensure!` must have run this frame."
  [_world ^SpriteBatch batch _tile-size]
  (when-let [{:keys [^TextureRegion region w-px h-px]} @cache]
    ;; it covers all that is under it, so nothing need be mixed: under the sharp pieces the card
    ;; then never paints it at all
    (.disableBlending batch)
    (.draw batch region (float 0) (float 0) (float w-px) (float h-px))
    (.enableBlending batch)))

(defn snapshot
  "The cached terrain+fog as {:region ^TextureRegion :w-px :h-px} (the region
   already v-flipped for SpriteBatch), or nil before the first ensure!. The
   minimap's read: the whole map is ALREADY a mipmapped texture, so an
   overview costs one more blit of the same cache, not a second render path."
  []
  (when-let [{:keys [region w-px h-px]} @cache]
    {:region region :w-px w-px :h-px h-px}))
