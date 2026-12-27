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
   [sim.fog                   :as fog]
   [sim.render.ground         :as ground]
   [sim.render.layers.fog     :as fog-layer]
   [sim.render.layers.rock    :as rock]
   [sim.render.layers.terrain :as terrain])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 OrthographicCamera Pixmap$Format
                              Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (com.badlogic.gdx.graphics.glutils FrameBuffer)))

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

(defn dirty-rects
  "Pure: the inclusive [x0 y0 x1 y1] cell rects to repaint so a texture baked from
   grid `old` matches grid `new`, one per cell that changed or came into view, or nil when
   only a full bake will do (no comparable old grid, or more than max-patches changes).

   Each rect is the changed cell and everything within `reach`, clamped to the map.
   That is exact, not a guess: rock looks one cell out for its shape and two for
   its dark edge (is my neighbor fogged, which asks what ITS neighbors see), and so do fringes
   (what ground does the rock beside me stand on). Nothing painted
   for a cell spills past its own border, so repainting a rect never disturbs the
   cells around it."
  [old new]
  (let [w (long (:width new)) h (long (:height new))]
    (when (and (map? old) (= w (:width old)) (= h (:height old)))
      (let [^Iterable ta (:tiles old)
            ^Iterable tb (:tiles new)
            ia (.iterator ta)
            ib (.iterator tb)
            ^booleans sa (fog/seen old)
            ^booleans sb (fog/seen new)]
        (loop [i 0 rects []]
          (cond
            (not (.hasNext ib)) rects
            (and (identical? (.next ia) (.next ib)) (= (aget sa i) (aget sb i))) (recur (inc i) rects)
            (= (count rects) (long max-patches)) nil
            :else
            (let [x (rem i w) y (quot i w)]
              (recur (inc i)
                     (conj rects [(max 0 (- x reach)) (max 0 (- y reach))
                                  (min (dec w) (+ x reach)) (min (dec h) (+ y reach))])))))))))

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

(defn- render!
  "Paint terrain + fog for `world` into the cache's FBO over each of `rects` (full
   detail, block 1), or over the whole map when `rects` is nil, then regenerate
   the texture's mipmaps so far-zoom samples cleanly instead of shimmering. Must
   run OUTSIDE any other batch's begin.

   Ground decoration (jitter, edge fringes, clutter) makes a bake cost several
   draw calls PER CELL, so a full bake is a visible hitch; its time is logged."
  [{:keys [^FrameBuffer fbo ^SpriteBatch batch w-px h-px]} world tile-size ^Texture pixel rects]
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
    (doseq [bounds (or rects [[0 0 (dec (long (:width grid))) (dec (long (:height grid)))]])]
      (paint! world batch tile-size pixel bounds #(rock/draw world batch tile-size bounds)))
    (.end batch)
    (.end fbo)
    (let [tex (.getColorBufferTexture fbo)]
      (.bind tex)
      (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D)
      (.setFilter tex Texture$TextureFilter/MipMapLinearLinear
                  Texture$TextureFilter/Linear))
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
          (render! c world tile-size pixel rects))
        (swap! cache assoc :grid grid :seed seed)
        (if rects (seq rects) :all)))))

(defn draw
  "Blit the cached terrain+fog as ONE quad at the map's world-pixel rect; the
   world cam's pan/zoom transforms it for free. Runs inside the world batch
   like any layer. `ensure!` must have run this frame."
  [_world ^SpriteBatch batch _tile-size]
  (when-let [{:keys [^TextureRegion region w-px h-px]} @cache]
    (.draw batch region (float 0) (float 0) (float w-px) (float h-px))))

(defn snapshot
  "The cached terrain+fog as {:region ^TextureRegion :w-px :h-px} (the region
   already v-flipped for SpriteBatch), or nil before the first ensure!. The
   minimap's read: the whole map is ALREADY a mipmapped texture, so an
   overview costs one more blit of the same cache, not a second render path."
  []
  (when-let [{:keys [region w-px h-px]} @cache]
    {:region region :w-px w-px :h-px h-px}))
