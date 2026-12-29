(ns sim.render.far
  "Far away: goods, plants and buildings from pictures of whole blocks, which cost one quad for
   thousands of things. sim.render.scenery says what is in them and which are due.

   The pictures are made by the same painters that draw close up, `px` pixels a tile, with
   nothing behind them. Many lie side by side on a page, which has mipmaps like any other picture.
   They are begun when the camera comes near to the level where they are used
   (detail/far-soon), a few milliseconds in each frame, the middle of the view first. From then on
   what has changed is noted at any zoom, or whoever had played for an hour close up would pay
   for all of that hour in the frame in which they look from afar. If they are
   not ready, as after a jump, all is drawn one by one until they are. One that no longer holds
   is shown until the new one is painted, some frames later at most.

   Color on a page is already multiplied by how much it covers, or the edges of everything would be
   dark; hence lighting/on-pictures!.

   ensure! runs BEFORE the world batch begins, as it paints into textures; draw inside it. GL
   thread only."
  (:require
   [sim.render.detail          :as detail]
   [sim.render.layers.items    :as items]
   [sim.render.layers.lighting :as lighting]
   [sim.render.layers.standing :as standing]
   [sim.render.scenery         :as scenery]
   [sim.render.bodies          :as bodies]
   [sim.render.blocks          :as blocks]
   [sim.render.sprites         :as sprites])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 OrthographicCamera Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils FrameBuffer)))

(set! *warn-on-reflection* true)

(def ^:const ^:private px "Pixels a tile: a little more than is ever shown." 16)
(def ^:const ^:private page-blocks "On one side of a page." 4)
(def ^:const ^:private page-cells (* page-blocks blocks/side))
(def ^:const ^:private budget-ns "Of a frame, for painting. One picture is always done." 1500000)

(defonce ^:private state (atom nil))     ; {:plan :pages {[px py] FrameBuffer} :shown?}
(defonce ^:private painter (atom nil))   ; a SpriteBatch of our own

(defn- clear! []
  (.glClearColor Gdx/gl 0.0 0.0 0.0 0.0)
  (.glClear Gdx/gl GL20/GL_COLOR_BUFFER_BIT))

(defn- page!
  "The page that block `n` is on, [name FrameBuffer]."
  [index n]
  (let [[x y] (blocks/cells-of index n)
        name  [(quot (long x) page-cells) (quot (long y) page-cells)]]
    (when-not (get-in @state [:pages name])
      (let [side (int (* px page-cells))
            b    (FrameBuffer. Pixmap$Format/RGBA8888 side side false)]
        (.setFilter ^Texture (.getColorBufferTexture b) Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear)
        (.begin b) (clear!) (.end b)
        (swap! state assoc-in [:pages name] b)))
    [name (get-in @state [:pages name])]))

(defn- paint-block!
  "Block `n` anew, into the page that has begun."
  [world ^SpriteBatch batch tile-size index n {:keys [goods standing]}]
  (let [[x y] (blocks/cells-of index n)
        height (long (:height (:grid world)))
        side   (* px (long blocks/side))
        ;; the page is upside down in memory, like every buffer: its first row is the lowest
        left   (* px (rem (long x) page-cells))
        low    (* px (- page-cells (rem (long y) page-cells) (long blocks/side)))]
    (.glScissor Gdx/gl (int left) (int low) (int side) (int side))
    (clear!)
    (doseq [e goods] (items/draw-one batch e tile-size height))
    (standing/draw world batch (bodies/in-order standing) tile-size height 0)
    (.flush batch)))

(defn- paint-page!
  "The pictures `todo`, [[n things] ...], all on the page `fbo` called `name`."
  [world tile-size index [[page-x page-y] ^FrameBuffer fbo] todo]
  (let [^SpriteBatch batch (or @painter (reset! painter (SpriteBatch.)))
        ts     (double tile-size)
        wide   (* ts page-cells)
        height (double (:height (:grid world)))
        cam    (doto (OrthographicCamera. (float wide) (float wide))
                 (-> .position (.set (float (* wide (+ 0.5 (long page-x))))
                                     (float (- (* ts height) (* wide (+ 0.5 (long page-y))))) (float 0)))
                 (.update))]
    (.begin fbo)
    (.setProjectionMatrix batch (.combined cam))
    (.setBlendFunctionSeparate batch GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA GL20/GL_ONE GL20/GL_ONE_MINUS_SRC_ALPHA)
    (.setColor batch Color/WHITE)
    (.glEnable Gdx/gl GL20/GL_SCISSOR_TEST)
    (.begin batch)
    (try (doseq [[n things] todo] (paint-block! world batch tile-size index n things))
         (finally (.end batch)))                ; or no picture could ever be painted again, of no other world either
    (.glDisable Gdx/gl GL20/GL_SCISSOR_TEST)
    (.end fbo)
    (.bind (.getColorBufferTexture fbo))
    (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D)))

(defn- paint-due!
  "Paint what is due, a page at a time, as long as there is time."
  [world tile-size view]
  (let [t0 (System/nanoTime)]
    (loop [due (scenery/next-ones (:plan @state) view)]
      (when-let [n (first due)]
        (let [{:keys [index]} (:plan @state)
              page   (page! index n)
              things (scenery/in-block world index n)]
          (paint-page! world tile-size index page [[n things]])
          (swap! state update :plan scenery/painted world n things)
          (when (< (- (System/nanoTime) t0) (long budget-ns)) (recur (rest due))))))))

(defn- dispose-pages! []
  (doseq [^FrameBuffer b (vals (:pages @state))] (.dispose b))
  (swap! state assoc :pages {}))

(defn ensure!
  "Get on with the pictures if they are needed now or soon, for the cells `view`. True if this
   frame is to be drawn from them."
  [world tile-size view]
  (let [{:keys [far?]} @detail/now
        {:keys [plan]} @state
        soon? (or far? (< (double (:px @detail/now)) (double detail/far-soon)))]
    (when (and (sprites/made) (or soon? plan))
      (let [now (scenery/caught-up plan world (sprites/made))]
        (when-not (identical? (:from plan) (:from now)) (dispose-pages!))
        (swap! state assoc :plan now)
        (when soon? (paint-due! world tile-size view))
        (boolean (and far? (scenery/ready? (:plan @state) view)))))))

(defn draw
  "The pictures of the cells `view`, dimmed and lit like the bodies they show."
  [world ^SpriteBatch batch tile-size [x0 y0 x1 y1]]
  (let [ts     (double tile-size)
        wide   (* ts page-cells)
        height (double (:height (:grid world)))]
    (lighting/on-pictures! batch)
    (doseq [[[px py] ^FrameBuffer b] (:pages @state)
            :let [px (long px) py (long py)]
            :when (and (<= (quot (long x0) page-cells) px (quot (long x1) page-cells))
                       (<= (quot (long y0) page-cells) py (quot (long y1) page-cells)))]
      (.draw batch ^Texture (.getColorBufferTexture b)
             (float (* wide px)) (float (- (* ts height) (* wide (inc py)))) (float wide) (float wide)
             (float 0) (float 0) (float 1) (float 1)))
    (lighting/on-bodies! batch)))

(defn forget!
  "Have all pictures made anew."
  []
  (dispose-pages!)
  (reset! state nil))

(defn dispose! []
  (forget!)
  (some-> ^SpriteBatch @painter .dispose)
  (reset! painter nil))
