(ns sim.render.sharp
  "The ground close up: pieces of it at 64 or 128 pixels a tile, painted where the camera is and
   a little way ahead of it, and drawn over the picture of the whole map (sim.render.terrain-cache),
   which shows until they are ready. The same painters make both, so the two are the same ground.

   There is a fixed number of places for pieces, as many as the screen can need, and the one not
   looked at for longest is used again. Which, where and what is due: sim.render.pieces, pure.

   What takes long, the pixels of rock, is worked out by sim.render.workers from the grid as it was
   when they were asked. The rest is painted here, for `budget-ns` a frame. When a cell changes the
   old picture stays until the new cells are ready, some frames later.

   ensure! runs BEFORE the world batch begins, as it paints into textures; draw inside it. The
   pieces do not go through the batch, which would send its corners once for each of them: they
   have one mesh, sent once. GL thread only."
  (:require
   [sim.render.detail        :as detail]
   [sim.render.ground        :as ground]
   [sim.render.layers.rock   :as rock]
   [sim.render.pieces        :as pieces]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.render.workers       :as workers]
   [sim.ui-state             :as ui])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics GL20 Mesh OrthographicCamera Pixmap Pixmap$Format Texture
                              Texture$TextureFilter VertexAttribute VertexAttributes$Usage)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils FrameBuffer ShaderProgram)
   (java.util.concurrent ConcurrentLinkedQueue)))

(set! *warn-on-reflection* true)

(def ^:const ^:private budget-ns "Of a frame, for painting. One piece is always done." 2500000)
(def ^:const ^:private max-jobs "Asked of the workers at a time: few, so that the order keeps up with the camera." 8)
(def ^:const ^:private fade-ms 140.0)
(def ^:const ^:private ahead-frames "How far ahead of a moving camera to look." 24.0)

(defonce ^:private state (atom nil))     ; {:places [piece-or-nil ...] :frame :ids :camera :ahead :at :alpha}
(defonce ^:private buffers (atom []))    ; the FrameBuffer of each place, made when first used
(defonce ^:private tools (atom nil))     ; {:batch :shader :mesh :corners}
(defonce ^:private ^ConcurrentLinkedQueue ready (ConcurrentLinkedQueue.))   ; {:place :id :rock}

;; ---------------------------------------------------------------------------
;; Painting.
;; ---------------------------------------------------------------------------

(defn- buffer! ^FrameBuffer [place]
  (or (nth @buffers place nil)
      (let [n (int pieces/side)
            b (FrameBuffer. Pixmap$Format/RGBA8888 n n false)]
        (.setFilter ^Texture (.getColorBufferTexture b) Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
        (swap! buffers assoc place b)
        b)))

(defn- ask!
  "Have the rock worked out for what is due of the piece at `place`."
  [place world n]
  (let [{:keys [ids places]} @state
        id    (inc (long ids))
        grid  (:grid world)
        piece (pieces/begin (nth places place) id grid)
        cells (:cells (:job piece))
        seed  (ground/ground-seed world)]
    (swap! state #(-> % (assoc :ids id) (assoc-in [:places place] piece)))
    (workers/submit!
     (fn []
       (.add ready {:place place :id id
                    :rock  (try (rock/pixels grid seed cells n false)
                                (catch Throwable e (.printStackTrace e)))})))))

(defn- paint!
  "The cells of its job into the piece at `place`."
  [place world tile-size ^Texture pixel ^Pixmap pix]
  (let [{:keys [job whole? name] :as piece} (get-in @state [:places place])
        {:keys [grid cells]} job
        ^SpriteBatch batch (:batch @tools)
        fbo   (buffer! place)
        ts    (double tile-size)
        n     (pieces/across (first name))
        [x0 y0] (pieces/cells name)
        cam   (doto (OrthographicCamera. (float (* ts n)) (float (* ts n)))
                (-> .position (.set (float (* ts (+ (long x0) (/ n 2.0)))) (float (* ts (- (long (:height grid)) (long y0) (/ n 2.0)))) (float 0)))
                (.update))
        world (assoc world :grid grid)]
    (.begin fbo)
    (when-not whole?
      (.glClearColor Gdx/gl 0.0 0.0 0.0 1.0)
      (.glClear Gdx/gl GL20/GL_COLOR_BUFFER_BIT))
    (.setProjectionMatrix batch (.combined cam))
    (terrain-cache/keep-opaque! batch)
    (.begin batch)
    (try (terrain-cache/paint! world batch tile-size pixel cells
                               #(when pix (rock/paint! batch tile-size (:height grid) cells pix)))
         (finally (.end batch)))
    (.end fbo)
    (swap! state assoc-in [:places place] (pieces/done piece))))

(defn- paint-ready!
  "Paint what the workers have done, as long as there is time."
  [world tile-size pixel]
  (let [t0 (System/nanoTime)]
    (loop [painted? false]
      (when (or (not painted?) (< (- (System/nanoTime) t0) (long budget-ns)))
        (when-let [{:keys [place id ^Pixmap rock]} (.poll ready)]
          (if (= id (get-in @state [:places place :job :id]))
            (do (paint! place world tile-size pixel rock) (recur true))
            (do (some-> rock .dispose) (recur painted?))))))))

;; ---------------------------------------------------------------------------
;; Every frame.
;; ---------------------------------------------------------------------------

(def ^:private vertex
  "attribute vec4 a_position; attribute vec2 a_texCoord0; attribute float a_alpha;
   uniform mat4 u_projTrans; varying vec2 v_uv; varying float v_alpha;
   void main() { v_uv = a_texCoord0; v_alpha = a_alpha; gl_Position = u_projTrans * a_position; }")

(def ^:private fragment
  "#ifdef GL_ES
   precision highp float;
   #endif
   varying vec2 v_uv; varying float v_alpha; uniform sampler2D u_texture;
   void main() { gl_FragColor = vec4(texture2D(u_texture, v_uv).rgb, v_alpha); }")

(defn- make-tools []
  (let [s (ShaderProgram. ^String vertex ^String fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of the ground does not compile: " (.getLog s)) {})))
    {:batch (SpriteBatch.) :shader s}))

(defn- ensure-places!
  "Room for as many pieces as this window can need, and all of them empty if there was not."
  []
  (let [g Gdx/graphics
        n (pieces/room-for detail/ground-sizes (.getBackBufferWidth g) (.getBackBufferHeight g))]
    (when-not @tools (reset! tools (make-tools)))
    (when (< (count (:places @state)) n)
      (some-> ^Mesh (:mesh @tools) .dispose)
      (swap! tools assoc
             :mesh (Mesh. false (int (* 6 n)) (int 0)
                          ^"[Lcom.badlogic.gdx.graphics.VertexAttribute;"
                          (into-array VertexAttribute
                                      [(VertexAttribute. VertexAttributes$Usage/Position 2 "a_position")
                                       (VertexAttribute. VertexAttributes$Usage/TextureCoordinates 2 "a_texCoord0")
                                       (VertexAttribute. VertexAttributes$Usage/Generic 1 "a_alpha")]))
             :corners (float-array (* 6 5 n)))
      (swap! buffers #(into % (repeat (- n (count %)) nil)))
      (swap! state (fn [s] (merge {:frame 0 :ids 0 :ahead [0.0 0.0]} s {:places (into (vec (:places s)) (repeat (- n (count (:places s))) nil))}))))))

(defn- follow
  "`state` with where the camera is heading, in cells for `ahead-frames`, smoothed."
  [{:keys [camera ahead] :as state} {:keys [x y zoom]} tile-size]
  (let [go   (fn [now was old] (+ (* 0.7 (double old))
                                  (* 0.3 (/ (* (double ahead-frames) (- (double now) (double was))) (double tile-size)))))
        same (= zoom (:zoom camera))
        [ax ay] ahead]
    (assoc state
           :camera {:x x :y y :zoom zoom}
           :ahead (if same [(go x (:x camera) ax) (go (- (double y)) (- (double (:y camera))) ay)] [0.0 0.0]))))

(defn- come-in
  "`piece` a little further in if it is in sight, `ms` after the last frame. One that is ready
   before anybody sees it is there at once when it comes into view."
  [{:keys [whole? alpha] :as piece} seen? ms]
  (assoc piece :alpha (cond (not whole?) 0.0
                            seen?        (min 1.0 (+ (double alpha) (/ (double ms) (double fade-ms))))
                            :else        1.0)))

(defn ensure!
  "Get on with the pieces that the camera sees or soon will. `changed` is what the picture of the
   whole map had to paint again (terrain-cache/ensure!): rects, :all or nil."
  [world tile-size ^Texture pixel vw vh changed]
  (let [density (detail/ground-density @detail/now)]
    (when (or density @state)
      (ensure-places!)
      (let [cam    (ui/camera)
            {:keys [width height]} (:grid world)
            size   [width height]
            now    (System/nanoTime)
            ms     (min 50.0 (/ (- now (long (:at @state now))) 1e6))
            view   (pieces/view cam vw vh tile-size height)]
        (cond
          (= :all changed) (swap! state update :places #(mapv (constantly nil) %))
          changed          (swap! state update :places (partial mapv #(some-> % (pieces/soil changed)))))
        (swap! state #(-> % (follow cam tile-size) (update :frame inc) (assoc :at now)
                          (update :alpha (fn [a] (max 0.0 (min 1.0 ((if density + -) (double (or a 0.0)) (/ ms (double fade-ms)))))))))
        (paint-ready! world tile-size pixel)
        (when density
          (let [{:keys [seen soon] :as want} (pieces/wanted density view (:ahead @state) size)
                seen?   (set seen)
                other?  (not= density (:density @state))      ; the finer or coarser ones come in over the last
                {:keys [frame places]} @state
                whole   (into #{} (comp (filter #(and % (:whole? %) (<= 1.0 (double (:alpha %))))) (map :name)) places)
                covered (every? whole seen)
                in-view (fn [piece] (pieces/both (pieces/cells (:name piece)) (mapv #(long (Math/floor (double %))) view)))
                backing (when-not covered (into [] (comp (remove nil?) (filter :whole?) (remove #(= density (first (:name %)))) (filter in-view) (map :name)) places))
                back?   (set backing)]
            (doseq [[place name] (pieces/give-places places want backing)]
              (swap! state assoc-in [:places place] (pieces/fresh name size)))
            (swap! state assoc :density density)
            (swap! state update :places
                   (partial mapv (fn [{:keys [name] :as p}]
                                   (when p
                                     (cond-> (come-in (if (and other? (seen? name)) (assoc p :alpha 0.0) p) (seen? name) ms)
                                       (or (seen? name) (back? name)) (assoc :seen frame))))))
            (let [at    (into {} (keep-indexed (fn [i p] (when p [(:name p) i]))) (:places @state))
                  busy  (count (filter :job (:places @state)))]
              (doseq [place (take (- (long max-jobs) busy)
                                  (filter (fn [i] (let [p (nth (:places @state) i)] (and (:due p) (not (:job p)))))
                                          (keep at (concat seen soon))))]
                (ask! place world density)))))))))

(defn- corners!
  "Six corners for `cells` of the piece called `name`, from the `i`th on."
  [^floats out i name [cx0 cy0 cx1 cy1] tile-size height alpha]
  (let [[x0 y0] (pieces/cells name)
        n    (double (pieces/across (first name)))
        ts   (double tile-size)
        left (double cx0) right (inc (double cx1)) top (double cy0) bottom (inc (double cy1))
        put  (fn [k x y]
               (let [k (* 5 (+ (long i) (long k)))]
                 (aset out k (float (* ts (double x))))
                 (aset out (+ k 1) (float (* ts (- (double height) (double y)))))
                 (aset out (+ k 2) (float (/ (- (double x) (double x0)) n)))
                 (aset out (+ k 3) (float (- 1.0 (/ (- (double y) (double y0)) n))))
                 (aset out (+ k 4) (float alpha))))]
    (put 0 left bottom) (put 1 left top) (put 2 right top)
    (put 3 right top) (put 4 right bottom) (put 5 left bottom)))

(defn draw
  "The pieces in sight, over the picture of the whole map that `batch` has just drawn."
  [world ^SpriteBatch batch tile-size]
  (let [{:keys [places frame alpha]} @state
        {:keys [width height]} (:grid world)
        now?  (detail/ground-density @detail/now)
        all   (double (or alpha 0.0))]
    (when (pos? all)
      (let [{:keys [^ShaderProgram shader ^Mesh mesh ^floats corners]} @tools
            shown (->> (map-indexed vector places)
                       (filter (fn [[_ p]] (and p (:whole? p) (pos? (double (:alpha p))) (or (nil? now?) (= frame (:seen p))))))
                       ;; the other density lies under this one
                       (sort-by (fn [[i p]] [(if (= now? (first (:name p))) 1 0) i])))]
        (when (seq shown)
          (.end batch)
          (doseq [[k [_ p]] (map-indexed vector shown)]
            (corners! corners (* 6 (long k)) (:name p) (pieces/both (pieces/cells (:name p)) [0 0 (dec (long width)) (dec (long height))])
                      tile-size height (* all (double (:alpha p)))))
          (.setVertices mesh corners 0 (* 30 (count shown)))
          (.glBlendFunc Gdx/gl GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA)
          (.bind shader)
          (.setUniformMatrix shader "u_projTrans" (.getProjectionMatrix batch))
          (.setUniformi shader "u_texture" (int 0))
          (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
          (.bind mesh shader)
          (doseq [[k [place p]] (map-indexed vector shown)]
            ;; what is there for good covers the coarser ground, which then costs nothing
            (if (= 1.0 (* all (double (:alpha p)))) (.glDisable Gdx/gl GL20/GL_BLEND) (.glEnable Gdx/gl GL20/GL_BLEND))
            (.bind ^Texture (.getColorBufferTexture ^FrameBuffer (nth @buffers place)))
            (.render mesh shader GL20/GL_TRIANGLES (int (* 6 (long k))) (int 6) false))
          (.unbind mesh shader)
          (.begin batch))))))

(defn dispose! []
  (doseq [^FrameBuffer b @buffers] (some-> b .dispose))
  (when-let [{:keys [^SpriteBatch batch ^ShaderProgram shader ^Mesh mesh]} @tools]
    (.dispose batch) (.dispose shader) (some-> mesh .dispose))
  (reset! buffers [])
  (reset! tools nil)
  (reset! state nil))
