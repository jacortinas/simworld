(ns sim.render.quads
  "The batch that everything is drawn with. To whoever draws it is a SpriteBatch like any other, but it
   holds up to eight textures at a time where SpriteBatch holds one.

   WHY. The depth sort mixes people, plants and buildings, and a pane mixes boxes, letters and faces,
   which lie on different textures. SpriteBatch hands over what it has at every change of texture: with a
   thousand people that was five thousand times a frame, and took longer than all the rest. Here every
   corner says which of the textures it is from, so it is a few dozen times. The order in which things
   are drawn is the same.

   HOW. SpriteBatch calls `switchTexture` when the next picture lies on another texture, and `flush` to
   hand over. Only those two are ours. The first writes down from where on the other texture holds.

   A SHADER OF ONE'S OWN (setShader) takes part if it is made with `corner` and `paint`. Any other
   works as it does with SpriteBatch: one texture at a time, in u_texture.

   ONE LIMIT: an array of corners given to draw in one go may have at most `most-in-one-go` pictures.

   GL thread only."
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics GL20 Mesh Texture VertexAttribute VertexAttributes$Usage)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)
   (java.lang.reflect Field)
   (java.util IdentityHashMap)))

(set! *warn-on-reflection* true)

(def ^:const ^:private capacity 8000)       ; pictures; a short cannot count more corners
(def ^:const most-in-one-go 4000)
(def ^:const ^:private places 8)            ; for textures

(def ^:private units
  "Where the textures of the places are bound. 1 to 3 belong to sim.render.layers.lighting."
  [0 4 5 6 7 8 9 10])

(def corner
  "For a vertex shader: call pass() in main."
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0; attribute float a_place;
   uniform mat4 u_projTrans; varying vec4 v_color; varying vec2 v_uv; varying float v_place;
   void pass() { v_color = a_color; v_color.a = v_color.a * (255.0 / 254.0); v_uv = a_texCoord0; v_place = a_place;
                 gl_Position = u_projTrans * a_position; }\n")

(def paint
  "For a fragment shader: paint(b) is the color of the picture at this pixel, before v_color, taken b
   halvings smaller than the card would by itself."
  (str "varying vec4 v_color; varying vec2 v_uv; varying float v_place; uniform sampler2D u_texture;"
       (apply str (for [i (range 1 places)] (str " uniform sampler2D u_place" i ";")))
       "\nvec4 paint(float b) {\n  if (v_place < 0.5) return texture2D(u_texture, v_uv, b);\n"
       (apply str (for [i (range 1 (dec places))] (str "  if (v_place < " i ".5) return texture2D(u_place" i ", v_uv, b);\n")))
       "  return texture2D(u_place" (dec places) ", v_uv, b); }\n"))

(defn- plain-shader ^ShaderProgram []
  (let [s (ShaderProgram. ^String (str corner "void main() { pass(); }")
                          ^String (str paint "void main() { gl_FragColor = v_color * paint(0.0); }"))]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of the batch does not compile: " (.getLog s)) {})))
    s))

(defn- make-mesh ^Mesh []
  (let [m     (Mesh. false (int (* 4 (long capacity))) (int (* 6 (long capacity)))
                     ^"[Lcom.badlogic.gdx.graphics.VertexAttribute;"
                     (into-array VertexAttribute [(VertexAttribute. VertexAttributes$Usage/Position 2 "a_position")
                                                  (VertexAttribute. VertexAttributes$Usage/ColorPacked 4 "a_color")
                                                  (VertexAttribute. VertexAttributes$Usage/TextureCoordinates 2 "a_texCoord0")
                                                  (VertexAttribute. VertexAttributes$Usage/Generic 1 "a_place")]))
        index (short-array (* 6 (long capacity)))]
    (dotimes [q capacity]
      (dotimes [k 6] (aset index (+ (* 6 q) k) (short (+ (* 4 q) (long (nth [0 1 2 2 3 0] k)))))))
    (.setIndices m index)
    m))

(defn with-places
  "Pure: the corners `from` (five numbers each, the first `n` numbers of it) into `to` with the place of
   their texture as a sixth. `starts` and `at` are the runs: from the number (aget starts r) on, the
   place (aget at r). Gives how many numbers were written."
  [^floats from n ^floats to [^ints starts ^ints at runs]]
  (let [n (long n) runs (long runs)]
    (loop [r 0]
      (when (< r runs)
        (let [end   (if (= (inc r) runs) n (long (aget starts (inc r))))
              place (float (aget at r))]
          (loop [i (long (aget starts r)) o (* 6 (quot i 5))]
            (when (< i end)
              (aset to o (aget from i))        ; one by one: a call for five numbers takes longer
              (aset to (+ o 1) (aget from (+ i 1)))
              (aset to (+ o 2) (aget from (+ i 2)))
              (aset to (+ o 3) (aget from (+ i 3)))
              (aset to (+ o 4) (aget from (+ i 4)))
              (aset to (+ o 5) place)
              (recur (+ i 5) (+ o 6))))
          (recur (inc r)))))
    (* 6 (quot n 5))))

(defn- place-of
  "Where `texture` is among the first `held` of `textures`, or `held` if it is not."
  ^long [^objects textures ^long held texture]
  (loop [i 0] (if (or (= i held) (identical? texture (aget textures i))) i (recur (inc i)))))

(definterface Hold
  (^void turn [^com.badlogic.gdx.graphics.Texture texture])
  (^void send [])
  (^void free []))

(defn- field ^Field [^String name]
  (doto (.getDeclaredField SpriteBatch name) (.setAccessible true)))

;; what SpriteBatch keeps to itself
(def ^:private ^Field f-idx (field "idx"))
(def ^:private ^Field f-last (field "lastTexture"))
(def ^:private ^Field f-w (field "invTexWidth"))
(def ^:private ^Field f-h (field "invTexHeight"))
(def ^:private ^Field f-vertices (field "vertices"))

(deftype ^:private Holder
  [^SpriteBatch batch ^Mesh mesh ^ShaderProgram plain ^floats corners ^floats out
   ^IdentityHashMap known                     ; shader -> does it take many textures?
   ^objects textures ^ints starts ^ints at
   ^:unsynchronized-mutable ^long held        ; how many textures
   ^:unsynchronized-mutable ^long runs]
  Hold
  (turn [this texture]
    (let [idx    (.getInt f-idx batch)
          shader (.getShader batch)
          many?  (let [k (.get known shader)]
                   (if (nil? k)
                     (let [k (.hasUniform shader "u_place1")] (.put known shader k) k)
                     k))
          place  (place-of textures held texture)]
      (if (and (pos? idx)
               (or (not many?) (= place places) (= runs (alength starts)) (> idx (* 20 (long most-in-one-go)))))
        (do (.send this) (.turn this texture))
        (let [fresh? (zero? idx)
              place  (if fresh? 0 (long place))]
          (when fresh? (set! held 0) (set! runs 0))
          (when (= place held) (aset textures place texture) (set! held (inc held)))
          (aset starts runs idx)
          (aset at runs (int place))
          (set! runs (inc runs))
          (.set f-last batch texture)
          (.setFloat f-w batch (/ (float 1.0) (float (.getWidth ^Texture texture))))
          (.setFloat f-h batch (/ (float 1.0) (float (.getHeight ^Texture texture))))))))
  (send [_]
    (let [idx (.getInt f-idx batch)]
      (when (pos? idx)
        (let [shader (.getShader batch) n (quot idx 20)]
          (set! (.-renderCalls batch) (inc (.-renderCalls batch)))
          (set! (.-totalRenderCalls batch) (inc (.-totalRenderCalls batch)))
          (when (> n (.-maxSpritesInBatch batch)) (set! (.-maxSpritesInBatch batch) (int n)))
          ;; a free place gets the first one, as the card minds an empty one; and that comes last, so
          ;; that unit 0 is the active one
          (loop [i (dec (long places))]
            (when-not (neg? i)
              (.bind ^Texture (aget textures (if (< i held) i 0)) (int (nth units i)))
              (recur (dec i))))
          (when (true? (.get known shader))
            (loop [i 1]
              (when (< i (long places))
                (.setUniformi shader (str "u_place" i) (int (nth units i)))
                (recur (inc i))))
            (.put known shader :told))
          (.setVertices mesh out 0 (int (with-places corners idx out [starts at runs])))
          (if (.isBlendingEnabled batch)
            (do (.glEnable Gdx/gl GL20/GL_BLEND)
                (when-not (= -1 (.getBlendSrcFunc batch))
                  (.glBlendFuncSeparate Gdx/gl (.getBlendSrcFunc batch) (.getBlendDstFunc batch)
                                        (.getBlendSrcFuncAlpha batch) (.getBlendDstFuncAlpha batch))))
            (.glDisable Gdx/gl GL20/GL_BLEND))
          (.render mesh shader GL20/GL_TRIANGLES (int 0) (int (* 6 n)))
          (.setInt f-idx batch 0)
          ;; whoever goes on with the same texture does not say so
          (let [last-one (.get f-last batch)]
            (java.util.Arrays/fill textures nil)
            (aset textures 0 last-one)
            (set! held 1) (set! runs 1)
            (aset starts 0 (int 0)) (aset at 0 (int 0)))))))
  (free [_] (.dispose mesh) (.dispose plain)))

(defn batch
  "A new one. Disposed of like any other."
  ^SpriteBatch []
  (let [plain  (plain-shader)
        holder (object-array 1)
        b      (proxy [SpriteBatch] [(int capacity) plain]
                 (switchTexture [texture] (.turn ^Holder (aget holder 0) texture))
                 (flush [] (when-let [h (aget holder 0)] (.send ^Holder h)))
                 (dispose [] (.free ^Holder (aget holder 0)) (let [^SpriteBatch this this] (proxy-super dispose))))]
    (aset holder 0 (Holder. b (make-mesh) plain (.get f-vertices b) (float-array (* 24 (long capacity)))
                            (IdentityHashMap.) (object-array places) (int-array 16000) (int-array 16000) 0 0))
    b))
