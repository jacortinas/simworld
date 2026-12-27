(ns sim.render.layers.trails
  "Worn grass (sim.trails), drawn over the baked ground and under everything else. It is one
   quad and a small picture of the map with one pixel a cell, as the moving water is: baked
   into the ground, every footstep would have to be painted again.

   A faint thing on purpose, for the player should want to build something better. The grass
   goes thin in patches, which grow together where more people walk, and the earth between them
   is never drawn at its full color.

   WHERE THERE IS GRASS the baked ground itself says: it is greener than it is red or blue. So
   the earth, stone or water that creeps over the edge of a cell keeps its own look."
  (:require
   [sim.plug                 :as plug]
   [sim.render.patches       :as patches]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.trails               :as trails])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks from one look at the trails to the next: they change slowly." 250)

(defn wear
  "How worn every cell is, 0 to 255, in tile order; nil if none is."
  ^bytes [{:keys [grid] :as world}]
  (let [width (long (:width grid))
        cells (byte-array (* width (long (:height grid))))]
    (when (reduce (fn [any? [x y :as cell]]
                    (let [w (Math/round (* 255.0 (trails/worn world cell)))]
                      (aset cells (+ (long x) (* width (long y))) (unchecked-byte w))
                      (or any? (pos? w))))
                  false
                  (keys (:trails world)))
      cells)))

(def ^:private vertex
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0;
   uniform mat4 u_projTrans; varying vec2 v_uv;
   void main() { v_uv = a_texCoord0; gl_Position = u_projTrans * a_position; }")

(def ^:private fragment
  "u_texture has the wear of every cell. `at` counts cells, y down."
  "#ifdef GL_ES
   precision highp float;
   #endif
   varying vec2 v_uv;
   uniform sampler2D u_texture; uniform sampler2D u_ground; uniform vec2 u_cells;

   float hash(vec2 p) { vec3 q = fract(vec3(p.xyx) * vec3(0.1031, 0.1030, 0.0973)); q += dot(q, q.yzx + 33.33);
                        return fract((q.x + q.y) * q.z); }
   float noise(vec2 p) {
     vec2 i = floor(p); vec2 f = p - i; f = f * f * (3.0 - 2.0 * f); vec2 e = vec2(1.0, 0.0);
     return mix(mix(hash(i), hash(i + e.xy), f.x), mix(hash(i + e.yx), hash(i + e.xx), f.x), f.y);
   }
   float worn(vec2 at) { return texture2D(u_texture, at / u_cells).r; }

   void main() {
     vec2 at = v_uv * u_cells;
     // most of the map ends here, for the price of four looks
     if (worn(at + vec2(0.6, 0.6)) + worn(at + vec2(-0.6, 0.6)) + worn(at + vec2(0.6, -0.6)) + worn(at - vec2(0.6, 0.6)) < 0.01) discard;
     // four looks round about, so that no cell shows; and never quite there, so that no edge is straight
     vec2 by = at + 0.55 * (vec2(noise(at * 1.3), noise(at * 1.3 + 31.7)) - 0.5);
     float w = 0.25 * (worn(by + vec2(0.3, 0.3)) + worn(by + vec2(-0.3, 0.3)) + worn(by + vec2(0.3, -0.3)) + worn(by - vec2(0.3, 0.3)));
     if (w < 0.01) discard;
     vec3 ground = texture2D(u_ground, vec2(v_uv.x, 1.0 - v_uv.y)).rgb;
     float grass = smoothstep(0.01, 0.06, ground.g - max(ground.r, ground.b));
     float patches = 0.6 * noise(at * 2.3 + 7.1) + 0.4 * noise(at * 6.1);
     float bare = smoothstep(0.08, 0.80, w + 0.45 * (patches - 0.5));
     gl_FragColor = vec4(0.53, 0.47, 0.32, 0.55 * grass * bare * smoothstep(0.0, 0.15, w));
   }")

(defonce ^:private shader (atom nil))
(defonce ^:private mask (atom nil))      ; {:grid :look :texture :patches}, no :texture without trails

(defn- make-shader ^ShaderProgram []
  (let [s (ShaderProgram. ^String vertex ^String fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of the trails does not compile: " (.getLog s)) {})))
    s))

(defn- texture ^Texture [{:keys [width height]} ^bytes cells]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN))]
    (dotimes [i (alength cells)]
      (.put buf i (unchecked-int (bit-or (bit-shift-left (bit-and 255 (aget cells i)) 24) 255))))
    (let [t (Texture. pix)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pix)
      t)))

(defn- mask-of ^Texture [{:keys [grid clock] :as world}]
  (let [look (quot (long (or clock 0)) (long every))]
    (when-not (and (identical? grid (:grid @mask)) (= look (:look @mask)))
      (some-> ^Texture (:texture @mask) .dispose)
      (let [cells (wear world)]
        (reset! mask {:grid grid :look look :texture (some->> cells (texture grid))
                     :patches (some-> cells (patches/covering (:width grid)))})))
    (:texture @mask)))

(defn- draw [{:keys [world ^SpriteBatch batch tile-size bounds]}]
  (when-let [cells (mask-of world)]
    (when-let [^Texture ground (some-> ^TextureRegion (:region (terrain-cache/snapshot)) .getTexture)]
      (let [^ShaderProgram s (or @shader (reset! shader (make-shader)))
            {:keys [width height]} (:grid world)
            ts (double tile-size)]
        (.setShader batch s)
        (.setUniformf s "u_cells" (float width) (float height))
        (.setUniformi s "u_ground" (int 1))
        (.bind ground (int 1))
        (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
        (.setColor batch Color/WHITE)
        (patches/draw! batch cells (:patches @mask) bounds width height ts)
        (.setShader batch nil)))))

(defn- dispose! []
  (some-> ^ShaderProgram @shader .dispose)
  (some-> ^Texture (:texture @mask) .dispose)
  (reset! shader nil)
  (reset! mask nil))

(plug/add! :layer {:id :trails :at :land :draw draw :dispose! dispose!})
