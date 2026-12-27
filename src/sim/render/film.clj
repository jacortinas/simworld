(ns sim.render.film
  "Something thin that lies over many cells, more on one and less on another: worn grass, burnt
   ground, air that glows. It is one small picture of the map with one byte a cell, and a shader
   that makes something of it for every pixel, so that no cell shows and nothing has to be painted
   into the ground.

   `film` takes
     :cells (fn [world])  the bytes, 0 to 255 in tile order; nil if there is nothing anywhere
     :look  (fn [world])  they are asked for again when this is another value, or the grid is
     :paint               GLSL, the body of  vec4 paint(vec2 at, float w, vec3 ground)
   where `at` counts cells, y down, w is how much there is, 0 to 1, and `ground` the baked color
   of the land there. It can use noise(vec2) and u_time, in seconds of the world."
  (:require
   [sim.render.patches       :as patches]
   [sim.render.terrain-cache :as terrain-cache])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

(def ^:private vertex
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0;
   uniform mat4 u_projTrans; varying vec2 v_uv;
   void main() { v_uv = a_texCoord0; gl_Position = u_projTrans * a_position; }")

(defn- fragment [paint]
  (str "#ifdef GL_ES
   precision highp float;
   #endif
   varying vec2 v_uv;
   uniform sampler2D u_texture; uniform sampler2D u_ground; uniform vec2 u_cells; uniform float u_time;

   float hash(vec2 p) { vec3 q = fract(vec3(p.xyx) * vec3(0.1031, 0.1030, 0.0973)); q += dot(q, q.yzx + 33.33);
                        return fract((q.x + q.y) * q.z); }
   float noise(vec2 p) {
     vec2 i = floor(p); vec2 f = p - i; f = f * f * (3.0 - 2.0 * f); vec2 e = vec2(1.0, 0.0);
     return mix(mix(hash(i), hash(i + e.xy), f.x), mix(hash(i + e.yx), hash(i + e.xx), f.x), f.y);
   }
   float there(vec2 at) { return texture2D(u_texture, at / u_cells).r; }

   vec4 paint(vec2 at, float w, vec3 ground) {" paint "}

   void main() {
     vec2 at = v_uv * u_cells;
     // most of the map ends here, for the price of four looks
     if (there(at + vec2(0.6, 0.6)) + there(at + vec2(-0.6, 0.6)) + there(at + vec2(0.6, -0.6)) + there(at - vec2(0.6, 0.6)) < 0.01) discard;
     // four looks round about, so that no cell shows; and never quite there, so that no edge is straight
     vec2 by = at + 0.55 * (vec2(noise(at * 1.3), noise(at * 1.3 + 31.7)) - 0.5);
     float w = 0.25 * (there(by + vec2(0.3, 0.3)) + there(by + vec2(-0.3, 0.3)) + there(by + vec2(0.3, -0.3)) + there(by - vec2(0.3, 0.3)));
     if (w < 0.01) discard;
     gl_FragColor = paint(at, w, texture2D(u_ground, vec2(v_uv.x, 1.0 - v_uv.y)).rgb);
   }"))

(defn- make-shader ^ShaderProgram [paint]
  (let [s (ShaderProgram. ^String vertex ^String (fragment paint))]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of a film does not compile: " (.getLog s)) {})))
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

(defn- brought-up
  "`now`, what is kept of a film, as it has to be for `world`."
  [now {:keys [cells look]} {:keys [grid] :as world}]
  (let [seen (look world)]
    (if (and (identical? grid (:grid now)) (= seen (:look now)))
      now
      (let [there (cells world)]
        (some-> ^Texture (:texture now) .dispose)
        (assoc now :grid grid :look seen
               :texture (some->> there (texture grid))
               :patches (some-> there (patches/covering (:width grid))))))))

(defn- draw! [kept film {:keys [world ^SpriteBatch batch tile-size bounds now-ms]}]
  (when-let [picture (:texture (swap! kept brought-up film world))]
    (when-let [^Texture ground (some-> ^TextureRegion (:region (terrain-cache/snapshot)) .getTexture)]
      (let [^ShaderProgram s (:shader (swap! kept update :shader #(or % (make-shader (:paint film)))))
            {:keys [width height]} (:grid world)]
        (.setShader batch s)
        (.setUniformf s "u_cells" (float width) (float height))
        ;; What a film does not ask for, its shader has not got. The time goes round and round, as
        ;; a float cannot count the seconds of a long game.
        (when (.hasUniform s "u_time") (.setUniformf s "u_time" (float (/ (rem (long now-ms) 1000000) 1000.0))))
        (when (.hasUniform s "u_ground") (.setUniformi s "u_ground" (int 1)))
        (.bind ground (int 1))
        (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
        (.setColor batch Color/WHITE)
        (patches/draw! batch picture (:patches @kept) bounds width height (double tile-size))
        (.setShader batch nil)))))

(defn- dispose! [kept]
  (some-> ^ShaderProgram (:shader @kept) .dispose)
  (some-> ^Texture (:texture @kept) .dispose)
  (reset! kept nil))

(defn film
  "See the namespace. {:draw :dispose!}, what the point :layer wants."
  [parts]
  (let [kept (atom nil)]                     ; {:grid :look :texture :patches :shader}
    {:draw #(draw! kept parts %) :dispose! #(dispose! kept)}))

(defn cells-of
  "PURE: the bytes for a film of a grid, from [[cell share] ...], shares 0 to 1; nil if all are 0."
  ^bytes [{:keys [width height]} shares]
  (let [width (long width)
        cells (byte-array (* width (long height)))]
    (when (reduce (fn [any? [[x y] share]]
                    (let [w (Math/round (* 255.0 (double share)))]
                      (aset cells (+ (long x) (* width (long y))) (unchecked-byte w))
                      (or any? (pos? w))))
                  false shares)
      cells)))
