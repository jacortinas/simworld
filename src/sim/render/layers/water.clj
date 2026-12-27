(ns sim.render.layers.water
  "Moving water, drawn over the baked ground and under everything else: whatever lies or stands
   in it is drawn later, and night and firelight fall on it as on any ground.

   A WEB OF LIGHT, as the sun makes on a real lake: ridged noise in two sizes that slide through
   each other (sim.render.water), so its lines bend, join and part, and nothing ever comes up or
   fades by itself. (Short strokes that did looked like letters, not like water.) GUSTS decide
   where it is bright and where the lake lies still. Along the shore a thin light line laps at
   the land.

   WHERE THE SHORE IS the baked ground itself says, as the land creeps over the water in ragged
   edges that no map of cells knows of: the water is what is bluer than it is red or green. A
   blurred look at the same picture (one of its mipmaps) says how far off the land is."
  (:require
   [sim.render.patches       :as patches]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.render.water         :as water])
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

(def ^:private fragment
  "u_texture has the waves of every cell. `at` counts cells, y down; u_pixel is how much of a
   cell one pixel of the screen covers, and nothing is drawn any finer than that."
  (str "#ifdef GL_ES\nprecision highp float;\n#endif\nconst float PERIOD = " water/period ".0;
   varying vec2 v_uv;
   uniform sampler2D u_texture; uniform sampler2D u_ground;
   uniform vec2 u_cells; uniform float u_pixel; uniform float u_blur;
   uniform float u_laps; uniform vec4 u_gusts; uniform vec4 u_swell;

   float hash(vec3 p) { p = fract(p * vec3(0.1031, 0.1030, 0.0973)); p += dot(p, p.yzx + 33.33);
                        return fract((p.x + p.y) * p.z); }
   float noise(vec2 p, float layer) {
     vec2 i = floor(p); vec2 f = p - i; f = f * f * (3.0 - 2.0 * f);
     vec2 a = mod(i, PERIOD); vec2 b = mod(i + 1.0, PERIOD);
     return mix(mix(hash(vec3(a, layer)), hash(vec3(b.x, a.y, layer)), f.x),
                mix(hash(vec3(a.x, b.y, layer)), hash(vec3(b, layer)), f.x), f.y);
   }
   float gust(vec2 at) {
     return 0.5 * (noise(at * vec2(0.22, 0.34) - u_gusts.xy, 1.0) + noise(at * vec2(0.41, 0.53) - u_gusts.zw, 2.0));
   }
   float blue(vec3 c) { return c.b - max(c.r, c.g); }

   // smoother than noise(), about -0.7 to 0.7
   vec2 slope(vec2 corner, float layer) { float a = 6.2831853 * hash(vec3(mod(corner, PERIOD), layer)); return vec2(cos(a), sin(a)); }
   float swell(vec2 p, float layer) {
     vec2 i = floor(p); vec2 f = p - i; vec2 e = vec2(1.0, 0.0);
     vec2 u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);
     return mix(mix(dot(slope(i, layer), f), dot(slope(i + e.xy, layer), f - e.xy), u.x),
                mix(dot(slope(i + e.yx, layer), f - e.yx), dot(slope(i + e.xx, layer), f - e.xx), u.x), u.y);
   }
   // 1 along the lines where a swell is neither high nor low, falling off to both sides
   float ridge(vec2 p, float layer) { return 1.0 - min(1.0, 2.2 * abs(swell(p, layer))); }
   // The web of light. Two sizes of wave, each turned its own way so that they never line up;
   // the small ones show only where the large ones are, which breaks the lines up.
   float web(vec2 at) {
     float large = ridge(mat2(0.97, -0.24, 0.24, 0.97) * at * vec2(0.80, 1.60) - u_swell.xy, 5.0);
     float small = ridge(mat2(0.94, 0.34, -0.34, 0.94) * at * vec2(1.50, 2.70) + 17.8 - u_swell.zw, 6.0) * large;
     return (large + 0.8 * small) / 1.8;
   }
   vec4 over(vec4 below, vec3 c, float a) {                       // both with their alpha multiplied in
     return vec4(c * a + below.rgb * (1.0 - a), a + below.a * (1.0 - a));
   }
   void main() {
     float waves = texture2D(u_texture, v_uv).r;
     if (waves < 0.01) discard;
     vec2 at = v_uv * u_cells;
     vec2 onGround = vec2(v_uv.x, 1.0 - v_uv.y);
     float water = smoothstep(0.03, 0.10, blue(texture2D(u_ground, onGround).rgb));
     if (water < 0.01) discard;
     float off = smoothstep(-0.06, 0.12, blue(texture2D(u_ground, onGround, u_blur).rgb));   // from the land

     vec3 light = vec3(0.76, 0.87, 0.91); vec3 dark = vec3(0.10, 0.24, 0.40);
     vec3 pale = vec3(0.34, 0.60, 0.76);
     float g = gust(at);
     vec4 c = vec4(0.0);
     c = over(c, pale, 0.24 * waves * waves * smoothstep(0.48, 0.76, g));
     c = over(c, dark, 0.18 * smoothstep(0.50, 0.22, g));
     float open_ = waves * smoothstep(0.1, 0.6, off) * (0.22 + 0.78 * smoothstep(0.36, 0.66, g));
     float w = web(at); float afar = smoothstep(0.03, 0.10, u_pixel);     // wider lines there, or they would flicker
     c = over(c, light, open_ * mix(0.44, 0.30, afar) * pow(w, mix(5.5, 3.0, afar)));
     c = over(c, dark, 0.20 * open_ * (1.0 - smoothstep(0.0, 0.35, w)));
     // the line that runs up to the land and is gone
     float lap = fract(u_laps + 2.0 * noise(at * 0.45, 3.0));
     float where = mix(0.62, 0.12, lap);
     float line = 1.0 - smoothstep(0.03, 0.14, abs(off - where));
     float broken = smoothstep(0.30, 0.60, noise(at * vec2(1.7, 1.7) + u_gusts.xy, 4.0));
     c = over(c, light, 0.42 * line * broken * sin(3.14159 * lap) * min(1.0, 0.05 / u_pixel));

     gl_FragColor = vec4(c.rgb / max(c.a, 0.001), c.a * water);
   }"))

(defonce ^:private shader (atom nil))
(defonce ^:private mask (atom nil))      ; {:grid :waves :texture :patches}, no :texture without water

(defn- make-shader ^ShaderProgram []
  (let [s (ShaderProgram. ^String vertex ^String fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "The water shader does not compile: " (.getLog s)) {})))
    s))

(defn- texture ^Texture [{:keys [width height]} ^bytes waves]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)
        buf (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN))]
    (let [all (int-array (alength waves))]
      (dotimes [i (alength all)]
        (aset all i (unchecked-int (bit-or (bit-shift-left (bit-and 255 (aget waves i)) 24) 255))))
      (.put buf all))
    (let [t (Texture. pix)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pix)
      t)))

(defn- mask-of ^Texture [grid]
  (when-not (identical? grid (:grid @mask))
    (let [waves (water/waves grid)]
      (when-not (and @mask (identical? waves (:waves @mask)))
        (some-> ^Texture (:texture @mask) .dispose)
        (swap! mask assoc :waves waves :texture (some->> waves (texture grid))
               :patches (some-> waves (patches/covering (:width grid)))))
      (swap! mask assoc :grid grid)))
  (:texture @mask))

(def ^:const ^:private blurred
  "Which mipmap of the baked ground tells how far off the land is: its pixels are 2^n of the
   32 to a cell."
  4.0)

(defn draw
  "Let the water of `world` move, over the ground that `batch` has just drawn. `zoom` is that of
   the camera, `bounds` the cells in sight, `now-ms` the world's own time."
  [world ^SpriteBatch batch tile-size bounds zoom now-ms]
  (let [{:keys [width height] :as grid} (:grid world)]
    (when-let [waves (mask-of grid)]
      (when-let [^Texture ground (some-> ^TextureRegion (:region (terrain-cache/snapshot)) .getTexture)]
        (let [^ShaderProgram s (or @shader (reset! shader (make-shader)))
              ts    (double tile-size)
              pixel (/ (* (double zoom) (/ (double (.getWidth Gdx/graphics)) (double (.getBackBufferWidth Gdx/graphics)))) ts)
              {:keys [laps gusts swell]} (water/movement now-ms)
              [a b c d] gusts]
          (.setShader batch s)
          (.setUniformf s "u_cells" (float width) (float height))
          (.setUniformf s "u_pixel" (float pixel))
          ;; the card picks a mipmap by the zoom, and this is added to its choice
          (.setUniformf s "u_blur" (float (max 0.0 (- (double blurred)
                                                       (max 0.0 (/ (Math/log (* pixel ts)) (Math/log 2.0)))))))
          (.setUniformf s "u_laps" (float laps))
          (.setUniform4fv s "u_swell" (float-array swell) 0 4)
          (.setUniformf s "u_gusts" (float a) (float b) (float c) (float d))
          (.setUniformi s "u_ground" (int 1))
          (.bind ground (int 1))
          (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
          (.setColor batch Color/WHITE)
          (patches/draw! batch waves (:patches @mask) bounds width height ts)
          (.setShader batch nil))))))

(defn dispose! []
  (some-> ^ShaderProgram @shader .dispose)
  (some-> ^Texture (:texture @mask) .dispose)
  (reset! shader nil)
  (reset! mask nil))
