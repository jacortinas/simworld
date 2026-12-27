(ns sim.render.layers.snow
  "Snow on the ground (sim.snow): over the land and what grows flat on it, under everything else. A
   picture of the map with one pixel a cell, as with worn grass (sim.render.layers.trails).

   Where little lies the ground shows through in patches, and they close as it gets deeper. The
   side away from the light of every drift is a little blue, and so is its edge."
  (:require
   [sim.field          :as field]
   [sim.plug           :as plug]
   [sim.render.patches :as patches])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks from one look at the snow to the next: it changes slowly." 30)

(defn depths
  "How deep the snow lies on every cell, 0 to 255, in tile order; nil where there is no snow."
  ^bytes [{:keys [grid snow]}]
  (when (field/fits? snow grid)
    (let [cells (field/cells snow)
          out   (byte-array (alength cells))]
      (dotimes [i (alength out)]
        (aset out i (unchecked-byte (quot (* 255 (aget cells i)) 1000))))
      out)))

(def ^:private vertex
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0;
   uniform mat4 u_projTrans; varying vec2 v_uv;
   void main() { v_uv = a_texCoord0; gl_Position = u_projTrans * a_position; }")

(def ^:private fragment
  "u_texture has the depth of every cell. `at` counts cells, y down."
  "#ifdef GL_ES
   precision highp float;
   #endif
   varying vec2 v_uv;
   uniform sampler2D u_texture; uniform vec2 u_cells;

   float hash(vec2 p) { vec3 q = fract(vec3(p.xyx) * vec3(0.1031, 0.1030, 0.0973)); q += dot(q, q.yzx + 33.33);
                        return fract((q.x + q.y) * q.z); }
   float noise(vec2 p) {
     vec2 i = floor(p); vec2 f = p - i; f = f * f * (3.0 - 2.0 * f); vec2 e = vec2(1.0, 0.0);
     return mix(mix(hash(i), hash(i + e.xy), f.x), mix(hash(i + e.yx), hash(i + e.xx), f.x), f.y);
   }
   // rolling ground, whose hollows fill first
   float lumps(vec2 at) { return 0.58 * noise(at * 0.7) + 0.34 * noise(at * 1.9 + 7.1) + 0.08 * noise(at * 5.3 + 3.3); }

   void main() {
     vec2 at = v_uv * u_cells;
     // a little to the side, so that no edge of a cell is straight
     vec2 by = (at + 0.5 * (vec2(noise(at * 1.3), noise(at * 1.3 + 31.7)) - 0.5)) / u_cells;
     float deep = texture2D(u_texture, by).r;
     if (deep < 0.004) discard;
     float lump = lumps(at);
     float over = 1.35 * deep - 0.9 * lump * (1.0 - 0.5 * deep) + 0.06;       // the ground
     float a = smoothstep(0.0, 0.07, over);
     if (a < 0.01) discard;
     vec2 e = vec2(0.22, 0.22);
     float side = lumps(at + e) - lump + 0.8 * (texture2D(u_texture, by + e / u_cells).r - deep);
     vec3 c = mix(vec3(0.90, 0.93, 0.97), vec3(0.72, 0.79, 0.90), clamp(0.25 + 1.6 * side + 0.6 * (1.0 - smoothstep(0.03, 0.16, over)), 0.0, 1.0));
     gl_FragColor = vec4(c, a * mix(0.72, 0.97, smoothstep(0.0, 0.7, deep)));
   }")

(defonce ^:private shader (atom nil))
(defonce ^:private mask (atom nil))      ; {:grid :look :texture}, no :texture without snow

(defn- make-shader ^ShaderProgram []
  (let [s (ShaderProgram. ^String vertex ^String fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "The shader of the snow does not compile: " (.getLog s)) {})))
    s))

(defn- mask-of ^Texture [{:keys [grid clock snow] :as world}]
  (let [look [(some? snow) (quot (long (or clock 0)) (long every))]]
    (when-not (and (identical? grid (:grid @mask)) (= look (:look @mask)))
      (some-> ^Texture (:texture @mask) .dispose)
      (reset! mask {:grid grid :look look :texture (some->> (depths world) (patches/picture grid))}))
    (:texture @mask)))

(defn- draw [{:keys [world ^SpriteBatch batch tile-size bounds]}]
  (when-let [cells (mask-of world)]
    (let [^ShaderProgram s (or @shader (reset! shader (make-shader)))
          {:keys [width height]} (:grid world)]
      (.setShader batch s)
      (.setUniformf s "u_cells" (float width) (float height))
      (.setColor batch Color/WHITE)
      ;; it lies nearly everywhere, so all of the map is one patch
      (patches/draw! batch cells [[0 0 (dec (long width)) (dec (long height))]] bounds width height tile-size)
      (.setShader batch nil))))

(defn- dispose! []
  (some-> ^ShaderProgram @shader .dispose)
  (some-> ^Texture (:texture @mask) .dispose)
  (reset! shader nil)
  (reset! mask nil))

;; Over the trails and the dirt, which it covers.
(plug/add! :layer {:id :snow :order 1020 :at :land :draw draw :dispose! dispose!})
