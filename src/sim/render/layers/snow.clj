(ns sim.render.layers.snow
  "Snow on the ground (sim.snow): over the land and what grows flat on it, under everything else. A
   picture of the map with one pixel a cell, as with worn grass (sim.render.layers.trails).

   Where little lies the ground shows through in patches, and they close as it gets deeper. The
   side away from the light of every drift is a little blue, and so is its edge."
  (:require
   [sim.field          :as field]
   [sim.plug           :as plug]
   [sim.render.endless :as endless]
   [sim.render.patches :as patches])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Texture)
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

(def ^:const ^:private lumps-side "Cells from one side of the picture of lumps to the other." 64)

(defn- make-lumps ^Texture []
  (let [large (endless/noise 1 44) small (endless/noise 2 120) grain (endless/noise 3 340)]
    (endless/picture 512 [(fn [x y] (+ (* 0.58 (double (large x y))) (* 0.34 (double (small x y))) (* 0.08 (double (grain x y)))))
                          (endless/noise 4 83)
                          (endless/noise 5 83)])))

(def ^:private vertex
  "attribute vec4 a_position; attribute vec4 a_color; attribute vec2 a_texCoord0;
   uniform mat4 u_projTrans; varying vec2 v_uv;
   void main() { v_uv = a_texCoord0; gl_Position = u_projTrans * a_position; }")

(def ^:private fragment
  "u_texture has the depth of every cell, u_lumps how high the ground is, whose hollows fill first, and how
   far to look to the side. `at` counts cells, y down."
  (str "#ifdef GL_ES\nprecision highp float;\n#endif\nconst float SIDE = " lumps-side ".0;
   varying vec2 v_uv;
   uniform sampler2D u_texture; uniform sampler2D u_lumps; uniform vec2 u_cells;

   void main() {
     vec2 at = v_uv * u_cells;
     vec3 here = texture2D(u_lumps, at / SIDE).rgb;
     vec2 by = (at + 0.5 * (here.gb - 0.5)) / u_cells;       // so that no edge of a cell is straight
     float deep = texture2D(u_texture, by).r;
     if (deep < 0.004) discard;
     float lump = here.r;
     float over = 1.35 * deep - 0.9 * lump * (1.0 - 0.5 * deep) + 0.06;       // the ground
     float a = smoothstep(0.0, 0.07, over);
     if (a < 0.01) discard;
     vec2 e = vec2(0.22, 0.22);
     float side = texture2D(u_lumps, (at + e) / SIDE).r - lump + 0.8 * (texture2D(u_texture, by + e / u_cells).r - deep);
     vec3 c = mix(vec3(0.90, 0.93, 0.97), vec3(0.72, 0.79, 0.90), clamp(0.25 + 1.6 * side + 0.6 * (1.0 - smoothstep(0.03, 0.16, over)), 0.0, 1.0));
     gl_FragColor = vec4(c, a * mix(0.72, 0.97, smoothstep(0.0, 0.7, deep)));
   }"))

(defonce ^:private shader (atom nil))
(defonce ^:private lumps (atom nil))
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
      (.setUniformi s "u_lumps" (int 1))
      (let [^Texture t (or @lumps (reset! lumps (make-lumps)))] (.bind t (int 1)))
      (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
      (.setColor batch Color/WHITE)
      ;; it lies nearly everywhere, so all of the map is one patch
      (patches/draw! batch cells [[0 0 (dec (long width)) (dec (long height))]] bounds width height tile-size)
      (.setShader batch nil))))

(defn- dispose! []
  (some-> ^ShaderProgram @shader .dispose)
  (some-> ^Texture (:texture @mask) .dispose)
  (some-> ^Texture @lumps .dispose)
  (reset! shader nil)
  (reset! lumps nil)
  (reset! mask nil))

;; Over the trails and the dirt, which it covers.
(plug/add! :layer {:id :snow :order 1020 :at :land :draw draw :dispose! dispose!})
