(ns sim.render.layers.sky
  "Rain, snow, fog and lightning over the map: the graphics side of sim.render.sky.

   All of it is in the air: above everybody, dimmed by the night and lit by the fires as they are,
   and nothing falls where there is a roof. The light has a map of both already, so every pixel
   asks that (sim.render.layers.lighting).

   WHAT FALLS is one shader with other numbers for each thing, and one mesh for all of them that never
   changes: many thousand triangles, each with a few numbers drawn by lot. Where a drop is follows from
   those and the time, so nothing is worked out here for any of them, and the graphics card only
   looks at the pixels that a drop is on. Asking every pixel of the screen whether there is a
   drop cost ten times as much."
  (:require
   [sim.defs                   :as defs]
   [sim.plug                   :as plug]
   [sim.render.endless         :as endless]
   [sim.render.layers.lighting :as lighting]
   [sim.render.sky             :as sky]
   [sim.rng                    :as rng])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics GL20 Mesh Texture VertexAttribute VertexAttributes$Usage)
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Shaders
;; ---------------------------------------------------------------------------

(def ^:private in-the-box
  "A corner is one of a triangle round the circle of radius 1. u_box is one box of air, and a drop is in the one
   round u_corner, the upper left one of the screen; which one that is makes no difference to where it is."
  "attribute vec2 a_corner; attribute vec4 a_lot;
   uniform vec2 u_box; uniform vec2 u_corner; uniform float u_unit;
   varying vec2 v_at;
   vec2 inBox(vec2 p) { return u_corner + mod(p - u_corner, u_box); }\n")

(def ^:private only-inside
  "uniform vec2 u_cells;
   // whether anything comes down here, 0 to 1
   float openSky() {
     vec2 at = cellAt();
     if (at.x < 0.0 || at.y < 0.0 || at.x >= u_cells.x || at.y >= u_cells.y) return 0.0;
     return (1.0 - smoothstep(0.35, 0.75, g_roof)) * (1.0 - g_gloom);
   }
   vec3 litUp(vec3 c, vec3 keep, vec3 add, float much) { return c * (keep + much * texture2D(u_light, gl_FragCoord.xy / u_size).rgb) + add; }\n")

(def ^:private drop-vertex
  "What is less than a pixel wide is drawn as one, and paler. How far it is blown aside is counted from the top of
   its box and not of the map, or it would all slide when the wind turns."
  (str in-the-box
       "uniform vec3 u_gone; uniform vec3 u_layers; uniform vec2 u_large; uniform float u_slope; uniform float u_sway;
        varying float v_pale;
        void main() {
          float layer = a_lot.z < 0.6 ? u_layers.x : a_lot.z < 0.87 ? u_layers.y : u_layers.z;
          float gone = a_lot.z < 0.6 ? u_gone.x : a_lot.z < 0.87 ? u_gone.y : u_gone.z;
          float y = inBox(vec2(0.0, a_lot.y * u_box.y + gone)).y;
          float sway = u_sway * u_unit * sin(6.28318 * a_lot.w + (1.3 + a_lot.w) * y / u_unit);
          float x = inBox(vec2(a_lot.x * u_box.x + u_slope * mod(y, u_box.y) + sway, 0.0)).x;
          vec2 along = normalize(vec2(u_slope, 1.0));
          float pixel = abs(u_cellScale.x);
          vec2 large = u_large * u_unit * layer;
          v_pale = mix(min(1.0, large.x / (0.75 * pixel)), 1.0, 0.6);
          large = max(large, vec2(0.75 * pixel));
          v_at = a_corner;
          gl_Position = onScreen(vec2(x, y) + a_corner.x * large.x * vec2(along.y, -along.x) + a_corner.y * large.y * along);
        }"))

(def ^:private drop-fragment
  (str only-inside
       "varying vec2 v_at; varying float v_pale;
        uniform vec4 u_look;             // color, strength
        void main() {
          float off = length(v_at);
          if (off >= 1.0) discard;
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float a = u_look.a * v_pale * (1.0 - smoothstep(0.35, 1.0, off)) * openSky();
          gl_FragColor = vec4(litUp(u_look.rgb, keep, add, 0.5), a);
        }"))

(def ^:private splash-vertex
  "Where something comes down: a ring that grows and is gone, and then another one elsewhere."
  (str in-the-box
       "uniform float u_beat;
        varying float v_age;
        void main() {
          float beat = u_beat + 64.0 * a_lot.z;
          v_age = fract(beat);
          v_at = a_corner;
          vec2 at = inBox((a_lot.xy + fract(floor(mod(beat, 64.0)) * vec2(0.6180, 0.7549))) * u_box);
          gl_Position = onScreen(at + a_corner * u_unit * vec2(0.17, 0.095) * (0.15 + v_age));
        }"))

(def ^:private splash-fragment
  (str only-inside
       "varying vec2 v_at; varying float v_age;
        uniform vec4 u_look;
        void main() {
          float off = length(v_at);
          if (off >= 1.0) discard;
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float a = u_look.a * smoothstep(0.55, 0.8, off) * (1.0 - smoothstep(0.8, 1.0, off)) * (1.0 - v_age) * openSky();
          gl_FragColor = vec4(litUp(u_look.rgb, keep, add, 0.5), a);
        }"))

(def ^:private haze-fragment
  "u_banks is a small picture of clouds that goes on for ever."
  (str only-inside
       "uniform sampler2D u_banks; uniform float u_thick; uniform vec4 u_drift;
        void main() {
          vec2 at = cellAt();
          if (at.x < 0.0 || at.y < 0.0 || at.x >= u_cells.x || at.y >= u_cells.y) discard;
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float open_ = (1.0 - 0.9 * smoothstep(0.1, 0.9, g_roof)) * (1.0 - g_gloom);
          float banks = 0.6 * texture2D(u_banks, (at * 0.09 - u_drift.xy) / PERIOD).r
                      + 0.4 * texture2D(u_banks, (at * vec2(0.17, 0.26) - u_drift.zw) / PERIOD).r;
          gl_FragColor = vec4(litUp(vec3(0.76, 0.80, 0.84), keep, add, 0.25),
                              u_thick * open_ * (0.22 + 0.50 * smoothstep(0.25, 0.75, banks)));
        }"))

(def ^:private bolt-fragment
  "u_lines are those of sky/bolt: the first half of them the bolt, the others its branches."
  (str "const int MOST = " sky/most-lines ";
        uniform sampler2D u_banks; uniform vec4 u_lines[MOST]; uniform int u_many; uniform float u_bright;
        vec2 aside(vec2 p) { return vec2(texture2D(u_banks, p / PERIOD).r, texture2D(u_banks, (p + 31.7) / PERIOD).r); }
        void main() {
          vec2 at = cellAt();
          float pixel = abs(u_cellScale.x);
          vec2 ground = at - u_lines[MOST / 2 - 1].zw;
          // no stretch of it is straight
          at += 0.55 * (aside(at * 1.7) + 0.4 * aside(at * 5.1) - 0.7) * smoothstep(0.0, 1.5, length(ground));
          float bolt = 99.0; float twig = 99.0;                // how far off either is
          for (int i = 0; i < MOST; i++) {
            if (i >= u_many) break;
            vec2 way = u_lines[i].zw - u_lines[i].xy, from = at - u_lines[i].xy;
            float off = length(from - way * clamp(dot(from, way) / dot(way, way), 0.0, 1.0));
            if (i < MOST / 2) bolt = min(bolt, off); else twig = min(twig, off);
          }
          float soft = max(0.035, pixel);
          float core = max(1.0 - smoothstep(0.035, 0.035 + soft, bolt), 0.7 - 0.7 * smoothstep(0.012, 0.012 + soft, twig));
          float glow = max(0.75 * exp(-1.3 * bolt), 0.3 * exp(-1.3 * twig));
          // and where it hits, seen from a little to the side
          glow = max(glow, exp(-0.8 * length(ground * vec2(1.0, 1.7))));
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float a = u_bright * max(core, 0.75 * glow - 0.01) * (1.0 - g_gloom);
          if (a < 0.01) discard;
          gl_FragColor = vec4(mix(vec3(0.62, 0.72, 1.0), vec3(1.0), core) * keep + add, a);
        }"))

;; ---------------------------------------------------------------------------
;; What is kept on the graphics card: made when it is first wanted
;; ---------------------------------------------------------------------------

(def ^:const ^:private most-drops 48000)

(defn- make-drops
  "The triangles. Whoever draws the first n of them has n drops, spread evenly."
  ^Mesh []
  (let [side    (Math/sqrt 3.0)
        corners [[(- side) -1.0] [side -1.0] [0.0 2.0]]
        numbers (float-array (* most-drops 3 6))]
    (loop [i 0 s (rng/derive-seed 0xD209)]
      (when (< i most-drops)
        (let [[a s] (rng/next-double s) [b s] (rng/next-double s) [c s] (rng/next-double s) [d s] (rng/next-double s)]
          (dotimes [k 3]
            (let [at (* 6 (+ k (* 3 i)))]
              (doseq [[j x] (map-indexed vector (into (nth corners k) [a b c d]))]
                (aset numbers (+ at (long j)) (float x)))))
          (recur (inc i) (long s)))))
    (doto (Mesh. true (int (* 3 most-drops)) 0
                 ^"[Lcom.badlogic.gdx.graphics.VertexAttribute;"
                 (into-array VertexAttribute [(VertexAttribute. VertexAttributes$Usage/Generic 2 "a_corner")
                                              (VertexAttribute. VertexAttributes$Usage/Generic 4 "a_lot")]))
      (.setVertices numbers))))

(defonce ^:private tools (atom nil))

(defn- tools! []
  (or @tools
      (let [period (str "const float PERIOD = " sky/period ".0;\n")]
        (reset! tools {:drops  (make-drops)
                       :banks  (endless/picture (* 4 (long sky/period)) [(endless/noise 0xF06 sky/period)])
                       :drop   (lighting/shader-in-the-air drop-vertex drop-fragment)
                       :splash (lighting/shader-in-the-air splash-vertex splash-fragment)
                       :haze   (lighting/shader-in-the-air nil (str period haze-fragment))
                       :bolt   (lighting/shader-in-the-air nil (str period bolt-fragment))}))))

(defn- tell!
  "Give `s` its numbers, {name number or numbers}."
  [^ShaderProgram s numbers]
  (doseq [[^String name x] numbers]
    (let [[a b c d :as all] (if (number? x) [x] x)]
      (case (count all)
        1 (.setUniformf s name (float a))
        2 (.setUniformf s name (float a) (float b))
        3 (.setUniformf s name (float a) (float b) (float c))
        4 (.setUniformf s name (float a) (float b) (float c) (float d))))))

(defn- tell-banks! [^ShaderProgram s]
  (.setUniformi s "u_banks" (int 3))
  (.bind ^Texture (:banks (tools!)) (int 3))
  (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0))

;; ---------------------------------------------------------------------------

(defn- cells [{{:keys [width height]} :grid}] [width height])

(defn- draw-drops!
  "Draw `n` of the triangles with shader `id`, after telling it `numbers`."
  [batch id n numbers]
  (let [n (min most-drops (long n))]
    (when (pos? n)
      (lighting/in-the-air! batch (id (tools!))
                            (fn [s]
                              (tell! s numbers)
                              (.render ^Mesh (:drops (tools!)) ^ShaderProgram s GL20/GL_TRIANGLES (int 0) (int (* 3 n))))))))

(defn- draw-falling! [{:keys [batch world now-ms]}]
  (let [{:keys [from] :as view} (lighting/view)]
    (doseq [{:keys [unit box drops slope gone sway splash strength rgb size]} (sky/coming-down world view now-ms)
            :let [margin (* 2.0 (double unit))
                  room   {"u_cells" (cells world) "u_box" box "u_unit" unit "u_corner" (mapv #(- (double %) margin) from)}]]
      (when (pos? (double splash))
        (draw-drops! batch :splash (quot (long drops) 6)
                     (assoc room "u_look" (conj rgb (* (double splash) (double strength))) "u_beat" (mod (/ (double now-ms) 400.0) 64.0))))
      (draw-drops! batch :drop drops
                   (assoc room "u_look" (conj rgb strength) "u_large" size "u_layers" sky/layers "u_gone" gone
                          "u_slope" slope "u_sway" sway)))))

(defn- draw-haze! [{:keys [batch world now-ms]}]
  (let [[thick drift] (sky/haze world now-ms)]
    (when (pos? (double thick))
      (lighting/in-the-air! batch (:haze (tools!))
                            (fn [s]
                              (tell! s {"u_cells" (cells world) "u_thick" thick "u_drift" drift})
                              (tell-banks! s)
                              (lighting/whole-screen! s))))))

(defn- draw-lightning! [{:keys [batch world]}]
  (doseq [{:keys [at tick bright]} (sky/strikes world)
          :let [lines (sky/bolt at tick)]]
    (lighting/in-the-air! batch (:bolt (tools!))
                          (fn [^ShaderProgram s]
                            (tell! s {"u_bright" bright})
                            (tell-banks! s)
                            (.setUniformi s "u_many" (int (count lines)))
                            (.setUniform4fv s "u_lines" (float-array (apply concat lines)) 0 (* 4 (count lines)))
                            (lighting/part-of-the-screen! s (sky/lit-up lines))))))

(defn- draw [frame]
  (draw-lightning! frame)
  (draw-haze! frame)
  (draw-falling! frame))

(defn- dispose! []
  (doseq [^com.badlogic.gdx.utils.Disposable tool (vals @tools)] (.dispose tool))
  (reset! tools nil))

;; Over all else that is in the air.
(plug/add! :layer {:id :sky :order 2000 :at :air :draw draw :dispose! dispose!
                   :rehearse (fn [{:keys [clock] :as world}]
                               (for [kind (keys (defs/all :weather))]
                                 (assoc world :lightning [{:at [0 0] :tick (or clock 0)}]
                                        :weather {:kind kind :last kind :since 0 :lasts 1})))})
