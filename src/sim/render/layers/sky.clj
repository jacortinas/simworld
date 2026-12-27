(ns sim.render.layers.sky
  "Rain, snow, fog and lightning over the map: the graphics side of sim.render.sky.

   All of it is in the air: above everybody, dimmed by the night and lit by the fires as they are,
   and nothing falls where there is a roof. The light has a map of both already, so a shader that
   goes over the whole screen asks that (sim.render.layers.lighting).

   WHAT FALLS is one shader with other numbers for each thing. The air is cut into columns that
   lie along the way it falls, and a column into rows, and in each there is a drop or none. There
   are three such layers, the nearer ones larger and faster. Far away the drops are drawn larger than they are,
   or there would be nothing but a flicker."
  (:require
   [sim.plug                   :as plug]
   [sim.render.layers.lighting :as lighting]
   [sim.render.sky             :as sky])
  (:import
   (com.badlogic.gdx.graphics.glutils ShaderProgram)))

(set! *warn-on-reflection* true)

(def ^:private shared
  (str "const float PERIOD = " sky/period ".0;
        uniform vec2 u_cells;
        float hash(vec2 p) { vec3 q = fract(vec3(p.xyx) * vec3(0.1031, 0.1030, 0.0973)); q += dot(q, q.yzx + 33.33);
                             return fract((q.x + q.y) * q.z); }
        bool outside(vec2 at) { return at.x < 0.0 || at.y < 0.0 || at.x >= u_cells.x || at.y >= u_cells.y; }\n"))

(def ^:private noise
  "float at_(vec2 i) { return hash(mod(i, PERIOD)); }
   float noise(vec2 p) {
     vec2 i = floor(p); vec2 f = p - i; f = f * f * (3.0 - 2.0 * f); vec2 e = vec2(1.0, 0.0);
     return mix(mix(at_(i), at_(i + e.xy), f.x), mix(at_(i + e.yx), at_(i + e.xx), f.x), f.y);
   }\n")

(def ^:private falling-fragment
  "u_unit is how many cells what is one cell large is drawn as."
  (str shared
       "uniform vec4 u_look;             // color, strength
        uniform vec2 u_large; uniform vec2 u_apart; uniform vec2 u_along;
        uniform float u_unit; uniform float u_gone; uniform float u_amount; uniform float u_sway; uniform float u_splash;
        float drops(vec2 at, float layer) {
          float unit = u_unit * (1.0 + 0.5 * layer);
          vec2 p = at / unit;
          float pixel = abs(u_cellScale.x) / unit;
          float down = dot(p, u_along);
          float across = dot(p, vec2(u_along.y, -u_along.x)) + 9.7 * layer;
          across += u_sway * (sin(1.9 * down + 2.1 * layer) + 0.6 * sin(4.3 * down + 0.8 * across));
          float column = floor(across / u_apart.x);
          float row = down / u_apart.y + PERIOD * hash(vec2(column, 3.0 + layer)) - u_gone;
          float n = mod(floor(row), PERIOD);
          if (hash(vec2(column + 31.0 * layer, n)) > u_amount) return 0.0;
          float x = across - (column + mix(0.2, 0.8, hash(vec2(n, column + 0.5)))) * u_apart.x;
          float y = (fract(row) - 0.5) * u_apart.y;
          vec2 large = max(u_large, vec2(0.75 * pixel));
          float thin = u_large.x / large.x;                    // what is less than a pixel wide is paler
          float off = length(vec2(x, y) / large);
          return (1.0 - smoothstep(0.35, 1.0, off)) * mix(thin, 1.0, 0.6);
        }
        // rings where it comes down, seen from a little to the side
        float splashes(vec2 at) {
          vec2 p = at / (0.55 * u_unit);
          vec2 place = floor(p);
          float beat = 0.25 * u_gone + 64.0 * hash(place);
          float n = mod(floor(beat), 64.0), t = fract(beat);
          if (hash(place + 1.7 * n + 5.0) > 0.55 * u_amount) return 0.0;
          vec2 middle = mix(vec2(0.35), vec2(0.65), vec2(hash(place + 7.1 * n), hash(place + 3.7 * n + 19.0)));
          float off = length((fract(p) - middle) * vec2(1.0, 1.8));
          float pixel = abs(u_cellScale.x) / (0.55 * u_unit);
          return (1.0 - smoothstep(0.0, 0.035 + pixel, abs(off - 0.30 * t))) * (1.0 - t) * (1.0 - t);
        }
        void main() {
          vec2 at = cellAt();
          if (outside(at)) discard;
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float open_ = (1.0 - smoothstep(0.35, 0.75, g_roof)) * (1.0 - g_gloom);
          if (open_ < 0.01) discard;
          float a = max(drops(at, 0.0), max(drops(at, 1.0), drops(at, 2.0)));
          if (u_splash > 0.0) a = max(a, u_splash * splashes(at));
          if (a < 0.01) discard;
          vec3 light = texture2D(u_light, gl_FragCoord.xy / u_size).rgb;
          gl_FragColor = vec4(u_look.rgb * (keep + 0.5 * light) + add, u_look.a * a * open_);
        }"))

(def ^:private haze-fragment
  (str shared noise
       "uniform float u_thick; uniform vec4 u_drift;
        void main() {
          vec2 at = cellAt();
          if (outside(at)) discard;
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float open_ = (1.0 - 0.9 * smoothstep(0.1, 0.9, g_roof)) * (1.0 - g_gloom);
          float banks = 0.6 * noise(at * 0.09 - u_drift.xy) + 0.4 * noise(at * vec2(0.17, 0.26) - u_drift.zw);
          vec3 light = texture2D(u_light, gl_FragCoord.xy / u_size).rgb;
          gl_FragColor = vec4(vec3(0.76, 0.80, 0.84) * (keep + 0.25 * light) + add,
                              u_thick * open_ * (0.22 + 0.50 * smoothstep(0.25, 0.75, banks)));
        }"))

(def ^:private bolt-fragment
  "u_lines are those of sky/bolt: the first half of them the bolt, the others its branches."
  (str shared noise
       "const int MOST = " sky/most-lines ";
        uniform vec4 u_lines[MOST]; uniform int u_many; uniform float u_bright;
        void main() {
          vec2 at = cellAt();
          if (outside(at)) discard;
          float pixel = abs(u_cellScale.x);
          // no stretch of it is straight
          vec2 aside = vec2(noise(at * 1.7), noise(at * 1.7 + 31.7)) + 0.4 * vec2(noise(at * 5.1), noise(at * 5.1 + 17.3)) - 0.7;
          vec2 ground = u_lines[MOST / 2 - 1].zw;
          vec2 from_ground = at - ground;
          at += 0.55 * aside * smoothstep(0.0, 1.5, length(from_ground));
          float glow = 0.0; float core = 0.0;
          for (int i = 0; i < MOST; i++) {
            if (i >= u_many) break;
            vec2 way = u_lines[i].zw - u_lines[i].xy, from = at - u_lines[i].xy;
            float off = length(from - way * clamp(dot(from, way) / dot(way, way), 0.0, 1.0));
            float wide = i < MOST / 2 ? 0.035 : 0.012;
            core = max(core, (i < MOST / 2 ? 1.0 : 0.7) * (1.0 - smoothstep(wide, wide + max(0.035, pixel), off)));
            glow = max(glow, (i < MOST / 2 ? 0.75 : 0.3) * exp(-1.3 * off));
          }
          // and where it hits, seen from a little to the side
          glow = max(glow, exp(-0.8 * length(from_ground * vec2(1.0, 1.7))));
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float a = u_bright * max(core, 0.75 * glow) * (1.0 - g_gloom);
          if (a < 0.01) discard;
          gl_FragColor = vec4(mix(vec3(0.62, 0.72, 1.0), vec3(1.0), core) * keep + add, a);
        }"))

(defonce ^:private shaders (atom nil))      ; {:falling :haze :bolt}, made when it is first wanted

(defn- shader ^ShaderProgram [id fragment]
  (or (id @shaders)
      (id (swap! shaders assoc id (lighting/shader-in-the-air fragment)))))

(defn- unit
  "How many cells what is one cell large is drawn as, where a cell has `pixels` on the screen."
  ^double [^double pixels]
  (max 1.0 (Math/pow (/ 64.0 pixels) 0.75)))

(defn- tell-cells! [^ShaderProgram s {{:keys [width height]} :grid}]
  (.setUniformf s "u_cells" (float width) (float height)))

(defn- draw-falling! [{:keys [batch world now-ms]}]
  (doseq [{:keys [amount gone sway splash strength] [r g b] :rgb [wide long] :size [across down] :apart [dx dy] :along}
          (sky/coming-down world now-ms)]
    (lighting/fill-the-air! batch (shader :falling falling-fragment)
                            (fn [^ShaderProgram s]
                              (tell-cells! s world)
                              (.setUniformf s "u_unit" (float (unit (lighting/pixels-a-cell))))
                              (.setUniformf s "u_look" (float r) (float g) (float b) (float strength))
                              (.setUniformf s "u_large" (float wide) (float long))
                              (.setUniformf s "u_apart" (float across) (float down))
                              (.setUniformf s "u_along" (float dx) (float dy))
                              (.setUniformf s "u_gone" (float gone))
                              (.setUniformf s "u_amount" (float amount))
                              (.setUniformf s "u_sway" (float (or sway 0.0)))
                              (.setUniformf s "u_splash" (float (or splash 0.0)))))))

(defn- draw-haze! [{:keys [batch world now-ms]}]
  (let [[thick drift] (sky/haze world now-ms)]
    (when (pos? (double thick))
      (lighting/fill-the-air! batch (shader :haze haze-fragment)
                              (fn [^ShaderProgram s]
                                (tell-cells! s world)
                                (.setUniformf s "u_thick" (float thick))
                                (.setUniform4fv s "u_drift" (float-array drift) 0 4))))))

(defn- draw-lightning! [{:keys [batch world]}]
  (doseq [{:keys [at tick bright]} (sky/strikes world)
          :let [lines (sky/bolt at tick)]]
    (lighting/fill-the-air! batch (shader :bolt bolt-fragment)
                            (fn [^ShaderProgram s]
                              (tell-cells! s world)
                              (.setUniformi s "u_many" (int (count lines)))
                              (.setUniformf s "u_bright" (float bright))
                              (.setUniform4fv s "u_lines" (float-array (apply concat lines)) 0 (* 4 (count lines)))))))

(defn- draw [frame]
  (draw-lightning! frame)
  (draw-haze! frame)
  (draw-falling! frame))

(defn- dispose! []
  (doseq [^ShaderProgram s (vals @shaders)] (.dispose s))
  (reset! shaders nil))

;; Over all else that is in the air.
(plug/add! :layer {:id :sky :order 2000 :at :air :draw draw :dispose! dispose!})
