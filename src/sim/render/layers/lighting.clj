(ns sim.render.layers.lighting
  "Night, shade, the dark in the mountains, and the light that takes them away: the graphics
   side of sim.render.lighting (what) and sim.render.sight (how far light gets).

   IN A FRAME. `ensure!`, before the world batch begins, adds up all the light there is on the
   screen in a buffer of its own. The shader runs once for each pixel, and asks of the lights that
   reach that part of the screen (sim.render.light-tiles), the strong ones first, how much of the
   fire it can see, until it has all the light that the buffer holds. From `below!` on, all that lies flat is painted
   in a picture beside the screen, and `over-ground!` puts that on the screen, dimmed and lit:
   one look at each pixel, where mixing with the screen itself would take two. From `on-bodies!` to `plain!` whatever the batch draws is dimmed and lit as
   it is drawn. What comes after `plain!` is for the player and looks the same by night.

   There are TWO buffers, as a body does not lie in its own shadow: the ground gets the light
   that the bodies stop, and the bodies the light without that. One run fills both, and where
   nothing is in the way of a light it is over after a single look (sight/nearest).

   HOW A PIXEL IS MADE: `a` is how dim it is there and `t` the color of that dimness, the light
   is `s`. Then what was painted is multiplied by 1 - a(1 - s), and t(1 - s) is added, so where
   there is no light it is a plain tint, and at full light there is none. A little of the light
   itself comes on top, the haze round a fire. Inside a mountain sim.render.dark paints instead, as far
   as it is known there, and what is left is black.

   EYES go through the shader like lights. They give none: what somebody makes out in the dark comes
   into the fourth number of a pixel of light, the best of them all.

   SOFT SHADOWS. The fire is a disc and not a point. A shader looks for what stands in the way
   near its line, works out from how far off that is how wide the half-shadow has to be, and
   asks nine times across it. So a shadow is sharp at the feet and soft further off, and never
   comes loose from who throws it.

   BESIDE A WALL the ground is darker (sim.render.contact), by day and night, and a light
   takes only some of that away: how much of a blurred wall lies on a pixel can be told from
   the four cells nearest to it, so the shader asks for those and there is nothing to bake.

   OUTSIDE OF THE MAP it is as black as what nobody has seen. For the ground beside it that is a wall like
   any other."
  (:require
   [sim.render.contact    :as contact]
   [sim.render.dark       :as dark]
   [sim.render.light-tiles :as light-tiles]
   [sim.render.lighting   :as lighting]
   [sim.render.quads      :as quads]
   [sim.render.rock       :as rock]
   [sim.render.roof-shade :as roof-shade]
   [sim.render.sight      :as sight]
   [sim.render.sky        :as sky])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 GL30 Mesh OrthographicCamera Pixmap Pixmap$Format Texture Texture$TextureFilter
                              VertexAttribute VertexAttributes$Usage)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils FrameBuffer ShaderProgram)
   (com.badlogic.gdx.utils BufferUtils)
   (java.nio ByteBuffer)
   (java.util.function IntConsumer)
   (java.util.stream IntStream)
   (org.lwjgl.opengl GL20C)))

(set! *warn-on-reflection* true)

(def ^:const ^:private most-lights "Lights and eyes together: each has a row of its own." 128)
(def ^:const ^:private most-eyes 32)

;; ---------------------------------------------------------------------------
;; Shaders
;; ---------------------------------------------------------------------------

(def ^:private precision "#ifdef GL_ES\nprecision highp float;\n#endif\n")

(def ^:private light-fragment
  "u_at has of each light where it is, how far it reaches, and where in u_rows it has its row; u_rgb its
   color, and in the fourth place how well it sees, if it is an eye. The bytes of a row, and of the one half a texture further on that says how far off
   the nearest thing in the way is, are explained in sim.render.sight.
   It writes both buffers at once: what comes to the ground, and to the bodies."
  (str precision
       "const int MOST = " most-lights ";
        uniform sampler2D u_rows; uniform sampler2D u_heads; uniform sampler2D u_list;
        uniform vec4 u_at[MOST]; uniform vec4 u_rgb[MOST];
        uniform vec2 u_cellScale; uniform vec2 u_cellFrom; uniform vec2 u_tiles; uniform float u_side; uniform float u_listRows;
        float g_row; float g_radius;      // of the light that is looked at
        const float LIST = " light-tiles/list-side ".0; const float TURN = 6.28318531; const float FIRE = 0.17;

        // wall, thickness, side, body
        vec4 ask(float angle) {
          vec4 b = floor(texture2D(u_rows, vec2(fract(angle / TURN), g_row)) * 255.0 + 0.5);
          float half_ = floor(b.b * 0.5);
          float body = b.a < 254.5 ? b.a / 254.0 * g_radius : 1000.0;
          return vec4(b.r + b.g / 256.0, half_ / 16.0, b.b - 2.0 * half_, body);
        }
        // how much of one ray gets as far as d: past a body, and into a wall, it gets a little way
        float pastBody(vec4 r, float d) {
          float behind = d - r.w;
          return behind > 0.0 ? mix(0.10, 0.88, smoothstep(0.0, 3.6, behind)) : 1.0;
        }
        float intoWall(vec4 r, float d, vec2 dir) {
          float in_ = d - r.x;
          if (in_ <= 0.0) return 1.0;
          float deep = in_ * abs(r.z > 0.5 ? dir.x : dir.y);
          return in_ > r.y ? 0.0 : (deep < 1.0 ? 1.0 - 0.45 * deep : max(0.0, 0.55 - 1.8 * (deep - 1.0)));
        }
        float halfShadow(float o, float d, float off) {
          if (o >= d) return 0.0;
          float wide = min(0.30, FIRE * (d - o) / (max(o, 0.3) * d));
          return abs(off) <= wide + 0.025 ? wide : 0.0;
        }
        // atan(from.y, from.x), wrong by a twentieth of a ray at most, and twice as fast
        float turnOf(vec2 from) {
          vec2 a = abs(from);
          float t = min(a.x, a.y) / max(a.x, a.y), t2 = t * t;
          float turn = ((-0.0464964749 * t2 + 0.15931422) * t2 - 0.327622764) * t2 * t + t;
          if (a.y > a.x) turn = 1.57079637 - turn;
          if (from.x < 0.0) turn = 3.14159274 - turn;
          return from.y < 0.0 ? -turn : turn;
        }
        // how much of the light gets to a point `from` it, d away: on the ground, on bodies
        vec2 seen(vec2 from, float d) {
          float angle = turnOf(from);
          vec4 b = floor(texture2D(u_rows, vec2(fract(angle / TURN), g_row + 0.5)) * 255.0 + 0.5);
          vec2 nearest = vec2(b.r + b.g / 256.0, b.b + b.a / 256.0);
          if (nearest.x >= d) return vec2(1.0);
          vec2 dir = from / d;
          vec2 spread = vec2(0.0);
          vec4 straight = ask(angle);
          // no half-shadow is wider than that of the nearest thing: nobody need look further to the side
          float widest = min(0.30, FIRE * (d - nearest.x) / (max(nearest.x, 0.3) * d)) + 0.025;
          for (int i = -3; i <= 3; i++) {
            float off = float(i) * 0.05;
            if (abs(off) > widest) continue;
            vec4 r = i == 0 ? straight : ask(angle + off);
            spread = max(spread, vec2(halfShadow(min(r.x, r.w), d, off), halfShadow(r.x, d, off)));
          }
          vec4 r = straight;
          float wall = intoWall(r, d, dir);
          vec2 lit = vec2(wall * pastBody(r, d), wall);
          if (spread.x >= 0.002) {
            vec2 sum = vec2(0.0);
            for (int i = -4; i <= 4; i++) {
              r = i == 0 ? straight : ask(angle + spread.x * float(i) * 0.25);
              float in_ = intoWall(r, d, dir);
              sum += vec2(in_ * pastBody(r, d), in_);
            }
            lit = vec2(sum.x / 9.0, spread.y == spread.x ? sum.y / 9.0 : wall);
          }
          if (nearest.y >= d) lit.y = 1.0;
          else if (spread.y >= 0.002 && spread.y != spread.x) {
            float sum = 0.0;
            for (int i = -4; i <= 4; i++) sum += intoWall(ask(angle + spread.y * float(i) * 0.25), d, dir);
            lit.y = sum / 9.0;
          }
          return lit;
        }
        void main() {
          vec2 at = gl_FragCoord.xy * u_cellScale + u_cellFrom;
          vec4 head = floor(texture2D(u_heads, (floor(gl_FragCoord.xy / u_side) + 0.5) / u_tiles) * 255.0 + 0.5);
          float begin = head.r + 256.0 * head.g;
          int many = int(head.b);
          vec3 ground = vec3(0.0); vec3 bodies = vec3(0.0); float sight = 0.0;
          vec4 four = vec4(0.0);
          int in4 = 4;
          for (int i = 0; i < MOST; i++) {
            if (i >= many) break;
            if (in4 == 4) {
              four = floor(texture2D(u_list, (vec2(mod(begin, LIST), floor(begin / LIST)) + 0.5) / vec2(LIST, u_listRows)) * 255.0 + 0.5);
              begin += 1.0; in4 = 0;
            }
            int n = int(in4 == 0 ? four.r : in4 == 1 ? four.g : in4 == 2 ? four.b : four.a);
            in4++;
            vec4 light = u_at[n];
            vec2 from = at - light.xy;
            float d = length(from);
            float t = 1.0 - d / light.z;
            if (t <= 0.0) continue;
            float eye = u_rgb[n].a;
            if (eye > 0.0) {                          // walls end what it sees, bodies do not
              if (d > 0.05) { g_row = light.w; g_radius = light.z; eye *= smoothstep(0.0, 0.35, t) * seen(from, d).y; }
              sight = max(sight, eye);
              continue;
            }
            float s = t * t * (3.0 - 2.0 * t);
            vec3 rgb = u_rgb[n].rgb * pow(s, 1.35);
            // less than half of the smallest step of the buffer: spare the shadows
            if (max(rgb.r, max(rgb.g, rgb.b)) < 0.00195) continue;
            vec2 lit = vec2(1.0);
            if (d > 0.05) { g_row = light.w; g_radius = light.z; lit = seen(from, d); }
            ground += rgb * lit.x; bodies += rgb * lit.y;
            // more than all is no more: the buffer ends at 1, and nobody needs their eyes there
            vec3 less = min(ground, bodies);
            if (min(less.r, min(less.g, less.b)) >= 1.0) break;
          }
          gl_FragData[0] = vec4(ground, sight);
          gl_FragData[1] = vec4(bodies, sight);
        }"))

(def ^:private dim-and-light
  "What the ground and the bodies share. `keep` is what is left of the paint and `add` comes on top, of
   what is open; `shown` puts that together with what is known in the dark. u_dim has the shade in red,
   how much is known in green, and how much unknown in alpha."
  (str precision dark/shader
       "uniform sampler2D u_light; uniform sampler2D u_dim;
        uniform vec2 u_size; uniform vec2 u_dimScale; uniform vec2 u_dimFrom;
        uniform vec4 u_night; uniform float u_shade;
        float g_light; float g_roof; float g_open; float g_known;     // for whoever wants to know more of this pixel
        vec4 g_lit;
        void dimAndLight(out vec3 keep, out vec3 add) {
          vec2 at = gl_FragCoord.xy;
          vec4 dim = texture2D(u_dim, at * u_dimScale + u_dimFrom);
          float a = dim.r * u_shade;
          vec3 t = vec3(0.0);
          t = mix(t, u_night.rgb, u_night.a);  a = 1.0 - (1.0 - a) * (1.0 - u_night.a);
          vec4 sum = texture2D(u_light, at / u_size);
          vec3 s = 1.0 - exp(-2.6 * sum.rgb);
          float k = max(s.r, max(s.g, s.b));
          g_light = k; g_roof = dim.r; g_known = dim.g; g_open = max(0.0, 1.0 - dim.g - dim.a); g_lit = vec4(s, sum.a);
          keep = 1.0 - a * (1.0 - s);
          add = t * (1.0 - k) + s * a * 0.20;             // and the haze of the light
        }
        vec3 shown(vec3 paint, vec3 keep, vec3 add, float body) {
          vec3 c = (paint * keep + add) * g_open;
          return g_known > 0.0 ? c + g_known * inTheDark(paint, g_lit.rgb, g_lit.a, body) : c;
        }\n"))

(def ^:private screen-vertex
  "attribute vec2 a_position; void main() { gl_Position = vec4(a_position, 0.0, 1.0); }")

(def ^:private ground-fragment
  "u_cover has one pixel for each cell: red is how much of a wall stands there, green whether
   there is ground to darken. The blur is that of contact/below."
  (str dim-and-light
       "uniform sampler2D u_paint; uniform sampler2D u_cover;
        uniform vec2 u_cells; uniform vec2 u_cellScale; uniform vec2 u_cellFrom; uniform vec2 u_wall;
        bool outside(vec2 at) { return at.x < 0.0 || at.y < 0.0 || at.x >= u_cells.x || at.y >= u_cells.y; }
        float solid(vec2 cell) { return outside(cell) ? 1.0 : texture2D(u_cover, (cell + 0.5) / u_cells).r; }
        float besideWalls(vec2 at) {
          vec2 cell = floor(at);
          if (texture2D(u_cover, (cell + 0.5) / u_cells).g < 0.5) return 0.0;
          vec2 in_ = at - cell - 0.5;
          vec2 side = vec2(in_.x < 0.0 ? -1.0 : 1.0, in_.y < 0.0 ? -1.0 : 1.0);
          vec2 near = max(vec2(0.0), 1.0 - (0.5 - abs(in_)) / u_wall.x);
          near = 0.5 * near * near;                    // how much of the blur lies past that side
          if (near.x + near.y <= 0.0) return 0.0;
          return u_wall.y * (near.x * (1.0 - near.y) * solid(cell + vec2(side.x, 0.0))
                             + (1.0 - near.x) * near.y * solid(cell + vec2(0.0, side.y))
                             + near.x * near.y * solid(cell + side));
        }
        void main() {
          vec2 at = gl_FragCoord.xy * u_cellScale + u_cellFrom;
          if (outside(at)) { gl_FragColor = vec4(0.0, 0.0, 0.0, 1.0); return; }
          vec3 keep; vec3 add; dimAndLight(keep, add);
          float dark = besideWalls(at) * (1.0 - 0.3 * g_light);          // light reaches into a corner
          vec3 left = 1.0 - dark * vec3(1.0, 0.98, 0.90);
          vec3 paint = texture2D(u_paint, gl_FragCoord.xy / u_size).rgb;
          // rock is painted black where it goes on unseen: neither the night nor a fire colors that
          add *= smoothstep(0.0, 0.07, max(paint.r, max(paint.g, paint.b)));
          gl_FragColor = vec4(shown(paint, keep, add, 0.0) * left, 1.0);
        }"))

(def ^:private body-vertex
  (str quads/corner "void main() { pass(); }"))

(def ^:private body-fragment
  (str quads/paint dim-and-light
       "uniform float u_blocks;
        void main() { // half a halving sharper, as the pictures of blocks have been made small once
                      vec4 c = v_color * paint(u_blocks > 0.5 ? -0.5 : 0.0);
                      vec3 keep; vec3 add; dimAndLight(keep, add);
                      // who stands beside the unknown is not cut off where their head is over it
                      g_known = 1.0 - g_open;
                      gl_FragColor = u_blocks > 0.5 ? vec4(shown(c.rgb / max(c.a, 0.004), keep, add, 1.0) * c.a, c.a)
                                                    : vec4(shown(c.rgb, keep, add, 1.0), c.a); }"))

;; ---------------------------------------------------------------------------
;; What is kept on the graphics card. Everything here is for the GL thread only.
;; ---------------------------------------------------------------------------

(defonce ^:private tools (atom nil))     ; shaders, meshes, the texture of rows: made once
(defonce ^:private buffers (atom nil))   ; {:w :h :ground :bodies}, made again with the window
(defonce ^:private dim (atom nil))       ; {:made-from :samples :veil}, each a `picture-of`
(defonce ^:private stops (atom nil))     ; {:made-from :cells :cover}, the walls for the light and the ground
(defonce ^:private rows (atom nil))      ; {:by-id {id {:for :walls :standing :row}} :sent [row ...]}
(defonce ^:private flat (atom nil))      ; a picture as large as the screen, see `below!`
(defonce ^:private frame (atom nil))     ; the uniforms of this frame

(defn- shader ^ShaderProgram [vertex fragment]
  (let [s (ShaderProgram. ^String vertex ^String fragment)]
    (when-not (.isCompiled s) (throw (ex-info (str "A shader does not compile: " (.getLog s)) {})))
    s))

(defn- mesh ^Mesh [corners attributes]
  (Mesh. false (int corners) 0
         ^"[Lcom.badlogic.gdx.graphics.VertexAttribute;"
         (into-array VertexAttribute (map (fn [[n name]] (VertexAttribute. VertexAttributes$Usage/Generic (int n) ^String name)) attributes))))

(defn- data-texture
  "The name of a new texture for numbers, not for looks."
  []
  (let [gl Gdx/gl20 t (.glGenTexture gl)]
    (.glBindTexture gl GL20/GL_TEXTURE_2D t)
    (doseq [[k v] [[GL20/GL_TEXTURE_MIN_FILTER GL20/GL_NEAREST] [GL20/GL_TEXTURE_MAG_FILTER GL20/GL_NEAREST]
                   [GL20/GL_TEXTURE_WRAP_S GL20/GL_CLAMP_TO_EDGE] [GL20/GL_TEXTURE_WRAP_T GL20/GL_CLAMP_TO_EDGE]]]
      (.glTexParameteri gl GL20/GL_TEXTURE_2D (int k) (int v)))
    t))

(defonce ^:private hand-over (atom nil))     ; a buffer that the card can read from

(defn- send-numbers!
  "Have `bytes` as the texture `t` on place `unit`, `w` x `h` pixels of four."
  [t unit w h ^bytes bytes]
  (let [size (* 4 (long w) (long h))
        ^ByteBuffer b (let [^ByteBuffer b @hand-over]
                        (if (and b (<= size (.capacity b))) b (reset! hand-over (BufferUtils/newByteBuffer (* 2 size)))))]
    (.clear b)
    (.put b bytes 0 (min size (alength bytes)))
    (.position b 0)
    (.limit b size)
    (doto Gdx/gl20
      (.glActiveTexture (+ GL20/GL_TEXTURE0 (int unit)))
      (.glBindTexture GL20/GL_TEXTURE_2D (int t))
      (.glPixelStorei GL20/GL_UNPACK_ALIGNMENT 1)
      (.glTexImage2D GL20/GL_TEXTURE_2D 0 GL20/GL_RGBA (int w) (int h) 0 GL20/GL_RGBA GL20/GL_UNSIGNED_BYTE b))))

(defn- make-tools []
  (let [pixmap (Pixmap. (int sight/rays) (int (* 2 (long most-lights))) Pixmap$Format/RGBA8888)]
    {:light   (shader screen-vertex light-fragment)
     :ground  (shader screen-vertex ground-fragment)
     :body    (shader body-vertex body-fragment)
     :screen  (doto (mesh 6 [[2 "a_position"]])
                (.setVertices (float-array [-1 -1 1 -1 1 1 -1 -1 1 1 -1 1])))
     :heads   (data-texture) :list (data-texture)
     :pixmap  pixmap
     :rows-texture (doto (Texture. pixmap) (.setFilter Texture$TextureFilter/Nearest Texture$TextureFilter/Nearest))}))

(defn- rows-that-differ
  "[first last] of the rows, `w` long, in which a byte array of `old` is not like its one in `new`,
   nil if there is none."
  [w old new]
  (let [w (long w)
        ends (for [[^bytes a ^bytes b] (map vector old new)
                   :when (not (identical? a b))
                   :let  [from (java.util.Arrays/mismatch a b)]
                   :when (<= 0 from)]
               [from (loop [i (dec (alength a))] (if (= (aget a i) (aget b i)) (recur (dec i)) i))])]
    (when (seq ends)
      [(quot (long (reduce min (map first ends))) w) (quot (long (reduce max (map second ends))) w)])))

(defn- picture-of
  "A picture of the whole map, {:texture :size :bytes}: `size` pixels, each of the color `rgb` with
   the bytes of [red green alpha] added to it. `old`, nil for none, is one like it that may be written
   over: only the rows that differ are handed to the graphics card."
  [old [w h :as size] rgb [red green alpha :as bytes]]
  (let [w     (long w) h (long h) rgb (long rgb)
        old   (when (= size (:size old)) old)
        rows  (if old (rows-that-differ w (:bytes old) bytes) [0 (dec h)])]
    (if-not rows
      (assoc old :bytes bytes)
      (let [[y0 y1] rows
            y0    (long y0) high (inc (- (long y1) y0)) from (* w y0)
            pix   (Pixmap. (int w) (int high) Pixmap$Format/RGBA8888)
            ^bytes red red ^bytes green green ^bytes alpha alpha
            all   (int-array (* w high))]
        (dotimes [k (alength all)]
          (let [i (+ from k)]
            (aset all k (unchecked-int (bit-or rgb
                                               (bit-shift-left (bit-and 255 (aget red i)) 24)
                                               (bit-shift-left (bit-and 255 (aget green i)) 16)
                                               (bit-and 255 (aget alpha i)))))))
        (.put (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN)) all)
        (let [^Texture t (or (:texture old) (doto (Texture. pix) (.setFilter Texture$TextureFilter/Linear Texture$TextureFilter/Linear)))]
          (when old (.draw t pix (int 0) (int y0)))
          (.dispose pix)
          {:texture t :size size :bytes bytes})))))

(defn- in-bytes
  "`cells`, 0 to 1, as 0 to 255."
  ^bytes [^floats cells]
  (let [out (byte-array (alength cells))]
    (dotimes [i (alength out)] (aset out i (unchecked-byte (long (* 255.0 (aget cells i))))))
    out))

(defn- brought-up
  "`picture-of`, and what `old` had is given back if it could not be used again."
  [old size rgb bytes]
  (let [new (picture-of old size rgb bytes)]
    (when (and old (not (identical? (:texture old) (:texture new)))) (.dispose ^Texture (:texture old)))
    new))

(defonce ^:private waited? (atom false)) ; did the walls and the shade stay behind in the last frame

(defn- behind?
  "Is the light to go by the walls and the shade of the frame before? When somebody digs, the ground
   is painted anew (`busy?`), and all the maps of the light change as well: those come one frame
   later, but never two."
  [busy?]
  (let [wait? (boolean (and busy? @dim @stops (not @waited?)))]
    (reset! waited? wait?)
    wait?))

(defn- ensure-dim! [world]
  (let [now (lighting/made-from world)
        old @dim]
    (when-not (roof-shade/same? (:made-from old) now)
      (let [{:keys [width height shade known unknown veil]} (lighting/dim-map world)
            {w :width h :height} (:grid world)
            [r g b] rock/fog-rgb
            black   (bit-or (bit-shift-left (long r) 24) (bit-shift-left (long g) 16) (bit-shift-left (long b) 8))
            none    (byte-array (* (long w) (long h)))]
        (reset! dim {:made-from now
                     :samples (brought-up (:samples old) [width height] 0 [shade known unknown])
                     :veil    (brought-up (:veil old) [w h] black [none none (in-bytes veil)])})))))

(defn- cover-of [old world]
  (let [{:keys [^bytes solid takes]} (contact/cover world)
        new (brought-up old [(:width (:grid world)) (:height (:grid world))] 255 [solid takes (byte-array (alength solid))])]
    (.setFilter ^Texture (:texture new) Texture$TextureFilter/Nearest Texture$TextureFilter/Nearest)
    new))

(defn- ensure-stops! [world]
  (let [now [(:grid world) (get-in world [:kinds :building])]]
    (when-not (roof-shade/same? (:made-from @stops) now)
      (reset! stops {:made-from now :cells (lighting/obstacles world) :cover (cover-of (:cover @stops) world)}))
    (:cells @stops)))

(defn- ensure-buffers! []
  (let [w (max 1 (quot (.getWidth Gdx/graphics) 2))
        h (max 1 (quot (.getHeight Gdx/graphics) 2))
        make (fn [] (doto (FrameBuffer. Pixmap$Format/RGBA8888 (int w) (int h) false)
                      (-> .getColorBufferTexture (.setFilter Texture$TextureFilter/Linear Texture$TextureFilter/Linear))))]
    (when-not (and (= w (:w @buffers)) (= h (:h @buffers)))
      (doseq [k [:ground :bodies]] (some-> ^FrameBuffer (k @buffers) .dispose))
      (let [^FrameBuffer ground (make) ^FrameBuffer bodies (make)]
        ;; one run of the shader fills both: the picture of the second hangs on the first as well
        (.begin ground)
        (.glFramebufferTexture2D Gdx/gl20 GL20/GL_FRAMEBUFFER GL30/GL_COLOR_ATTACHMENT1 GL20/GL_TEXTURE_2D
                                 (.getTextureObjectHandle (.getColorBufferTexture bodies)) 0)
        (GL20C/glDrawBuffers (int-array [GL20/GL_COLOR_ATTACHMENT0 GL30/GL_COLOR_ATTACHMENT1]))
        (.end ground)
        (reset! buffers {:w w :h h :ground ground :bodies bodies})))
    @buffers))

;; ---------------------------------------------------------------------------
;; The light of a frame
;; ---------------------------------------------------------------------------

(defn- row-of
  "The row of `light`, out of `old` where nothing about it has changed."
  [old world cells bodies {:keys [at radius] :as light}]
  (let [for-what [at radius]
        standing (into (lighting/near bodies light) (lighting/trunks-near world light))
        same?    (and old (= for-what (:for old)) (sight/same-near? cells (:cells old) at radius))
        walls    (if same? (:walls old) (sight/walls cells at radius))]
    (if (and same? (= standing (:standing old)))
      (if (identical? cells (:cells old)) old (assoc old :cells cells))
      {:for for-what :cells cells :walls walls :standing standing
       :row (if (seq standing) (sight/with-bodies walls at radius standing) walls)})))

(defn- with-nearest
  "`row-of`, and in :nearest what sight/nearest says of its row."
  [old {:keys [row] :as now} {:keys [radius]}]
  (cond (:nearest now) now
        (identical? row (:row old)) (assoc now :nearest (:nearest old))
        :else (assoc now :nearest (sight/nearest row radius))))

(def ^:const ^:private at-once "So many lights are looked after together by one thread." 8)

(defn- each-light
  "[(f light) ...] of all `lights`. Many are shared out: this thread takes its part, and whoever is
   free takes some of the rest, so that it never waits for a thread that has not begun."
  [f lights]
  (let [n (count lights)]
    (if (<= n (* 2 (long at-once)))
      (mapv f lights)
      (let [out  (object-array n)
            each (long at-once)]
        (-> (IntStream/range 0 (int (quot (+ n (dec each)) each)))
            (.parallel)
            (.forEach (reify IntConsumer
                        (accept [_ k]
                          (loop [i (* each (long k))]
                            (when (and (< i n) (< i (* each (inc (long k)))))
                              (aset out i (f (nth lights i)))
                              (recur (inc i))))))))
        (vec out)))))

(defn- send-rows!
  "Have the rows of `lights` on the graphics card, in that order."
  [{:keys [^Pixmap pixmap ^Texture rows-texture]} world cells bodies lights]
  (let [old   (:by-id @rows)
        each  (fn [l] (let [was (get old (:id l))]
                      [(:id l) (with-nearest was (row-of was world cells bodies l) l)]))
        by-id (into {} (each-light each lights))
        now   (mapv #(:row (by-id (:id %))) lights)
        sent  (:sent @rows)]
    (when-not (and (<= (count now) (count sent)) (every? true? (map identical? now sent)))
      (let [^ByteBuffer buf (.getPixels pixmap)]
        (dotimes [i (count now)]
          (.position buf (int (* 4 (long sight/rays) i)))
          (.put buf ^bytes (nth now i))
          (.position buf (int (* 4 (long sight/rays) (+ i (long most-lights)))))
          (.put buf ^bytes (:nearest (by-id (:id (nth lights i))))))
        (.position buf 0)
        (.draw rows-texture pixmap 0 0)))
    (reset! rows {:by-id by-id :sent now})))

(defn- numbers-of
  "[places colors] of `lights`, four numbers each, for the shader."
  [lights]
  (let [n (count lights)
        at (float-array (* 4 n)) rgb (float-array (* 4 n))]
    (dotimes [i n]
      (let [{[x y] :at [dx dy] :shake [r g b] :rgb :keys [radius sees]} (nth lights i)
            k (* 4 i)]
        (aset at k       (float (+ (double x) (double dx))))
        (aset at (+ k 1) (float (+ (double y) (double dy))))
        (aset at (+ k 2) (float radius))
        (aset at (+ k 3) (float (/ (+ 0.5 i) (* 2.0 (double most-lights)))))
        (aset rgb k       (float r))
        (aset rgb (+ k 1) (float g))
        (aset rgb (+ k 2) (float b))
        (aset rgb (+ k 3) (float (or sees 0.0)))))
    [at rgb]))

(defn- add-up!
  "Fill `buffer`, both of its pictures, with the light of `lights` and what the eyes among them see. A pixel of the screen
   lies at `from` + `scale` times its place, in cells."
  [{:keys [^ShaderProgram light ^Mesh screen ^Texture rows-texture heads list]} ^FrameBuffer buffer [sx sy] from lights]
  (.begin buffer)
  (.glClearColor Gdx/gl 0.0 0.0 0.0 0.0)
  (.glClear Gdx/gl GL20/GL_COLOR_BUFFER_BIT)
  (when (seq lights)
    (let [w     (.getWidth buffer) h (.getHeight buffer)
          sx    (* (double sx) (/ (double (.getBackBufferWidth Gdx/graphics)) w))
          sy    (* (double sy) (/ (double (.getBackBufferHeight Gdx/graphics)) h))
          side  (light-tiles/side (/ 1.0 (Math/abs sx)))
          [fx fy] from
          {:keys [across down used] :as tiles} (light-tiles/tiles lights [w h] side [sx sy] from)
          [^floats at ^floats rgb] (numbers-of lights)
          rows  (max 1 (quot (+ (long used) (dec (long light-tiles/list-side))) (long light-tiles/list-side)))]
      (.glDisable Gdx/gl GL20/GL_BLEND)
      (.bind light)
      (send-numbers! heads 1 across down (:heads tiles))
      (send-numbers! list 2 light-tiles/list-side rows (:list tiles))
      (.bind rows-texture (int 0))
      (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)
      (.setUniformi light "u_rows" (int 0))
      (.setUniformi light "u_heads" (int 1))
      (.setUniformi light "u_list" (int 2))
      (.setUniform4fv light "u_at" at (int 0) (alength at))
      (.setUniform4fv light "u_rgb" rgb (int 0) (alength rgb))
      (.setUniformf light "u_cellScale" (float sx) (float sy))
      (.setUniformf light "u_cellFrom" (float fx) (float fy))
      (.setUniformf light "u_tiles" (float across) (float down))
      (.setUniformf light "u_side" (float side))
      (.setUniformf light "u_listRows" (float rows))
      (.render screen light GL20/GL_TRIANGLES (int 0) (int 6))
      (.glEnable Gdx/gl GL20/GL_BLEND)))
  (.end buffer))

(defn ensure!
  "Everything that has to be ready before the world batch begins: what is dim, and the light on
   what `cam` shows. `people` are those of the frame (sim.render.crowd), `bounds` the cells in view, `busy?` is
   whether some of the ground was painted in this frame."
  [world people ^OrthographicCamera cam tile-size bounds now-ms busy?]
  (when-not @tools (reset! tools (make-tools)))
  (let [t      @tools
        {:keys [ground]} (ensure-buffers!)
        {:keys [width height]} (:grid world)
        ts     (double tile-size)
        cells  (if (behind? busy?) (:cells @stops) (do (ensure-dim! world) (ensure-stops! world)))
        eyes   (lighting/eyes world people most-eyes)
        lights (into (lighting/lights world bounds now-ms (- (long most-lights) (count eyes))) eyes)]
    (send-rows! t world cells (lighting/bodies people) lights)
    ;; from a pixel of the window to a point of the dim texture
    (let [pw    (double (.getBackBufferWidth Gdx/graphics))
          ph    (double (.getBackBufferHeight Gdx/graphics))
          zoom  (double (.zoom cam))
          wide  (/ (* zoom (double (.viewportWidth cam))) ts)        ; in cells
          high  (/ (* zoom (double (.viewportHeight cam))) ts)
          left  (- (/ (double (.x (.position cam))) ts) (/ wide 2.0))
          low   (- (/ (double (.y (.position cam))) ts) (/ high 2.0))
          n     (inc (* 2.0 (double width)))
          m     (inc (* 2.0 (double height)))]
      (reset! frame {:size  [pw ph]
                     :scale [(/ (* 2.0 wide) (* pw n)) (/ (* -2.0 high) (* ph m))]
                     :cells [width height]
                     :cell-scale [(/ wide pw) (/ (- high) ph)]
                     :cell-from  [left (- (double height) low)]
                     :from  [(/ (+ 0.5 (* 2.0 left)) n) (/ (+ 0.5 (* 2.0 (- (double height) low))) m)]
                     :night (sky/tint world)})
      (add-up! t ground (:cell-scale @frame) (:cell-from @frame) lights))))

(defn- set-up!
  "Give `s`, a shader with dimAndLight in it, what it needs, with the light of `buffer`."
  [^ShaderProgram s ^FrameBuffer buffer]
  (let [{[pw ph] :size [sx sy] :scale [fx fy] :from [r g b a] :night} @frame]
    (.bind s)
    (.setUniformf s "u_size" (float pw) (float ph))
    (.setUniformf s "u_dimScale" (float sx) (float sy))
    (.setUniformf s "u_dimFrom" (float fx) (float fy))
    (.setUniformf s "u_night" (float r) (float g) (float b) (float a))
    (.setUniformf s "u_shade" (float roof-shade/strength))
    (.setUniformi s "u_light" (int 1))
    (.setUniformi s "u_dim" (int 2))
    (.bind ^Texture (:texture (:samples @dim)) (int 2))
    (.bind (.getColorBufferTexture buffer) (int 1))
    ;; the batch binds its own pictures wherever the last one went
    (.glActiveTexture Gdx/gl GL20/GL_TEXTURE0)))

(defn below!
  "What is drawn from here to `over-ground!` lies flat. Before the world batch begins."
  []
  (let [w (max 1 (.getBackBufferWidth Gdx/graphics)) h (max 1 (.getBackBufferHeight Gdx/graphics))
        ^FrameBuffer old @flat]
    (when-not (and old (= w (.getWidth old)) (= h (.getHeight old)))
      (some-> old .dispose)
      (reset! flat (FrameBuffer. Pixmap$Format/RGB888 (int w) (int h) false)))
    (.begin ^FrameBuffer @flat)
    (.glClear Gdx/gl GL20/GL_COLOR_BUFFER_BIT)))

(defn over-ground!
  "Put all that `batch` has drawn since `below!` on the screen, dimmed and lit: the ground, and what
   lies on it."
  [^SpriteBatch batch]
  (.end batch)
  (.end ^FrameBuffer @flat (int 0) (int 0) (.getBackBufferWidth Gdx/graphics) (.getBackBufferHeight Gdx/graphics))
  (let [{:keys [^ShaderProgram ground ^Mesh screen]} @tools
        {[w h] :cells [sx sy] :cell-scale [fx fy] :cell-from} @frame]
    (set-up! ground (:ground @buffers))
    (.setUniformf ground "u_cells" (float w) (float h))
    (.setUniformf ground "u_cellScale" (float sx) (float sy))
    (.setUniformf ground "u_cellFrom" (float fx) (float fy))
    (.setUniformf ground "u_wall" (float contact/wall-reach) (float contact/wall-strength))
    (.setUniformi ground "u_cover" (int 3))
    (.bind ^Texture (:texture (:cover @stops)) (int 3))
    (.setUniformi ground "u_paint" (int 0))
    (.bind (.getColorBufferTexture ^FrameBuffer @flat) (int 0))
    (.glDisable Gdx/gl GL20/GL_BLEND)
    (.render screen ground GL20/GL_TRIANGLES (int 0) (int 6)))
  (.begin batch))

(def ^:private cell-to-screen
  "For a shader in the air that has corners of its own: where on the screen a point of the map is."
  (str precision
       "uniform vec2 u_size; uniform vec2 u_cellScale; uniform vec2 u_cellFrom;
        vec4 onScreen(vec2 cell) { return vec4((cell - u_cellFrom) / u_cellScale / u_size * 2.0 - 1.0, 0.0, 1.0); }\n"))

(defn shader-in-the-air
  "A shader for something in the air. `fragment` is handed to it after dimAndLight, and has cellAt() to
   tell what cell, y down, a pixel lies on. Without a `vertex` it goes over the whole screen, and one
   has onScreen(cell)."
  ^ShaderProgram [vertex fragment]
  (shader (if vertex (str cell-to-screen vertex) screen-vertex)
          (str dim-and-light
               "uniform vec2 u_cellScale; uniform vec2 u_cellFrom;
                vec2 cellAt() { return gl_FragCoord.xy * u_cellScale + u_cellFrom; }\n"
               fragment)))

(defn view
  "What the screen shows in this frame, in cells: {:pixels, so many to a cell, :from [x y] the upper left
   corner, :size [w h]}."
  []
  (let [{[pw ph] :size [sx sy] :cell-scale [fx fy] :cell-from} @frame
        high (* (double ph) (- (double sy)))]
    {:pixels (/ 1.0 (double sx)) :from [fx (- (double fy) high)] :size [(* (double pw) (double sx)) high]}))

(defn whole-screen! "Draw every pixel of the screen with `s`." [s]
  (.render ^Mesh (:screen @tools) ^ShaderProgram s GL20/GL_TRIANGLES (int 0) (int 6)))

(defn part-of-the-screen!
  "Draw with `s` only what lies in the box of cells [x0 y0 x1 y1], y down."
  [s [x0 y0 x1 y1]]
  (let [{[sx sy] :cell-scale [fx fy] :cell-from} @frame
        pixel (fn [cell from scale] (int (Math/round (/ (- (double cell) (double from)) (double scale)))))
        left  (pixel x0 fx sx) low (pixel y1 fy sy)]
    (.glEnable Gdx/gl GL20/GL_SCISSOR_TEST)
    (.glScissor Gdx/gl left low (- (int (pixel x1 fx sx)) (int left)) (- (int (pixel y0 fy sy)) (int low)))
    (whole-screen! s)
    (.glDisable Gdx/gl GL20/GL_SCISSOR_TEST)))

(declare on-bodies!)

(defn in-the-air!
  "Let (draw! s) lay something over all that `batch` has drawn, with `s`, one of those shaders, which has
   been told all about the light."
  [^SpriteBatch batch ^ShaderProgram s draw!]
  (.end batch)
  (let [{[sx sy] :cell-scale [fx fy] :cell-from} @frame]
    (set-up! s (:ground @buffers))
    (.setUniformf s "u_cellScale" (float sx) (float sy))
    (.setUniformf s "u_cellFrom" (float fx) (float fy))
    (.glEnable Gdx/gl GL20/GL_BLEND)
    (.glBlendFunc Gdx/gl GL20/GL_SRC_ALPHA GL20/GL_ONE_MINUS_SRC_ALPHA)
    (draw! s))
  (.begin batch)
  (on-bodies! batch))

(defn- through-bodies! [^SpriteBatch batch blocks?]
  (let [^ShaderProgram s (:body @tools)]
    (.flush batch)
    (set-up! s (:bodies @buffers))
    (.setUniformf s "u_blocks" (float (if blocks? 1.0 0.0)))
    (.setBlendFunction batch (if blocks? GL20/GL_ONE GL20/GL_SRC_ALPHA) GL20/GL_ONE_MINUS_SRC_ALPHA)
    (.setShader batch s)))

(defn on-bodies!
  "From here on whatever `batch` draws is dimmed and lit by itself."
  [batch]
  (through-bodies! batch false))

(defn on-pictures!
  "The same for pictures of whole blocks (sim.render.far), whose color is multiplied by how much
   it covers. To be followed by `on-bodies!`."
  [batch]
  (through-bodies! batch true))

(defn plain!
  "From here on `batch` draws in full color again, whatever the hour."
  [^SpriteBatch batch]
  (.setShader batch nil))

(defn draw-veil
  "Lay the dark inside of the mountains over a small picture of the whole map at [x y w h]:
   for the minimap, which would give away every cave."
  [^SpriteBatch batch [x y w h]]
  (when-let [^Texture veil (:texture (:veil @dim))]
    (.setColor batch Color/WHITE)
    (.draw batch veil (float x) (float y) (float w) (float h))))

(defn dispose! []
  (doseq [k [:light :ground :body]] (some-> ^ShaderProgram (k @tools) .dispose))
  (some-> ^Mesh (:screen @tools) .dispose)
  (doseq [k [:heads :list]] (some->> (k @tools) int (.glDeleteTexture Gdx/gl20)))
  (some-> ^Pixmap (:pixmap @tools) .dispose)
  (some-> ^Texture (:rows-texture @tools) .dispose)
  (doseq [picture [(:samples @dim) (:veil @dim) (:cover @stops)]] (some-> ^Texture (:texture picture) .dispose))
  (doseq [k [:ground :bodies]] (some-> ^FrameBuffer (k @buffers) .dispose))
  (some-> ^FrameBuffer @flat .dispose)
  (doseq [a [tools buffers dim stops rows flat frame]] (reset! a nil)))
