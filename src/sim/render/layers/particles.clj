(ns sim.render.layers.particles
  "Ambient life: butterflies working the flower patches, and smoke off the fires.
   The GL edge over the pure sim.render.particles core, in the shape every layer
   uses: the math is headless-tested, the drawing here is not.

   REAL TIME, NOT SIM TIME. Everything reads the frame's wall-clock `now-ms`, so
   the butterflies keep flitting and the smoke keeps rising while the game is
   PAUSED. That is the point: a paused colony should look like a held breath, not
   like a crashed process. Nothing here touches the world beyond reading it.

   STATE. Two atoms, both plain `def` and both disposable VIEW state:

     `pool`   the live butterflies. A plain def, deliberately NOT defonce: a hot
              reload after a shape change should rebuild the pool cleanly rather
              than step stale maps, and it refills within a frame. The one-frame
              blink is the intended behaviour, not a bug to fix with defonce.
     `anchors` a memo of the visible flower positions, keyed on the grid's
              IDENTITY plus the scan window (the sim.pathgrid / sim.regions memo
              trick). A stationary camera therefore recomputes nothing, and mining
              a cell invalidates for free, because tile/set-tile returns a new grid.

   COST CONTROL. Three guards, in order of how much they save: an early-out below
   16 on-screen pixels per tile (an 8px butterfly is sub-pixel noise there, and
   not worth a frame of work), a 48x48 clamp on the anchor scan (~2300 cells, not
   a whole 200x200 map), and the memo above.

   COMPOSITOR SLOT: immediately after the y-sorted standing pass and BEFORE the
   designation overlays, the ambient tint and the glow. Two reasons. Particles are
   airborne, so they must pass OVER pawns and walls, which puts them above the
   sort. But they are still objects IN the world, so the sky has to dim them
   exactly as it dims a pawn: drawn above the tint, a white butterfly would be the
   brightest thing on a midnight map, and campfire smoke would sit as a grey
   smudge over the fire's own glow instead of being lit warm by it. Player
   affordances (chop marks, blueprints, selection, cursors) stay above everything,
   unchanged."
  (:require
   [sim.calendar          :as calendar]
   [sim.defs              :as defs]
   [sim.render.cull       :as cull]
   [sim.render.daynight   :as daynight]
   [sim.render.ground     :as ground]
   [sim.render.light      :as light]
   [sim.render.particles  :as particles]
   [sim.render.sprites    :as sprites]
   [sim.rng               :as rng]
   [sim.ui-state          :as ui])
  (:import
   (com.badlogic.gdx.graphics Color)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)))

(set! *warn-on-reflection* true)

(def ^:private ^:const min-tile-px
  "Below this many on-screen pixels per tile the whole layer is skipped."
  16.0)

(def ^:private ^:const window-cells
  "Edge of the square anchor-scan window, centred on the visible rect. Bounds the
   per-frame clutter scan independently of map size."
  48)

(def ^:private ^:const flap-fps 8)

(def ^:private ^:const night-fade
  "How much of a butterfly's opacity darkness takes. Butterflies are diurnal, so
   they should thin out and vanish as the light goes; keeping a sliver at full
   darkness costs nothing and avoids a hard pop at the last keyframe."
  0.9)

(def ^:private butterfly-tints
  "Wing colors. The sprite is near-white, so a tint is what makes one authored
   pair of frames read as three species."
  [[1.00 1.00 0.98]      ; white
   [1.00 0.95 0.62]      ; pale yellow
   [1.00 0.76 0.48]])    ; soft orange

(def ^:private smoke-graphics
  "Puff silhouettes, indexed by the pure core's per-puff :variant."
  [:ambient/smoke-a :ambient/smoke-b :ambient/smoke-c])

;; A faint warm cast, kept near white: the puff art is deliberately high-key (a
;; mid-grey puff reads as a pebble), so the tint must not undo that.
(def ^:private ^:const smoke-tint-r 0.96)
(def ^:private ^:const smoke-tint-g 0.94)
(def ^:private ^:const smoke-tint-b 0.92)

(def ^:private ^:const layer-salt 9137)

;; Disposable view state. See the ns docstring on why these are def, not defonce.
(def ^:private pool (atom []))
(def ^:private anchors (atom nil))

(def ^:private ^:const window-snap
  "The window centre is snapped to this lattice. A window that tracked the camera
   exactly would miss the anchor memo on every tile crossed while panning, and
   would retire a butterfly each time the trailing edge swept past its flower.
   Snapping trades a few cells of centring for a cache that survives small pans."
  4)

(defn- window
  "Clamp the visible tile rect to a `window-cells` square about its (snapped)
   centre, so the anchor scan is bounded by the window and never by the map."
  [[x0 y0 x1 y1]]
  (let [half (quot (long window-cells) 2)
        snap (long window-snap)
        cx   (* snap (quot (quot (+ (long x0) (long x1)) 2) snap))
        cy   (* snap (quot (quot (+ (long y0) (long y1)) 2) snap))]
    [(max (long x0) (- cx half)) (max (long y0) (- cy half))
     (min (long x1) (+ cx half)) (min (long y1) (+ cy half))]))

(defn- visible-anchors
  "Flower points for `win`, memoized on [grid identity, window]. The grid is
   compared by IDENTITY: tile/set-tile returns a fresh grid, so mining a cell
   drops the memo within a frame, and nothing else can."
  [world grid win]
  (let [cached @anchors]
    (if (and cached (identical? grid (:grid cached)) (= win (:window cached)))
      (:points cached)
      (let [pts {:grid   grid
                 :window win
                 :points (particles/anchor-points (ground/ground-seed world) grid win)}]
        (reset! anchors pts)
        (:points pts)))))

(defn- blit
  "Draw `graphic-id` CENTRED on world-pixel (px, py) at `size` pixels square, tinted
   `color`. Rounds to whole pixels: the sprites are Nearest-filtered, so a sub-pixel
   anchor makes the art shimmer between neighbouring texels as it drifts.

   The pixel args are unhinted and re-bound as doubles inside: a primitive-hinted
   fn caps at 4 args, and this one needs seven."
  [^SpriteBatch batch graphic-id px py size ^Color color now-ms]
  (when-let [gr (defs/graphic graphic-id)]
    (when-let [^TextureRegion region (sprites/graphic-region gr :down now-ms)]
      (let [size (double size)
            w    (Math/round size)
            x    (Math/round (- (double px) (/ size 2.0)))
            y    (Math/round (- (double py) (/ size 2.0)))]
        (.setColor batch color)
        (.draw batch region (float x) (float y) (float w) (float w))
        (.setColor batch Color/WHITE)))))

(defn- draw-butterflies
  [world ^SpriteBatch batch tile-size bounds now-ms]
  (let [grid  (:grid world)
        win   (window bounds)
        pts   (visible-anchors world grid win)
        seed  (rng/derive-seed (ground/ground-seed world) layer-salt)
        live  (swap! pool particles/step now-ms pts seed)
        ts    (double tile-size)
        size  (* 0.25 ts)                     ; the graphic's quarter-tile draw size
        alpha (- 1.0 (* (double night-fade)
                        (daynight/darkness (calendar/day-fraction world))))]
    (when (pos? alpha)
      (doseq [p live]
        (let [[x y]   (particles/particle-pos p now-ms)
              [r g b] (nth butterfly-tints (mod (long (:i p)) (count butterfly-tints)))
              gid     (if (zero? (particles/flap-frame p now-ms flap-fps))
                        :ambient/butterfly-a
                        :ambient/butterfly-b)]
          (blit batch gid (* (double x) ts) (* (double y) ts) size
                (Color. (float r) (float g) (float b) (float alpha))
                now-ms))))))

(defn- draw-smoke
  "One rising column per lit emitter. Emitters come from sim.render.light/lights,
   the SAME query the glow pass uses, so smoke and firelight can never drift apart:
   anything that glows smokes, and a blueprint (an unbuilt fire) does neither."
  [world ^SpriteBatch batch tile-size bounds now-ms]
  (let [ts     (double tile-size)
        h      (double (:height (:grid world)))
        base   (rng/derive-seed (ground/ground-seed world) layer-salt)
        ;; a puff is half a tile at scale 1; the pure core's scale grows it
        size   (* 0.5 ts)]
    (doseq [l (light/lights world bounds)]
      (let [[cx cy] (:pos l)
            ;; the fire's cell centre, a little above the flame's base
            origin  [(+ (double cx) 0.5) (+ (- h (double cy) 1.0) 0.7)]
            seed    (rng/derive-seed base (long (:id l)))]
        (doseq [{:keys [pos alpha scale variant]} (particles/smoke-puffs origin now-ms seed)]
          (blit batch (nth smoke-graphics (mod (long variant) (count smoke-graphics)))
                (* (double (nth pos 0)) ts) (* (double (nth pos 1)) ts)
                (* size (double scale))
                (Color. (float smoke-tint-r) (float smoke-tint-g) (float smoke-tint-b)
                        (float alpha))
                now-ms))))))

(defn draw
  "Draw the frame's ambient particles. `bounds` is the frame's visible tile rect
   (computed once in the compositor); `now-ms` is the frame's wall clock.

   No-op when zoomed far out. The pool is then left untouched rather than cleared,
   so zooming back in resumes with the same butterflies (their hops are absolute-
   timestamped, so anyone who was due simply hops on the first frame back)."
  [world ^SpriteBatch batch tile-size bounds now-ms]
  (when (>= (cull/tile-screen-px (:zoom (ui/camera)) tile-size) (double min-tile-px))
    (draw-butterflies world batch tile-size bounds now-ms)
    (draw-smoke world batch tile-size bounds now-ms)))
