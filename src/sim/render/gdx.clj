(ns sim.render.gdx
  "libGDX-based graphical renderer.

   This namespace replaces (eventually) the terminal renderer in sim.render.
   The window owns its own thread + OpenGL context; the sim still ticks on
   sim.clock's thread. Both observe the same world atom — no locking,
   atomic reads, immutable snapshots.

   Architecture sketch (we'll grow into it):
     - one ApplicationAdapter proxy = the libGDX entry point
     - one SpriteBatch for all draw calls
     - the letters of the interface (sim.render.fonts), made at their final size
     - one OrthographicCamera for the world view
     - the interface is panes made of parts (sim.ui.scene)

   Camera model: TWO OrthographicCameras.
     - world-cam pans/zooms; world layers draw under it
     - ui-cam stands still and is measured in units (sim.ui.size); the panes are drawn under it
   Swapping batch.setProjectionMatrix between them is the entire trick to
   'this scrolls, that stays put'. World-cam state is synced each frame
   from sim.ui-state (plain data) — the Java camera is a derived view."
  (:refer-clojure :exclude [run!])      ; our run! shadows clojure.core/run! (unused here)
  (:require
   [sim.app]           ; loaded so we can use fully-qualified sim.app/* in render
   [sim.blame         :as blame]
   [sim.clock         :as clock]
   [sim.keeping       :as keeping]
   [sim.screens]       ; loaded so we can use sim.screens/draw-screen fully-qualified
   [sim.screens.play]                    ; side-effect: register :play defmethod
   [sim.screens.main-menu]              ; side-effect: register :main-menu defmethod
   [sim.screens.pause-menu]             ; side-effect: register :pause-menu defmethod
   [sim.screens.worldgen]               ; side-effect: register :worldgen defmethod
   [sim.plug          :as plug]
   [sim.settings      :as settings]
   [sim.ui-state      :as ui]
   [sim.ui.size       :as size]
   [sim.world         :as world]
   [sim.render.ahead     :as ahead]
   [sim.render.fonts     :as fonts]
   [sim.render.layers.lighting :as lighting-layer]
   [sim.render.layers.water :as water-layer]
   [sim.render.frames    :as frames]
   [sim.render.nap       :as nap]
   [sim.render.pace      :as pace]
   [sim.render.photo     :as photo]
   [sim.render.quads     :as quads]
   [sim.render.people    :as people]
   [sim.render.far       :as far]
   [sim.render.sharp     :as sharp]
   [sim.render.sprites   :as sprites])
  (:import
   (com.badlogic.gdx ApplicationAdapter Gdx Input$Keys InputAdapter InputMultiplexer InputProcessor)
   (com.badlogic.gdx.backends.lwjgl3
    Lwjgl3Application Lwjgl3ApplicationConfiguration)
   (com.badlogic.gdx.graphics Color GL20 OrthographicCamera Pixmap Pixmap$Format Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

;; Single source of truth for pixels-per-tile. Public so REPL helpers
;; (user/look-at!) and the sprite layers reference it instead of re-hardcoding.
;; Art is drawn at 128 px per tile (sim.art.ink), which is what the closest zoom shows.
(def ^:const tile-size  32)
(def ^:const ^:private screen-w   800)
(def ^:const ^:private screen-h   600)

(defn- make-pixel
  "One white pixel: tinted and stretched through the SpriteBatch it is every plain surface.
   GL thread."
  ^Texture []
  (let [pm (doto (Pixmap. 1 1 Pixmap$Format/RGBA8888) (.setColor Color/WHITE) (.fill))
        t  (Texture. pm)]
    (.dispose pm)
    t))

(defn- poll-camera-keys!
  "Pan the camera from held arrow / WASD keys. Polled once per frame rather
   than driven by key-repeat events, which lag for continuous movement.
   Pan speed scales with zoom so the world moves at a consistent screen
   pace whether zoomed in or out."
  []
  (let [input* Gdx/input
        speed  (* 8.0 (double (:zoom (ui/camera))))
        down?  (fn [k] (.isKeyPressed input* (int k)))]
    (when (or (down? Input$Keys/LEFT)  (down? Input$Keys/A)) (ui/pan! (- speed) 0.0))
    (when (or (down? Input$Keys/RIGHT) (down? Input$Keys/D)) (ui/pan! speed 0.0))
    (when (or (down? Input$Keys/UP)    (down? Input$Keys/W)) (ui/pan! 0.0 speed))
    (when (or (down? Input$Keys/DOWN)  (down? Input$Keys/S)) (ui/pan! 0.0 (- speed)))))

(defn- measure-window!
  "Tell the interface how large the window is."
  []
  (let [g Gdx/graphics
        w (.getWidth g)
        h (.getHeight g)]
    (size/window! w h (if (pos? w) (/ (double (.getBackBufferWidth g)) w) 1.0))))

(defn- fit-units!
  "Let the interface's camera show as many units as the window holds."
  [^OrthographicCamera cam]
  (let [[w h] (:full @size/now)]
    (when-not (and (== (float w) (.viewportWidth cam)) (== (float h) (.viewportHeight cam)))
      (.setToOrtho cam false (double w) (double h)))))

(def ^:private keys-everywhere
  "Keys that mean the same on every screen: Ctrl 0 (Cmd 0) sets the interface back to the size it
   picks by itself."
  (proxy [InputAdapter] []
    (keyDown [keycode]
      (let [down? (fn [k] (.isKeyPressed Gdx/input (int k)))]
        (if (and (= (int keycode) Input$Keys/NUM_0)
                 (some down? [Input$Keys/CONTROL_LEFT Input$Keys/CONTROL_RIGHT Input$Keys/SYM]))
          (do (size/reset-size!) true)
          false)))))

(defn- register!
  "`processor` is what listens to the player on `screen`."
  [screen ^InputProcessor processor]
  (swap! sim.app/processors assoc screen
         (InputMultiplexer. (into-array InputProcessor [keys-everywhere processor]))))

(defn- make-listener
  "Build the ApplicationAdapter that libGDX will call into on the GL thread.
   `world-atom` is captured in closure so the proxy never touches a global —
   keeps it easy to test and easy to reason about lifetime."
  [world-atom]
  (let [batch     (atom nil)
        pixel     (atom nil)
        world-cam (atom nil)
        ui-cam    (atom nil)]
    (proxy [ApplicationAdapter] []
      (create []
        ;; All GL-resource creation MUST happen here: at this point libGDX
        ;; has bound the OpenGL context to this thread.
        (reset! batch (quads/batch))
        (reset! pixel (make-pixel))
        (settings/load!)
        (keeping/look!)
        (measure-window!)
        (size/start!)
        (sprites/load!)                 ; pack every image (GL thread)
        (let [wc (OrthographicCamera.)
              uc (OrthographicCamera.)]
          (.setToOrtho wc false (double screen-w) (double screen-h))
          (reset! world-cam wc)
          (reset! ui-cam uc))
        ;; Build all input processors and register them in sim.app/processors.
        ;; Screen transition fns swap them via setInputProcessor when :screen changes.
        (let [play-proc (sim.screens.play/make-processor
                         {:camera-fn (fn [] @world-cam)
                          :tile-size tile-size
                          :world-fn  (fn [] @world-atom)})]
          (register! :play play-proc))
        ;; Main-menu processor — built once GL exists, registered in app/processors.
        (register! :main-menu (sim.screens.main-menu/make-processor))
        ;; Worldgen processor — active only while :worldgen screen is showing.
        (register! :worldgen (sim.screens.worldgen/make-processor))
        ;; Pause-menu processor — modal overlay over the frozen play view.
        (register! :pause-menu (sim.screens.pause-menu/make-processor))
        ;; Initial active processor: :main-menu (the app boots there per sim.app/initial-app).
        ;; All four processors are registered in sim.app/processors above; the screen
        ;; transition fns swap them via setInputProcessor when :screen changes.
        (.setInputProcessor Gdx/input (get @sim.app/processors :main-menu)))

      (render []
        (if (nap/asleep? (System/nanoTime))
          (nap/lie-still!)
          (do
            (pace/wait!)
            (frames/begin!)
            (poll-camera-keys!)
            (size/tick! (System/currentTimeMillis))
            (fit-units! @ui-cam)
            (fonts/ensure!)                 ; may free old textures, so before any batch
            (let [^SpriteBatch        b   @batch
                  ^Texture            px  @pixel
                  ^OrthographicCamera wc  @world-cam
                  ^OrthographicCamera uc  @ui-cam
                  w   (ahead/world-to-draw @world-atom (clock/standing?))
                  ctx {:batch      b
                       :pixel     px
                       :world-cam wc
                       :ui-cam    uc
                       :tile-size tile-size
                       :world     w
                       :app       @sim.app/app}]
              (.glClearColor Gdx/gl 0.12 0.13 0.16 1.0)
              (.glClear      Gdx/gl GL20/GL_COLOR_BUFFER_BIT)
              ;; It ends the window and with it the program, which saves the colony on its way out.
              (try (sim.screens/draw-screen (sim.app/current-screen) ctx)
                   (catch Throwable t
                     (keeping/undrawn!)
                     (binding [*out* *err*] (println "[gdx] drawing threw, in" (blame/in-words (blame/who t))))
                     (throw t))))
            (frames/end!))))

      (resize [w h]
        (.setToOrtho ^OrthographicCamera @world-cam false (double w) (double h))
        (measure-window!))

      (dispose []
        ;; Window closed → stop the sim loop. In `clj -M:run` this lets the
        ;; parked main thread (sim.core/-main) fall through so the process
        ;; exits; in the REPL it just halts ticking and leaves the session up.
        (clock/stop!)
        (keeping/close! @world-atom)     ; the process ends with the window, so this one is waited for
        (pace/stop!)
        (sprites/dispose!)
        (people/dispose!)
        (lighting-layer/dispose!)
        (water-layer/dispose!)
        (sharp/dispose!)
        (far/dispose!)
        (photo/dispose!)
        (doseq [{:keys [dispose!]} (plug/entries :layer)] (when dispose! (dispose!)))
        (fonts/dispose!)
        (when-let [b @batch] (.dispose ^SpriteBatch b))
        (when-let [p @pixel] (.dispose ^Texture     p))))))

(defn run!
  "Open the libGDX window and run it ON THE CALLING THREAD, which MUST be the
   process main thread (a hard macOS requirement, and now uniform on every
   platform). Blocks until the window closes. `sim.core/-main` calls this on
   the main thread; `dispose` (window close) stops the sim clock."
  ([] (run! world/world))
  ([world-atom]
   (let [paced? (pace/start!)            ; then nothing else may hold a frame back
         cfg (doto (Lwjgl3ApplicationConfiguration.)
               (.setTitle "sim")
               (.setWindowedMode 800 600)
               (.useVsync (not paced?))
               (.setForegroundFPS (if paced? 0 60)))]
     (Lwjgl3Application. (make-listener world-atom) cfg))))

(defn stop!
  "Ask the libGDX application to exit gracefully. Safe to call from REPL."
  []
  (when-let [app Gdx/app]
    (.exit app))
  :stopping)
