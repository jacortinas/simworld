(ns sim.app
  "App-level state machine above the sim clock.

   Owns the {:screen :worldgen :pause-menu} atom and is the SINGLE place
   that orchestrates `sim.clock`, `sim.world`, and screen transitions in
   tandem. Screens read `current-screen` each frame to decide what to draw;
   the worldgen background future writes phase + result via `swap! app
   next-app-state` (the pure update fn).

   `next-app-state` is fully unit-tested. The effectful transition wrappers
   below are thin orchestrators over the pure fn plus `clock/start!` /
   `clock/stop!` / `setInputProcessor` — too thin to merit their own tests;
   the *logic* lives in the pure fn."
  (:require
   [sim.blame    :as blame]
   [sim.clock    :as clock]
   [sim.keeping  :as keeping]
   [sim.pathgrid :as pathgrid]
   [sim.rng      :as rng]
   [sim.save     :as save]
   [sim.settings :as settings]
   [sim.terms    :as terms]
   [sim.ui-state :as ui]
   [sim.world    :as world]
   [sim.worldgen :as worldgen])
  (:import
   (com.badlogic.gdx Gdx)))

(set! *warn-on-reflection* true)

(def initial-app
  "The boot value. Also what :quit-to-menu resets the whole atom to."
  {:screen     :main-menu                ; | :worldgen | :play | :pause-menu
   :worldgen   {:status :idle            ; | :running | :done | :failed
                :phase  nil              ; | :terrain | :detail | :opening
                :result nil              ; the generated world, or nil
                :error  nil}             ; a Throwable, or nil
                                         ; :save, the save it is read from (sim.saves/all), if it is not a new one
   :pause-menu {:was-paused? false}})    ; captured on enter-pause-menu

(defonce ^{:doc "The app atom. defonce so REPL reloads preserve current state."}
  app
  (atom initial-app))

(defn current-screen
  "The :screen the render loop should dispatch on this frame."
  []
  (:screen @app))

;; ---------------------------------------------------------------------------
;; PURE state-update logic. Tested exhaustively in sim.app-test.
;; ---------------------------------------------------------------------------

(defn next-app-state
  "Pure: (app event & args) -> new-app. Does NOT spawn futures, mutate the
   world, or call libGDX. The effectful wrappers (enter-worldgen!, etc.)
   compose this with their side effects.

   Events:
     :enter-worldgen           (no args)
     :open-save                [save], nil if it is still to be found out which
     :save-found               [save]
     :phase                    [phase-kw]
     :worldgen-done            [world]
     :worldgen-failed          [throwable]
     :enter-play               (no args)
     :enter-pause-menu         [was-paused?]
     :resume-from-pause-menu   (no args)
     :quit-to-menu             (no args)"
  [app event & args]
  (case event
    :enter-worldgen
    (if (= :running (get-in app [:worldgen :status]))
      app                                                      ; re-entry guard
      (assoc app
             :screen   :worldgen
             :worldgen {:status :running :phase :terrain
                        :result nil      :error nil}))

    :open-save
    (let [[save] args]
      (if (= :running (get-in app [:worldgen :status]))
        app
        (assoc app
               :screen   :worldgen
               :worldgen {:status :running :phase :opening
                          :result nil      :error nil :save (or save {})})))

    :save-found
    (let [[save] args]
      (assoc-in app [:worldgen :save] save))

    :phase
    (let [[phase] args]
      (assoc-in app [:worldgen :phase] phase))

    :worldgen-done
    (let [[world] args]
      (update app :worldgen assoc :status :done :phase nil :result world :error nil))

    :worldgen-failed
    (let [[t] args]
      (update app :worldgen assoc :status :failed :phase nil :result nil :error t))

    :enter-play
    (assoc app :screen   :play
               :worldgen (:worldgen initial-app))

    :enter-pause-menu
    (let [[was-paused?] args]
      (assoc app :screen     :pause-menu
                 :pause-menu {:was-paused? (boolean was-paused?)}))

    :resume-from-pause-menu
    (assoc app :screen     :play
               :pause-menu (:pause-menu initial-app))

    :quit-to-menu
    initial-app

    (throw (ex-info "Unknown app event" {:event event :args args}))))

;; ---------------------------------------------------------------------------
;; Effectful transition wrappers. Pure update + ≤2 side effects each:
;; clock control, world reset, libGDX input-processor swap.
;;
;; The processors atom is populated by sim.render.gdx/create once GL is up
;; (each screen's make-processor needs GL resources to build its hit-test).
;; Before that population happens, set-processor! is a no-op — safe for tests
;; that exercise the transitions without a live libGDX context.
;; ---------------------------------------------------------------------------

(defonce ^{:doc "Map of screen-keyword -> built InputProcessor. Populated by
                 sim.render.gdx/create after GL resources exist."}
  processors
  (atom {}))

(defn- set-processor!
  "Apply the InputProcessor for `screen`. No-op if processors aren't built yet
   (e.g. in tests) or if libGDX hasn't initialized."
  [screen]
  (when-let [p (get @processors screen)]
    (when-let [input Gdx/input]
      (.setInputProcessor input p))))

(defn transition!
  "Apply a state event via the pure update fn and, if :screen changed, swap
   the libGDX input processor to match. Returns the new app value."
  [event & args]
  (let [old-screen (:screen @app)
        new-app    (apply swap! app next-app-state event args)]
    (when (not= old-screen (:screen new-app))
      (set-processor! (:screen new-app)))
    new-app))

;; ---------------------------------------------------------------------------
;; The transitions, called from screens' input processors and from the
;; worldgen screen's per-frame :status :done observation.
;; ---------------------------------------------------------------------------

(defn enter-worldgen!
  "Kick off async worldgen on a background future, for a game by the terms the player chose last. The future writes phase
   updates and a final result/error into the app atom via next-app-state;
   the :worldgen screen polls them each frame. Idempotent while already
   running — the re-entry guard lives inside next-app-state; this fn only
   spawns the future when the swap actually transitioned out of a non-running
   state (using swap-vals! to make the check atomic with the CAS)."
  []
  (let [[old _new] (swap-vals! app next-app-state :enter-worldgen)]
    (when (not= :running (get-in old [:worldgen :status]))
      (set-processor! :worldgen)
      (future
        (try
          ;; nanoTime is the DELIBERATE "fresh world per New Colony" seed source.
          ;; worldgen/generate makes the seeds of the game and of its first map from it, so the run
          ;; is replayable/bit-identical from that seed (pass an explicit :seed to
          ;; reproduce one). This is the only sanctioned nanoTime->seed path.
          (let [seed   (System/nanoTime)
                opts   {:seed seed
                        :on-phase (fn [phase]
                                    (swap! app next-app-state :phase phase))}
                world' (-> (worldgen/generate (world/initial-world {}) opts)
                           (terms/played-by (settings/chosen-of :terms))
                           (assoc :game-id (str (random-uuid))))]       ; its saves go by that (sim.saves)
            (swap! app next-app-state :worldgen-done world'))
          (catch Throwable t
            (binding [*out* *err*]
              (println "[sim.app] worldgen failed:")
              (.printStackTrace t))
            (swap! app next-app-state :worldgen-failed t)))))))

(defn- free-tiles-near-center
  "[x y] of every cell one can stand on, no tree in it, in row-major order starting
   from map center, spiraling outward. Returns a (lazy) seq."
  [{:keys [grid] :as world}]
  (let [w  (long (:width grid))
        h  (long (:height grid))
        cx (quot w 2) cy (quot h 2)]
    (for [r (range (max w h))
          dy (range (- r) (inc r))
          dx (range (- r) (inc r))
          :let [x (+ cx dx) y (+ cy dy)]
          :when (and (= (max (Math/abs (long dx)) (Math/abs (long dy))) r)
                     (<= 0 x (dec w)) (<= 0 y (dec h))
                     (pathgrid/standable? world [x y]))]
      [x y])))

(def ^:const ^:private founders-salt 0xF0DE)

(defn seed-colony!
  "Place 3 GENERATED starter colonists on free tiles from map center,
   spiraling outward. Throws if fewer than 3 free tiles exist. A thin atom
   wrapper over the PURE world/seed-colony: it picks the tiles, then swaps in a
   colony generated from the game's seed. Each colonist is
   fully generated (name/gender/age/backstory/traits/skills); the same seed makes
   the same colony, not a global shuffle."
  []
  (let [grid  (:grid @world/world)
        tiles (vec (take 3 (distinct (free-tiles-near-center @world/world))))]
    (when (< (count tiles) 3)
      (throw (ex-info "seed-colony!: not enough free tiles"
                      {:grid-size [(:width grid) (:height grid)]
                       :found     (count tiles)})))
    (swap! world/world world/seed-colony (rng/for-game @world/world founders-salt) tiles)))

(defn- or-to-menu
  "(f), and true. If it fails: log to *err*, reset to a blank world, return to :main-menu, false."
  [f]
  (try
    (f)
    true
    (catch Throwable t
      (binding [*out* *err*]
        (println "[sim.app] the game could not begin; rolling back to main menu:")
        (.printStackTrace t))
      (keeping/end!)
      (reset! world/world (world/initial-world {}))
      (transition! :quit-to-menu)
      false)))

(defn- look-at-the-middle! [{:keys [grid]} tile-size]
  (ui/start-over! (* 0.5 (long (:width grid)) (long tile-size))
                  (* 0.5 (long (:height grid)) (long tile-size))))

(defn settle!
  "Install a generated world, seed pawns, and look at the middle of the map (where they are;
   `tile-size` world units to a cell). False if that went wrong. GL thread."
  [world' tile-size]
  (or-to-menu
   (fn []
     (reset! world/world world')
     (seed-colony!)
     (look-at-the-middle! world' tile-size))))

(defn- camera-on
  "`camera`, as a file has it, if one can look through it at a map of `w` by `h` world units, else nil."
  [camera w h]
  (when (map? camera)
    (let [{:keys [x y zoom]} camera
          within (fn [v least most] (-> (double v) (max (double least)) (min (double most))))]
      (when (every? #(and (number? %) (Double/isFinite (double %))) [x y zoom])
        {:x (within x (- (long w)) (* 2 (long w))) :y (within y (- (long h)) (* 2 (long h))) :zoom (within zoom ui/min-zoom ui/max-zoom)}))))

(defn not-opened!
  "The world of `save` was read and is no good after all, as `t` says: tell so, on the screen that is open."
  [{:keys [slot]} ^Throwable t]
  (binding [*out* *err*]
    (println "[sim.app]" slot "could not be opened:")
    (.printStackTrace t))
  (keeping/damaged! slot)
  (reset! world/world (world/initial-world {}))
  (swap! app next-app-state :worldgen-failed (ex-info (str (.getMessage t)) {:says save/damaged} t))
  nil)

(defn not-drawn!
  "What was to begin threw while it was drawn behind the loading screen, the world of `save` or a new one if that is nil: tell so
   there. The save is whole and stays, but it is not the one to go on with."
  [{:keys [slot]} ^Throwable t]
  (binding [*out* *err*]
    (println "[sim.app]" (or slot "the new world") "could not be drawn, in" (blame/in-words (blame/who t)) ":")
    (.printStackTrace t))
  (when slot (keeping/undrawn-save! slot))
  (reset! world/world (world/initial-world {}))
  (swap! app next-app-state :worldgen-failed
         (ex-info (str (.getMessage t))
                  {:says (if slot
                           "This colony cannot be drawn, so the game would stop at once. It is still saved, under Load. Continue will go on with another one."
                           "The new world cannot be drawn.")}
                  t))
  nil)

(defn settle-saved!
  "Install the world of `save`, just as it was, and look where the player looked. GL thread."
  [{:keys [grid] :as world'} {:keys [camera]} tile-size]
  (reset! world/world world')
  (look-at-the-middle! world' tile-size)
  (when-let [{:keys [x y zoom]} (camera-on camera (* (long (:width grid)) (long tile-size)) (* (long (:height grid)) (long tile-size)))]
    (ui/center-camera! x y zoom))
  true)

(defn begin!
  "Let the game of the world that has been settled begin: start clock (paused, at normal
   speed), swap to :play and matching input processor. From now on it is saved by itself (sim.keeping). GL thread."
  []
  (or-to-menu
   (fn []
     (keeping/begin! @world/world (get-in @app [:worldgen :save]))
     (clock/pause!)
     (clock/set-speed! 1.0)
     (clock/start!)
     (transition! :enter-play))))

(defn enter-play!
  "Settle a generated world and begin at once."
  [world' tile-size]
  (when (settle! world' tile-size) (begin!)))

(defn enter-pause-menu!
  "Open the pause-menu overlay. Captures the current paused? state so Resume
   can restore it; calls clock/pause! (idempotent if already paused)."
  []
  (let [was-paused? (clock/paused?*)]
    (clock/pause!)
    (transition! :enter-pause-menu was-paused?)))

(defn resume-from-pause-menu!
  "Close the pause-menu. If the clock was running before the menu opened,
   call clock/resume!; if it was already paused, leave it paused — the
   safety net that prevents the menu from silently un-pausing a manually
   paused game."
  []
  (let [was-paused? (get-in @app [:pause-menu :was-paused?])]
    (when-not was-paused?
      (clock/resume!))
    (transition! :resume-from-pause-menu)))

(defn quit-to-menu!
  "Return to main menu. Stops the clock (thread join), has the game saved if one was played, clears
   world, fully resets app state. Reachable from the pause menu's Quit to Menu button or
   from the worldgen screen's Back button on failure. `spare` is a slot that may not make room for the
   new save."
  ([] (quit-to-menu! nil))
  ([spare]
   (clock/stop!)
   (keeping/by-itself! @world/world spare)
   (keeping/end!)
   (reset! world/world (world/initial-world {}))
   (transition! :quit-to-menu)))

(defn open-save!
  "Go on with the game of `save`, an entry of sim.saves/all, or of the last one if that is nil. A game that is being played is left first, as if one
   quit it. The file is read on a future, behind the same screen as a new world is made, once all that was still to be
   written is written: it may be the very one, and only then is it known which the last one is. What goes wrong is
   said there."
  [save]
  (when (keeping/sitting) (quit-to-menu! (:slot save)))
  (let [[old _] (swap-vals! app next-app-state :open-save save)]
    (when (not= :running (get-in old [:worldgen :status]))
      (set-processor! :worldgen)
      (future
        (keeping/wait!)
        (let [last?                   (nil? save)
              {:keys [slot] :as save} (or save (keeping/to-continue))]
          (try
            (when-not save (throw (ex-info "Nothing is saved." {:says "Nothing is saved that could be opened."})))
            (when (and last? (:left? (keeping/trouble)))
              (throw (ex-info "Not saved." {:says "The colony you left could not be saved, so it cannot be opened again yet."})))
            (swap! app next-app-state :save-found save)
            (let [world' (save/open slot)]
              (swap! app next-app-state :worldgen-done world'))
            (catch Throwable t
              (binding [*out* *err*]
                (println "[sim.app]" slot "could not be opened:" (ex-message (or (ex-cause t) t))))
              (when (and slot (not (and last? (:left? (keeping/trouble))))) (keeping/damaged! slot))
              (swap! app next-app-state :worldgen-failed t))))))))

(defn quit-game!
  "Ask libGDX to exit. The window's dispose then runs (which stops the clock and has
   the game saved), main thread falls through to shutdown-agents, process exits."
  []
  (when-let [g Gdx/app] (.exit g)))
