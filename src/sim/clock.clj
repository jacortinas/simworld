(ns sim.clock
  "The simulation clock — a fixed-timestep driver for `sim.simulation/tick`.

   This is NOT 'the game loop' in the textbook sense (input → update →
   render). It owns only the UPDATE step: it advances world-state at a fixed
   30 Hz. Input and rendering live on the libGDX thread (sim.render.gdx),
   which reads @world independently — both observe the same atomic snapshot,
   so no coordination is needed. The two threads together make up the
   conceptual game loop, split with the world atom as the hand-off.

   Two distinct axes, easy to conflate:
     - `running?*` is LIFECYCLE — does the clock thread exist? Flipped by
       start!/stop!, which spawn/join the thread (heavyweight, done rarely).
     - `paused?` is sim-TIME control — should the live clock advance ticks?
       Flipped by pause!/resume!/toggle-pause! (just an atom write, instant
       and safe to call from the GL thread on a UI click). Pausing freezes
       sim-time only; the render/input loop keeps running.

   The clock runs on a daemon thread spawned via `future`. `defonce` atoms
   hold both flags so REPL reloads don't lose track of a running clock."
  (:require
   [sim.blame      :as blame]
   [sim.keeping    :as keeping]
   [sim.letters    :as letters]
   [sim.light      :as light]
   [sim.save       :as save]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

(set! *warn-on-reflection* true)

(def ^:const tick-hz             30)
(def ^:const ^long tick-nanos    (long (/ 1e9 tick-hz)))

(defn world-ms
  "How long `world` has been running, in milliseconds at normal speed: its tick count and
   nothing else. Whatever moves IN the world is animated by this (flames, smoke,
   butterflies), so it stands still on pause and hurries at a higher speed, as people do.
   What belongs to the player's screen (a blinking alert) goes by the wall clock."
  ^long [world]
  (quot (* 1000 (long (:clock world 0))) (long tick-hz)))

;; The live clock's handle, {:alive? (atom bool) :done (promise)}, or nil when
;; stopped. Each thread owns its OWN :alive? flag: with one shared flag, a stop!
;; that timed out on a slow tick followed by a start! would flip the flag back on
;; and revive the old thread beside the new one.
(defonce ^:private clock-thread (atom nil))

;; What stopped the clock, when a tick threw, see `crash`; nil when all is well.
(defonce ^:private last-crash (atom nil))

;; Boots PAUSED: the clock thread comes up alive but idle, so the first
;; action is to press play. Nothing in the world moves until then.
(defonce ^:private paused? (atom true))

;; Speed is the THIRD time axis (after running? and paused?): a tick-rate
;; multiplier, RimWorld's 1x/2x/3x. Because the whole sim is denominated in
;; ticks (movement step-cost, needs decay, the schedule bands), one
;; multiplier scales everything uniformly. It changes only how often a tick
;; fires in WALL-CLOCK, never the tick SEQUENCE, so same-seed runs stay
;; bit-identical. Orthogonal to pause: un-pausing resumes at the last speed.
(defonce ^:private speed (atom 1.0))

(def ^:const ^long max-drain-nanos
  "Longest one drain may keep ticking before it gives up on catching up (50 ms).
   Generous enough to absorb a GC pause or one slow tick at 1x."
  50000000)

(defn one-tick!
  "One tick of the world in the atom, and what goes with it: the pause for a letter about a danger, and the save
   of a new day. The clock is who calls it; a test that wants so many ticks and no more calls it by hand."
  []
  (let [[before after] (world/in-turn! (fn [w] (light/ready! (simulation/tick w))))]
    (when (letters/halts? before after)
      (reset! paused? true))
    (keeping/new-tick! before after)))

(defn- drain-ticks
  "Apply simulation ticks until the accumulator is below one effective tick
   interval. `interval` is tick-nanos divided by the speed multiplier, so a
   faster speed crosses the threshold more often and drains more ticks per
   call. Returns the remaining accumulator, always less than one interval.

   Stops early when `go?` turns false (paused or stopped, checked every tick so
   the button acts within one tick) or after max-drain-nanos. A tick that brings a letter
   about a danger just ahead pauses the clock itself, as RimWorld does. The whole intervals
   still owed are then DROPPED: when ticks cost more than their interval the
   game runs slower than asked, instead of banking a debt it can never repay."
  ^long [^long acc ^long interval go?]
  (let [deadline (+ (System/nanoTime) (long max-drain-nanos))]
    (loop [acc acc]
      (if (and (>= acc interval)
               (go?)
               (neg? (- (System/nanoTime) deadline)))
        (do (one-tick!)
            (recur (- acc interval)))
        (rem acc interval)))))

(defn- run-loop!
  "The clock thread's body: runs until its own `alive?` flag turns false."
  [alive?]
  (let [go? (fn [] (and @alive? (not @paused?)))]
    (loop [prev    (System/nanoTime)
           sim-acc 0]
      (when @alive?
        (let [now      (System/nanoTime)
              elapsed  (- now prev)
              sim-acc' (if @paused?
                         sim-acc
                         (drain-ticks (+ sim-acc elapsed)
                                      (long (/ (double tick-nanos) (double @speed)))
                                      go?))]
          (Thread/sleep (if @paused? 10 1))    ; nothing to be on time for in a pause
          (recur now (long sim-acc')))))))

(defn- tell! [^Throwable e]
  (binding [*out* *err*]
    (println "[sim.clock] crashed:" (.getMessage e))
    (some->> (blame/who e) blame/in-words (println "[sim.clock] in"))
    (.printStackTrace e (java.io.PrintWriter. ^java.io.Writer *err* true))))

(defn- black-box!
  "Save the world a tick threw on, as crash-<tick>, for the crash to be played again: a tick
   is pure, so the atom still holds the last good world, and the next tick of that one throws
   the same. :file is nil if it could not be saved."
  [e]
  (let [world @world/world
        tick  (:clock world 0)
        file  (try (save/path (save/save! world (str "crash-" tick)))
                   (catch Throwable t
                     (binding [*out* *err*]
                       (println "[sim.clock] and the world could not be saved:" (str t)))
                     nil))]
    (when file
      (binding [*out* *err*] (println "[sim.clock] the world before it is in" file)))
    (reset! paused? true)
    (reset! last-crash {:tick tick :error (str e) :file file :who (blame/who e)})))

(defn start!
  "Start the simulation clock on a background thread. Idempotent: does nothing
   if already running."
  []
  (let [{:keys [alive? done] :as handle} {:alive? (atom true) :done (promise)}
        sitting (keeping/sitting)]
    (when (compare-and-set! clock-thread nil handle)
      (reset! last-crash nil)
      (future
        (try (run-loop! alive?)
             (catch Throwable e
               (tell! e)                       ; first, so that nothing below can hide it
               (keeping/crashed! sitting)
               ;; A clock that was stopped in its last tick may have no world any more: the one in
               ;; the atom is still its own only as long as the same game is sat at.
               (when (or @alive? (and sitting (identical? sitting (keeping/sitting)))) (black-box! e)))
             (finally
               ;; a crash leaves the clock stopped; a no-op if stop! already
               ;; cleared the handle (or a newer clock owns the slot)
               (compare-and-set! clock-thread handle nil)
               (deliver done true))))
      :started)))

(defn stop!
  "Signal the clock to stop and wait briefly for the thread to exit. A tick that
   outlasts the wait still finishes, but its thread can never tick again."
  []
  (when-let [{:keys [alive? done] :as handle} @clock-thread]
    (reset! alive? false)
    (deref done 1000 :timeout)
    (compare-and-set! clock-thread handle nil))
  :stopped)

(defn running?* []
  (some? @clock-thread))

(defn crash
  "What stopped the clock, as {:tick :error :file :who}, or nil: :tick is the last good one, :file
   where the world is as it was then (nil if it could not be saved), and :who whose code threw (sim.blame)."
  []
  @last-crash)

;; ---------------------------------------------------------------------------
;; Pause control. These only flip an atom — instant and thread-safe, so the
;; libGDX click handler / key handler can call them directly on the GL thread
;; without the blocking thread-join that stop! does.
;; ---------------------------------------------------------------------------

(defn pause!  [] (reset! paused? true)  :paused)
(defn resume! [] (reset! paused? false) :running)

(defn toggle-pause!
  "Flip paused state. Returns the new state (:paused or :running)."
  []
  (if (swap! paused? not) :paused :running))

(defn paused?* [] @paused?)

(defn standing?
  "Is there no new world to come by itself: paused, or not started?"
  []
  (or @paused? (nil? @clock-thread)))

;; ---------------------------------------------------------------------------
;; Speed control. set-speed! only sets the multiplier (orthogonal to pause);
;; the UI's "select a speed = un-pause" policy lives in the caller (it pairs
;; set-speed! with resume!), keeping this primitive single-purpose.
;; ---------------------------------------------------------------------------

(defn set-speed!
  "Set the tick-rate multiplier (e.g. 1.0, 2.0, 3.0). Clamped positive so the
   effective interval can never be zero or negative. Returns the new speed."
  [mult]
  (reset! speed (max 0.1 (double mult))))

(defn speed* [] @speed)
