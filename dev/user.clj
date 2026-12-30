(ns user
  "REPL convenience namespace. Loaded automatically when the :dev or :repl
   alias is active (because Clojure looks for `user.clj` on the classpath).

   Goal: minimum keystrokes to inspect and steer a running game from the
   REPL. Re-evaluate any `sim.*` namespace and the next tick uses the new
   code — that's the whole point of building in Clojure."
  (:require
   [clojure.inspector :as inspector]
   [clojure.pprint    :refer [pprint]]
   [clojure.repl      :refer [doc source dir]]
   [sim.elements  :as elements]
   [sim.weather   :as weather]
   [sim.world     :as world]
   [sim.app       :as app]
   [sim.calendar  :as calendar]
   [sim.clock :as clock]
   [sim.defs      :as defs]
   [sim.reservation :as reservation]
   [places.places :as ruins]
   [sim.zone      :as zone]
   [sim.simulation :as simulation]
   [sim.pathfinding :as pathfinding]
   [sim.render    :as render]
   [sim.render.gdx :as gdx]
   [sim.art.forge :as forge]
   [sim.render.people :as people]
   [sim.render.snapshot :as snapshot]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.ui-state  :as ui]
   [sim.ui.scene  :as scene]
   [sim.ui.systems]
   [sim.tile      :as tile]
   [sim.entity    :as entity]
   [sim.events    :as events]
   [sim.job       :as job]
   [sim.mod-check :as mod-check]
   [sim.mod-start :as mod-start]
   [sim.reload    :as reload]
   [sim.log       :as slog]
   [sim.save      :as save]
   [sim.worldgen  :as worldgen]
   [gridnoise.noise :as noise]
   [gridnoise.grid  :as ngrid]
   [gridnoise.image :as nimage]))

(defn start! [] (clock/start!))   ; spawns the engine thread (boots PAUSED)
(defn stop!  [] (clock/stop!))

;; Pause control — the loop boots paused, so `(resume!)` is what actually
;; gets ticks flowing after `(start!)`. The in-window pause button and the
;; space key call the same toggle.
(defn pause!  [] (clock/pause!))
(defn resume! [] (clock/resume!))
(defn toggle-pause! [] (clock/toggle-pause!))

(defn status
  "Print engine + world state at a glance: loop liveness, pause state, tick,
   and entity counts. Handy when you're heads-down in the REPL and can't see
   the window's HUD. (Defined before go! so the cold-start compile resolves
   it — source order matters on the first load.)"
  []
  (let [w @world/world]
    (println (format "loop:%s  paused:%s  speed:%dx  tick:%d  pawns:%d  items:%d  log:%d"
                     (if (clock/running?*) "running" "stopped")
                     (boolean (clock/paused?*))
                     (long (clock/speed*))
                     (long (:clock w))
                     (count (entity/pawns w))
                     (count (filter :pos (entity/items w)))
                     (count (:log w)))))
  nil)

;; Speed control: 1.0/2.0/3.0 = the 1x/2x/3x buttons (the top-right cluster and
;; the 1/2/3 keys hit the same clock fns). Selecting a speed resumes, matching
;; the in-window widget. Defined after status so the cold-start compile resolves
;; the (status) echo.
(defn speed! [n] (clock/set-speed! n) (clock/resume!) (status))

(defn go!
  "Start the SIM running: bring the clock up (idempotent) and resume ticking,
   then print status. The window is already open (it owns the main thread and
   launches with the process), so this no longer touches the window."
  []
  (clock/start!)
  (clock/resume!)
  (status)
  :go)

(defn halt!
  "Stop the SIM clock (pawns/jobs/needs freeze). The window stays open and
   keeps rendering. Use (quit!) to actually close the window / exit."
  []
  (clock/stop!)
  :halted)

(defn restart!
  "Respin the loop with freshly-loaded code, leaving the window OPEN. Use
   after editing run-loop! / drain-ticks / the tick rate — a live loop won't
   pick those up on its own, because the running thread is executing the old
   compiled loop body and only re-resolves run-loop! when start! spawns it
   anew. (Layers, commands, and the HUD hot-reload without this.)"
  []
  (clock/stop!)
  (clock/start!)
  (clock/resume!)
  (status)
  :restarted)

(defn quit!
  "Close the libGDX window, which ends the process (window-life = process-life
   under the unified main-thread model)."
  [] (gdx/stop!))

(defn camera
  "Current camera view-state {:x :y :zoom}."
  [] (ui/camera))

(defn look-at!
  "Center the camera on tile [tx ty] (tile coords, not pixels).
   Reads the live grid height to do the Y-flip. Uses gdx/tile-size as the
   single source of truth for pixels-per-tile."
  [tx ty]
  (let [ts gdx/tile-size
        h  (long (:height (:grid @world/world)))]
    (ui/center-camera! (* tx ts 1.0) (* (- h ty) ts 1.0))))

(defn places
  "What was here before the colony and has not been found yet: {script [x y w h]}. No peeking."
  []
  (into {} (map (juxt :script :place)) (:triggers @world/world)))

(defn show-place!
  "Center the camera on the place whose trigger has `script`: (show-place! :vault-near)."
  [script]
  (if-let [[x y w h] ((places) script)]
    (look-at! (+ (long x) (quot (long w) 2)) (+ (long y) (quot (long h) 2)))
    (keys (places))))

(defn put-ruin!
  "Put ruin `id` (places.edn) with its top left corner on [x y], whatever is there:
   (put-ruin! :old-house [84 76])."
  [id [x y]]
  (let [size (long (first (:sides (defs/entry :place id))))]
    (swap! world/world ruins/put-ruin id [x y size size] (rand-int 1000000))
    id))

(defn zoom!
  "Set zoom directly. <1 zooms in, >1 zooms out."
  [z]
  (swap! ui/ui-state assoc-in [:camera :zoom] (double z)))

(defn debug!
  "Toggle the debug overlay (pathfinding routes; more later). Same flag the
   backtick key flips in-window. Returns the new on/off state."
  []
  (let [on? (ui/toggle-debug!)]
    (println (str "debug overlay " (if on? "ON" "OFF")))
    on?))

(defn snapshot
  "Return the live world value. Use this from the REPL — pprint it, drill
   in with get-in, hand it to clojure.inspector/inspect-tree, whatever."
  [] @world/world)

(defn snap!
  "Rasterize the live world to a PNG via the headless software renderer (no GL,
   no window) and return the path. A second pure VIEW of the world, for eyeballing
   sim state outside the GL loop. (name) writes `.snapshots/<name>.png`; or pass a
   full path. opts pass through to snapshot/render-image (e.g. {:tile-px 24})."
  ([] (snap! "world"))
  ([name] (snap! name {}))
  ([name opts]
   (let [path (if (re-find #"[/.]" (str name))
                (str name)
                (str ".snapshots/" name ".png"))
         out  (snapshot/write-png! @world/world path opts)]
     (println "snapshot:" out)
     out)))

(defn ui-rects
  "Where every pane lies in a window of `vw` x `vh` units, as the {:rect :label :fill} that
   snapshot draws. It shows without a window how the interface is laid out. `opts` is view state
   to go by, like {:open :work}."
  ([vw vh] (ui-rects vw vh {}))
  ([vw vh opts]
   (let [frame {:screen :play :room [vw vh] :tile-size gdx/tile-size :world @world/world
                :ui (merge (ui/standing) opts) :wall-ms 0}]
     (for [{:keys [id rect]} (scene/look frame)
           :let [[x y w h] rect]]
       {:rect [x (- (long vh) (long y) (long h)) w h] :label (str id) :fill [0.20 0.21 0.23 0.92]}))))

(defn snap-ui!
  "Snapshot the world with the place of every pane over it. Uses the
   snapshot IMAGE dims as the viewport, because the snapshot is GRID-sized, not
   viewport-sized: passing live Gdx dims would silently put half of them off
   the image and read as a broken layout."
  ([] (snap-ui! "ui"))
  ([name] (snap-ui! name {}))
  ([name opts]
   (let [w      @world/world
         tile-px (:tile-px opts snapshot/default-tile-px)
         vw     (* (long (get-in w [:grid :width])) (long tile-px))
         vh     (* (long (get-in w [:grid :height])) (long tile-px))]
     (snap! name (assoc opts :tile-px tile-px :ui-rects (ui-rects vw vh opts))))))

(defn reset-world!
  ([] (world/reset-world! {}))
  ([opts] (world/reset-world! opts)))

(defn generate-world!
  "Reset to a freshly GENERATED world (terrain + trees + haulable items) and
   print status. Pass {:seed n :width w :height h} to vary it.
     (generate-world! {:seed 42})  ;; then (spawn-pawn! ...) (go!)"
  ([] (generate-world! {}))
  ([opts]
   (world/reset-world! (assoc opts :generate? true))
   (status)
   :generated))

(defn spawn-pawn!
  ([pos] (world/spawn-pawn! pos))
  ([name pos] (world/spawn-pawn! name pos)))

(defn tick!
  "Manually step the simulation N ticks. Useful when the loop is stopped
   and you want to advance deterministically."
  ([] (tick! 1))
  ([n]
   (dotimes [_ n] (swap! world/world simulation/tick))
   (:clock @world/world)))

(defn set-clock!
  "Set the world's tick counter directly. The blunt instrument behind
   time-of-day!; also handy for jumping a storyteller pacing window."
  [ticks]
  (swap! world/world assoc :clock (long ticks))
  (:clock @world/world))

(defn time-of-day!
  "Scrub the ambient day/night cycle to day-fraction `f` (0.0 = midnight, 0.5 =
   midday) by moving the clock, keeping the day number. Without this, tuning the
   tint curve would mean waiting out a 16-minute in-game day."
  [f]
  (let [t (calendar/tick-of (calendar/day @world/world) (* 24.0 (mod (double f) 1.0)))
        t (if (neg? t) (+ t calendar/ticks-per-day) t)]   ; the first day only begins at 06:00
    (set-clock! t)
    (println (format "clock %d  day %d  hour %d  fraction %.3f"
                     t (calendar/day @world/world) (calendar/hour @world/world)
                     (calendar/day-fraction @world/world)))
    t))

(defn recache!
  "Throw away the baked terrain texture so the next frame re-renders it. The
   terrain FBO keys on grid IDENTITY, which never changes when you only retune
   CONTENT (a terrain :color, :mottle?, :blend-priority, a :clutter table), so
   this is the manual nudge for a pure-visual retune."
  []
  (terrain-cache/invalidate!)
  :recached)

(defn reload-defs!
  "Reload game CONTENT (terrain/material/need defs) from resources/defs/*.edn
   without reloading any namespace: edit an EDN file, call this, and the next
   tick/render uses the new values (the registry atom's identity is stable).
   Also invalidates the baked terrain texture, since the bake reads terrain
   content (color/jitter/blend/clutter) but is keyed on grid identity alone.
   Returns the categories loaded."
  []
  (let [cats (keys (defs/load!))]
    (terrain-cache/invalidate!)
    (people/refresh!)
    cats))

(defn save-game!
  ([] (save/save! @world/world))
  ([slot] (save/save! @world/world slot)))

(defn load-game!
  ([] (reset! world/world (save/load!)))
  ([slot] (reset! world/world (save/load! slot))))

(defn inspect
  "Open a Swing tree inspector on the world. Aaron Santos's killer move."
  []
  (inspector/inspect-tree @world/world))

(defn show-path
  "Print the current world with `path` overlaid. Marks the start as 'S',
   the goal as 'G', and intermediate tiles as '*'. Pawns still draw on top."
  [path]
  (let [path-vec  (vec path)
        overlay   (into {}
                        (map-indexed
                         (fn [i pos]
                           [pos (cond
                                  (zero? i)                       \S
                                  (= i (dec (count path-vec)))    \G
                                  :else                           \*)]))
                        path-vec)]
    (render/draw-with-overlay! @world/world overlay)))

(defn path-between
  "Convenience: pathfind from `start` to `goal` in the live world and
   visualize it. Returns the path."
  [start goal]
  (let [p (pathfinding/find-path @world/world start goal)]
    (if p
      (do (show-path p) p)
      (do (println "No path from" start "to" goal) nil))))

(defn assign-go-to!
  "Give pawn-id a go-to job targeting [x y]. Replaces any existing job."
  [pawn-id target]
  (swap! world/world job/assign pawn-id (job/go-to target) job/forced-by-player)
  :assigned)

(defn pawn-jobs
  "Map of pawn-id -> current job. Handy for inspection."
  []
  (into {}
        (keep (fn [p] (when (:job p) [(:id p) (:job p)])))
        (entity/pawns @world/world)))

(defn spawn-item!
  "Drop a new item of thing-def `def-id` on the ground at [x y]. `def-id` is the
   item thing-def id (== material keyword for the 1:1 content: :wood/:food/:berries/:stone).
   Returns the item."
  [def-id pos]
  ;; make-item is id-less (mint-at-add); recover the minted id atomically from
  ;; the swapped-in world, matching world/spawn-pawn!.
  (let [w' (swap! world/world entity/add-entity (entity/make-item def-id pos))]
    (get-in w' [:entities (dec (long (:next-entity-id w')))])))

(defn weather!
  "Let the weather turn to `kind`, a key of weather.edn (:rain, :fog, :heavy-snow, :rainy-storm ...). It stays for as
   long as it would by itself, or for `ticks`. Without a kind: what the weather is, and what may come next."
  ([] {:now (:weather @world/world) :next (weather/odds @world/world)})
  ([kind] (weather! kind nil))
  ([kind ticks] (:weather (swap! world/world weather/put-on kind {:lasts ticks}))))

(defn incident!
  "Let incident `id` of incidents.edn happen now: :heat-wave, :cold-snap, :flashstorm ... A danger comes
   `times` the size it has at this difficulty."
  ([id] (incident! id 1.0))
  ([id times]
   (swap! world/world events/enqueue (events/event :incident {:incident id :times times}))
   id))

(defn pour!
  "Pour elements on the cell under the mouse and those within `radius` of it: {:flame 1.0} lights it,
   {:warmth -500 :wet 300} is a frost bomb, {:wet 1000} a bucket. See sim.elements."
  ([amounts] (pour! amounts 0))
  ([amounts radius]
   (if-let [cell (ui/hover)]
     (do (swap! world/world #(elements/pour % (elements/round % cell radius) amounts)) cell)
     "Rest the mouse on the map first.")))

(defn fire! "Set what is under the mouse on fire." [] (pour! {:flame 1.0}))

(defn spawn-flora!
  "Plant flora of thing-def `def-id` (:tree, :berry-bush, ...) at [x y], mature by
   default. The scene-building twin of spawn-item!, for eyeballing the depth sort
   against taller-than-one-tile art. Returns the entity."
  ([def-id pos] (spawn-flora! def-id pos 1.0))
  ([def-id pos growth]
   (let [w' (swap! world/world entity/add-entity (entity/make-flora def-id pos growth))]
     (get-in w' [:entities (dec (long (:next-entity-id w')))]))))

(defn items-on-map
  "All items currently on the ground (not carried)."
  []
  (filter :pos (entity/items @world/world)))

(defn assign-haul!
  "Give `pawn-id` a haul job: pick up `item-id` and bring it to `destination`."
  [pawn-id item-id destination]
  (swap! world/world job/assign pawn-id (job/haul item-id destination) job/forced-by-player)
  :assigned)

(defn zone!
  "Designate a stockpile zone over the inclusive rectangle [x0 y0]..[x1 y1]
   (in-bounds/passable/unzoned cells only). The REPL twin of dragging it out in
   the window. Returns the zone count."
  [a b]
  (swap! world/world zone/add-stockpile a b)
  (count (zone/zones @world/world)))

(defn farm!
  "Lay out a growing zone over the inclusive rectangle and have it sown with `crop` (a plant
   thing-def), whether the colony has learned how or not. Returns the zone id."
  ([a b] (farm! a b :potato-plant))
  ([a b crop]
   (swap! world/world update-in [:research :done] (fnil conj #{}) :planting)
   (let [[w id] (zone/paint @world/world :growing a b :props {:crop crop})]
     (reset! world/world w)
     id)))

;; ---------------------------------------------------------------------------
;; Writing a mod
;; ---------------------------------------------------------------------------

(defn new-mod!
  "Begin a new mod called `mod-name`, and load it: (new-mod! \"Drum\"). Returns its folder."
  [mod-name]
  (let [dir (mod-start/make! mod-name)]
    (reload/from-afar!)
    (str dir)))

(defn reload-mods!
  "Load all mods again while the game runs, as F8 does. {:names of all there are}, or {:out [{:name :why} ...]} if one has a fault
   and all is as it was."
  []
  (select-keys (reload/from-afar!) [:names :out :ms]))

(defn check-mods!
  "Play the colony that is open, or a new one, `days` on, three times and beside the game: does the same come of it each time, also if
   it is saved and opened on the way? A few seconds a day for a small colony. Prints what it found."
  ([] (check-mods! 1))
  ([days]
   (let [colony? (seq (entity/colonists @world/world))
         found   (mod-check/differs (if colony? @world/world (mod-check/a-colony)) (long (* 30000 (double days))))]
     (println (if found (:says found) (str "The same each time, over " days (if (= 1 days) " day." " days."))))
     (doseq [line (mod-check/suspects)] (println "By chance or by the wall clock?" line))
     (nil? found))))

(defn clear-zones!
  "Remove all zones (dev convenience; the pair of `zone!`)."
  []
  (swap! world/world assoc :zones [])
  :cleared)

(defn zones
  "The zones in the live world."
  []
  (zone/zones @world/world))

(defn claims
  "Print the live reservations: each claimed target id -> its claimant pawn id.
   Derived on the fly from pawns' active jobs (sim.reservation) — nothing is
   stored, so this is always current."
  []
  (let [w       @world/world
        targets (->> (entity/pawns w)
                     (mapcat (comp reservation/reserved-targets :job))
                     distinct)]
    (if (empty? targets)
      (println "no active claims")
      (doseq [t targets]
        (println t "->" (reservation/claimant w t)))))
  nil)

;; ---------------------------------------------------------------------------
;; Debug log access.
;; The log lives at (:log @world/world) and is appended pure-ly by sim code.
;; ---------------------------------------------------------------------------

(defn log
  "All log entries in the live world (oldest first)."
  []
  (slog/entries @world/world))

(defn recent-log
  "Last `n` log entries (default 20). Use `(pprint (recent-log))` for nice
   formatting, or just `(recent-log)` for a raw vector."
  ([] (recent-log 20))
  ([n] (slog/recent @world/world n)))

(defn log-of
  "Log entries with `:type` matching `t` (keyword or set of keywords).
   Examples: (log-of :job/pickup), (log-of #{:job/complete :job/failed})."
  [t]
  (slog/of-type @world/world t))

(defn log-for-pawn
  "All log entries involving `pawn-id`."
  [pawn-id]
  (slog/for-pawn @world/world pawn-id))

(defn log-since
  "Entries since `tick` (inclusive). Handy after `(let [t (:clock (snapshot))])`
   ... do thing ... `(log-since t)`."
  [tick]
  (slog/since @world/world tick))

(defn clear-log!
  "Empty the log. Useful before reproducing a bug."
  []
  (swap! world/world slog/clear)
  :cleared)

;; ---------------------------------------------------------------------------
;; Screen transitions — match the in-window buttons so REPL flow mirrors UX.
;; ---------------------------------------------------------------------------

(defn menu!
  "Return to the main menu (clock stopped, world cleared). Equivalent to the
   pause-menu's 'Quit to Menu' button, but callable from any screen."
  []
  (app/quit-to-menu!)
  :main-menu)

(defn new-colony!
  "Kick off async worldgen → :play, just like clicking New Colony in the
   in-window menu. Useful when you want a fresh map in the REPL without
   reaching for the mouse."
  []
  (app/enter-worldgen!)
  :worldgenning)

(comment
  ;; Typical session in the REPL with screens:
  (new-colony!)        ;; worldgen → :play, three random starter pawns
  (resume!)            ;; clock comes up paused; this starts the ticks
  (status)             ;; loop/paused/tick/counts at a glance
  (tick! 100)          ;; manual step (works whether the loop runs or not)
  (pause!) (resume!)   ;; or click the in-window pause button / press Space
  (menu!)              ;; back to the main menu

  ;; Lower-level escape hatches still work for direct-poke development:
  (reset-world!)
  (spawn-pawn! "Dave" [3 3])
  (go!)                ;; bypasses the menu — clock straight up, no worldgen
  (save-game! "before-experiment")
  ;; …make changes, then: (require 'user :reload-all)…
  (load-game! "before-experiment")
  (stop!))

(defn art!
  "Rebuild graphics/*.png from the drawing code, run the automatic review, and write
   the review sheet to .snapshots/art-sheet.png. Colonists recompose right away; the
   PNGs are read when the window opens. See the `art` skill."
  []
  (forge/build!)
  (people/refresh!)
  {:sheet (forge/sheet! ".snapshots/art-sheet.png") :problems (forge/problems)})
