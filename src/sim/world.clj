(ns sim.world
  "The world atom plus initial-state constructor.

   Per the architecture notes: ONE atom, defonce'd so it survives REPL reloads.
   Sub-aspects (grid, entities, events, clock) are keys inside the same map so
   the renderer always sees a consistent snapshot via `@world`.

   When/if contention shows up, partition by *aspect* — never by entity."
  (:require
   [sim.entity   :as entity]
   [sim.first-names :as first-names]
   [sim.log      :as log]
   [sim.maps     :as maps]
   [sim.pawngen  :as pawngen]
   [sim.research :as research]
   [sim.rng      :as rng]
   [sim.roof     :as roof]
   [sim.schedule :as schedule]
   [sim.systems  :as systems]
   [sim.terms    :as terms]
   [sim.tile     :as tile]
   [sim.worldgen :as worldgen])
  (:import
   (java.util.concurrent.locks ReentrantLock)))

(set! *warn-on-reflection* true)

(defn initial-world
  "Build a fresh world map. Pure — does not touch the atom.

   The shape:
     {:clock     0          ; tick counter
      :grid      {...}      ; tiles + width/height (see sim.tile)
      :roof-grid {...}      ; per-cell overhead layer nil/:thin/:thick (see sim.roof)
      :entities  {id ent}   ; entities by id
      :schedule  {...}      ; derived tick-band bucket index (see sim.schedule)
      :kinds     {...}      ; derived per-kind id index (see sim.entity)
      :item-cells {...}     ; derived cell -> ids of the items lying there (see sim.entity)
      :zones     []         ; stockpile zones (see sim.zone)
      :events    []         ; pending events (consumed by sim each tick)
      :elsewhere {}         ; the other maps of the game (see sim.maps, and there whose each key is)
      :rng-seed    12345    ; the game's: its people and their story
      :ground-seed n}       ; the map's: the land, its weather and its fires (see sim.rng)
   and one key for each system that remembers something (sim.systems/with-state). `begun` is what there
   is already, and stays as it is."
  [{:keys [width height seed begun] :or {width 40 height 20 seed 12345}}]
  (let [grid (tile/make-grid width height :grass)]
    (systems/with-state
     (merge
      {:clock        0
       :map-id       1
       :next-map-id  2
       :elsewhere    {}
       :colony-name  "Colony"    ; settlement name; worldgen's name-pass re-christens it (seeded)
       :grid         grid
       :roof-grid    (roof/make-roof-grid width height)  ; per-cell overhead layer (see sim.roof); SAVED, authoritative
       :entities     {}
       :schedule     (schedule/empty-index)
       :kinds        (entity/empty-kinds)
       :item-cells   {}
       :zones        []          ; stockpile zones (see sim.zone); plain saved state
       :next-zone-id 1           ; monotonic zone-id counter
       :next-entity-id 1         ; monotonic entity-id counter (mint-at-add; see sim.entity)
       :mine-progress {}         ; cell -> mining work done on it so far
       :mine-cells   #{}         ; rock cells designated for mining (see sim.command/sim.job :mine)
       :roof-cells   #{}         ; cells the player forced a roof on (manual roof area; see sim.roof-plan)
       :no-roof-cells #{}        ; cells the player forbids roofing / tears down (no-roof area; see sim.roof-plan)
       :events       []
       :log          log/empty-log
       :rng-seed     seed
       :ground-seed  (rng/derive-seed seed rng/ground)
       :storyteller  {:def (:storyteller (terms/usual)) :since 0 :last-joined 0 :fired {} :recent []}  ; who tells the story, and what they remember (see sim.storyteller)
       :triggers     []           ; areas that set something off (see sim.trigger)
       :active-incidents []       ; lingering incidents, {:def :since :until} (cold snap etc.)
       :research     research/empty-state}  ; what the colony knows and is learning (see sim.research)
      begun))))

(defn another-map
  "PURE: a whole world with a fresh, empty map in view, the next of the game that `world` is: it has that
   game's part and counts ids from there. Made ready with sim.worldgen/generate it comes to the game by
   sim.maps/add. `opts` as for `initial-world`."
  [world opts]
  (initial-world (assoc opts :begun (assoc (maps/game-part world) :map-id (:next-map-id world 2)))))

;; ---------------------------------------------------------------------------
;; The atom. `defonce` is critical — it survives ns reloads, so we can
;; recompile sim.simulation while the game is running.
;; ---------------------------------------------------------------------------

(defonce world (atom (initial-world {})))

;; Fair: whoever waits is next. Without that the clock, which comes back at once, would always be first.
(defonce ^:private ^ReentrantLock turn (ReentrantLock. true))

(defn in-turn!
  "swap-vals! on the world for changes that take a while: every tick, and orders to many people. They wait
   for each other. With swap-vals! alone the shorter one always wins and the longer one is worked out again
   and again, for seconds at high speed. Small changes need no turn, and one of them in between only means
   that it is worked out once more."
  [f & args]
  (.lock ^ReentrantLock turn)
  (try (apply swap-vals! world f args)
       (finally (.unlock ^ReentrantLock turn))))

;; ---------------------------------------------------------------------------
;; Convenience mutators. Most code should swap! the world via sim.simulation;
;; these are for setup and REPL interactivity.
;; ---------------------------------------------------------------------------

(defn reset-world!
  "Reset the world atom. With {:generate? true}, run procedural generation
   (sim.worldgen/generate) over the fresh world; otherwise leave it
   empty-grass. opts also accepts :width :height :seed and worldgen tuning."
  ([] (reset-world! {}))
  ([opts]
   (let [w (initial-world opts)]
     (reset! world (if (:generate? opts)
                     (worldgen/generate w opts)
                     w)))))

(defn spawn-pawn!
  "Drop a new pawn into the live world at [x y]. The 1-arg default name is
   count-based (`pawn-N`), not random: distinct per spawn AND deterministic, so
   it never perturbs a same-seed run (was `(rand-int 1000)`)."
  ([pos] (spawn-pawn! (str "pawn-" (count (entity/pawns @world))) pos))
  ([name pos]
   ;; make-pawn is now id-less (mint-at-add); recover the minted id from the
   ;; swapped-in world atomically. (dec :next-entity-id) is the just-minted id
   ;; after a single add, so we never read-then-reset (which would race).
   (let [w' (swap! world entity/add-entity (entity/make-pawn name pos))]
     (get-in w' [:entities (dec (long (:next-entity-id w')))]))))

(defn spawn-generated-pawn!
  "Generate a colonist from rng `state` at `pos`, add it to the live world, and
   return [stamped-pawn state']. The deterministic colony-setup spawn: the caller
   seeds `state` from the game's seed and threads the returned state across
   the colony, so a whole colony is one reproducible stream. Contrast spawn-pawn!
   (an explicitly-named REPL/setup spawn that generates no traits/skills)."
  [state pos]
  (let [[p state'] (pawngen/pawn state pos)
        w'         (swap! world entity/add-entity p)]
    [(get-in w' [:entities (dec (long (:next-entity-id w')))]) state']))

(defn seed-colony
  "PURE: add one generated colonist per tile in `tiles` to `world`, from a single
   rng stream seeded by `seed` and threaded across them, so the same seed makes the
   same colony. Each brings the ideas their past gives them. Returns world'. sim.app/seed-colony! is the thin atom wrapper that
   picks the tiles and swaps this in (so the colony-generation LOGIC is headless-
   testable, not buried behind the GL enter-play flow)."
  [world seed tiles]
  (loop [w world, i 0, s (long seed)]
    (if (>= i (count tiles))
      w
      (let [[p s'] (pawngen/pawn s (nth tiles i) (first-names/taken w))
            [w p]  (entity/spawn w p)]
        (recur (research/bring-ideas w (:id p)) (inc i) (long s'))))))

(defn snapshot
  "Return the current world value. Equivalent to @world; named for clarity in
   the REPL."
  []
  @world)
