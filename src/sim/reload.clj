(ns sim.reload
  "Mods loaded again while the game runs, so that whoever writes one has the game open beside it: change a file, press F8,
   and the colony goes on with it.

   It is as if the colony had been saved, the game started anew and the colony opened, only without any of that:
   sim.mods takes all mods out and loads them from their files, and the world goes through the same door as one from a file
   (sim.save/again). So what has another name now, what is gone and what is new since is put right by the same rules.

   ALL OF IT OR NOTHING. If a mod that was in the game has a fault now, if the world cannot be made ready, or if one of the
   next `trial` ticks throws, then all is as it was, and `said` has the reason. A tick is pure, so a trial leaves no trace.
   What only throws later stops the clock as ever; then the fault can be mended, F8 pressed, and time goes on.

   Meanwhile nobody may ask a mod for anything: the clock waits (world/alone!), and nothing is drawn, as this runs on the
   thread that draws. From any other thread, the REPL, call `from-afar!`."
  (:require
   [sim.app     :as app]
   [sim.blame   :as blame]
   [sim.clock   :as clock]
   [sim.keeping :as keeping]
   [sim.mods    :as mods]
   [sim.plug    :as plug]
   [sim.render.ahead         :as ahead]
   [sim.render.people        :as people]
   [sim.render.sprites       :as sprites]
   [sim.render.terrain-cache :as terrain-cache]
   [sim.save       :as save]
   [sim.simulation :as simulation]
   [sim.tools      :as tools]
   [sim.ui-state   :as ui]
   [sim.ui.scene   :as scene]
   [sim.world      :as world])
  (:import
   (com.badlogic.gdx Gdx)))

(set! *warn-on-reflection* true)

(def ^:const ^:private trial "Ticks: one round of all that is looked at by turns on the rare band." 125)

(defonce ^:private last-said (atom nil))

(defn said
  "What came of the last time, until the player has read it: {:names [...], the mods there are now, or nil if all is as it was;
   :out [{:name :why} ...], what has a fault; :ms how long it took, :at when, in ms of the wall clock}."
  []
  @last-said)

(defn read! "The player has read it." [] (reset! last-said nil))

(defn- playing? [] (or (contains? #{:play :pause-menu} (app/current-screen)) (clock/running?*)))

(defn- tried
  "`world` with the mods there are now. Throws if it cannot be made ready or does not get through the trial."
  [world]
  (let [ready (save/again world)]
    (nth (iterate simulation/tick ready) trial)
    ready))

(defn- why
  "What `t` says, thrown by the world with the new mods, and whose fault it is."
  [t]
  (let [who (blame/who t)]
    {:name (or (some-> who :owner mods/whose) "The game")
     :why  (str (or (ex-message t) t) (when who (str ", in " (blame/in-words who))))}))

(defn- mods-and-world!
  "Both anew, or neither: what `said` has of it."
  []
  (let [{:keys [names undo!] :as got} (mods/again!)]
    (if (or (nil? names) (not (playing?)))
      (dissoc got :undo!)
      (try (reset! world/world (tried @world/world))
           (dissoc got :undo!)
           (catch Throwable t
             (let [out (why t)] (undo!) {:out [out]}))))))

(defn- picture-again!
  "Whatever was drawn, or worked out for drawing, by what the mods were before."
  []
  (sprites/again!)
  (terrain-cache/invalidate!)
  (people/refresh!)
  (ahead/forget!)
  (scene/stale!)
  (when-not (tools/tool (ui/mode)) (ui/set-mode! :select)))

(defn- time-again!
  "A tick had thrown, and what comes now gets through some: the clock can go on, once the player says so."
  []
  (when (clock/crash)
    (keeping/mended!)
    (clock/pause!)
    (clock/start!)))

(defn now!
  "Load all mods again, and have the colony go on with them. What came of it, as in `said`. On the thread that draws, or
   where there is no window."
  []
  (if (= :worldgen (app/current-screen))
    {:out [{:name "Not now" :why "a colony is being made ready"}]}
    (let [began  (System/nanoTime)
          layers (filter (fn [{:keys [owner dispose!]}] (and dispose! (mods/whose owner))) (plug/entries :layer))
          got    (world/alone! mods-and-world!)]
      (when (:names got)
        (run! #((:dispose! %)) layers)
        (picture-again!)
        (time-again!)
        (mods/read!))
      (reset! last-said (assoc got :at (System/currentTimeMillis) :ms (quot (- (System/nanoTime) began) 1000000))))))

(defn from-afar!
  "`now!`, asked for on another thread than the one that draws."
  []
  (if-let [app Gdx/app]
    (let [got (promise)]
      (.postRunnable app #(deliver got (try (now!) (catch Throwable t t))))
      (let [it (deref got 60000 {:out [{:name "The game" :why "the window did not answer within a minute"}]})]
        (if (instance? Throwable it) (throw it) it)))
    (now!)))
