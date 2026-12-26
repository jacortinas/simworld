(ns sim.save
  "Save/load via Nippy.

   The headline pitch of building this in Clojure: the data structure that
   runs the game is the save file. No DTOs, no schema definitions, no Unity
   ScriptableObject dance.

   Caveat the architecture notes flag: Nippy makes serialization easy; it
   does NOT make schema migration easy. When we add or rename keys on
   :entities or :grid, old saves will load with the old shape and the new
   code may not handle them. What a system is missing in an old save it gets fresh
   (sim.systems/with-state); the rest is brought up to date by hand in `load!`."
  (:require
   [sim.entity     :as entity]
   [sim.research   :as research]
   [sim.roof       :as roof]
   [sim.schedule   :as schedule]
   [sim.systems    :as systems]
   [taoensso.nippy :as nippy]))

(set! *warn-on-reflection* true)

(def ^:dynamic *save-dir* "saves")

(defn- ensure-dir! []
  (.mkdirs (java.io.File. ^String *save-dir*)))

(defn path
  "The file of a slot."
  ^String [slot]
  (str *save-dir* "/" slot ".npy"))

(defn save!
  "Freeze the world to saves/<slot>.npy. Default slot is 'autosave'.
   The :schedule bucket index, the :kinds id index and :item-cells are DERIVED state, stripped
   before freezing (smaller saves, no drift) and rebuilt on load via
   schedule/reindex and entity/reindex-kinds."
  ([world] (save! world "autosave"))
  ([world slot]
   (ensure-dir!)
   (nippy/freeze-to-file (path slot) (dissoc world :schedule :kinds :item-cells))
   slot))

(defn- before-research
  "Bring a colony from before research and sleep up to date: it already builds in stone,
   and its colonists' rest fell to nothing back when that meant nothing, so they start
   fresh instead of all dropping at once."
  [world]
  (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc-in [:needs :rest] 1.0))
          (assoc world :research (assoc research/empty-state :done #{:stonework}))
          (entity/pawns world)))

(defn load!
  "Thaw saves/<slot>.npy and rebuild the derived indexes (:schedule and :kinds).
   Returns the world value (does NOT touch the WORLD atom) and has NO side effect:
   the entity id counter now lives IN the world (:next-entity-id, mint-at-add), so
   it round-trips through the save like any plain key, no process-global atom to
   re-seed. An OLD save lacking the key gets it defaulted to
   (inc (max-entity-id world)) so the next mint cannot collide with a loaded id.
   Handles both new (stripped) saves and older saves lacking the derived indexes.
   Throws if the file is missing or corrupt."
  ([] (load! "autosave"))
  ([slot]
   (let [world (-> (nippy/thaw-from-file (path slot))
                   schedule/reindex
                   entity/reindex-kinds)]
     (cond-> world
       (nil? (:next-entity-id world))
       (assoc :next-entity-id (inc (entity/max-entity-id world)))
       ;; old saves predate the mining designation set; default it empty
       (nil? (:mine-cells world))
       (assoc :mine-cells #{})
       ;; old saves predate the roof grid; seed :thick over rock from the terrain
       (nil? (:roof-grid world))
       roof/ensure-grid
       ;; old saves predate research and sleep
       (nil? (:research world))
       before-research
       ;; and it predates any system it has nothing of
       true
       systems/with-state))))
