(ns sim.save
  "A world in a file, by Nippy: the data that runs the game is the save. Nothing is translated, and
   nothing of it has to be described.

   The price is that a save is as old as the code that wrote it. So a file says of which :version it
   is, and there are two ways to read one. `open` is for the player: a colony comes back whole, or
   what it throws says in a sentence for them why not (:says in its data). `load!` is for scripts and the REPL,
   and makes of an old one what it can.

   What is derived is left out, on every map of the game, and made again on loading. A system that
   the save has nothing of starts as in a new world (sim.systems/with-state). Things that the game no longer
   knows are taken out (sim.gone).

   A file is written beside its place and then put there in one go, so that whatever happens in the middle
   of it, there is the old one or the new one and never a half. Which files there are, and when they are
   written, is the business of sim.saves and sim.keeping."
  (:require
   [sim.entity     :as entity]
   [sim.gone       :as gone]
   [sim.maps       :as maps]
   [sim.mods       :as mods]
   [sim.research   :as research]
   [sim.roof       :as roof]
   [sim.schedule   :as schedule]
   [sim.systems    :as systems]
   [taoensso.nippy :as nippy])
  (:import
   (java.io File FileOutputStream)
   (java.nio.file CopyOption Files StandardCopyOption)
   (java.util.zip CRC32)))

(set! *warn-on-reflection* true)

(def ^:const version
  "Raised by one, by hand, whenever a colony of before could not go on in the game of now: when a key of the
   world gets another meaning or another shape. sim.save-test holds the keys that belong to it."
  1)

(def ^:dynamic *save-dir*
  "The folder. -Dsim.saves=... names another one, for whatever plays the game without being the player."
  (or (System/getProperty "sim.saves") "saves"))

(defn plain?
  "Can `s` be the name of a file, and of nothing but a file in the folder it is put in? What is read from a save may
   have been written by anybody."
  [s]
  (and (string? s) (boolean (re-matches #"[A-Za-z0-9 _-][A-Za-z0-9 ._-]{0,199}" s))))

(defn path
  "The file of a slot, which is always one in the folder."
  ^String [slot]
  (when-not (plain? slot) (throw (ex-info "This is no name for a save." {:slot slot})))
  (str *save-dir* "/" slot ".npy"))

(defn put!
  "Write `bytes` to `file` in one go: first beside it, and then into its place."
  [^String file ^bytes bytes]
  (let [there (File. file)
        part  (File. (str file ".part"))]
    (some-> (.getParentFile there) .mkdirs)
    (with-open [out (FileOutputStream. part)]
      (.write out bytes)
      (.force (.getChannel out) true))
    (Files/move (.toPath part) (.toPath there)
                (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))
    file))

;; ---------------------------------------------------------------------------
;; Writing
;; ---------------------------------------------------------------------------

(defn- bare
  "`world` without what is derived, on any of its maps."
  [world]
  (cond-> (reduce dissoc world (:derived maps/of-core))
    (:elsewhere world) (update :elsewhere update-vals bare)))

(defn- sum
  "A number that is another one when anything in `frozen` or the version is."
  [version ^bytes frozen]
  (.getValue (doto (CRC32.) (.update frozen) (.update (.getBytes (str version))))))

(defn sealed
  "What a file holds for a `world` of `version`. A single wrong bit in a packed world may well be unpacked to another
   world without a complaint, so there is a sum to hold it against."
  [version world]
  (let [frozen (nippy/freeze world)]
    {:version version :sum (sum version frozen) :frozen frozen}))

(defn save!
  "Write `world` to the file of `slot`, \"autosave\" if none is named. Returns the slot."
  ([world] (save! world "autosave"))
  ([world slot]
   (put! (path slot) (nippy/freeze (sealed version (bare world))))
   slot))

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(defn- indexed [world] (-> world schedule/reindex entity/reindex-kinds))

(defn- whole
  "`world` as it was before it was `bare`, by the names of now (sim.renames), with what is new since then, and without what
   is gone (sim.gone)."
  [world]
  (let [world (mods/now-called world)
        world (cond-> (update (indexed world) :once #(or % #{}))       ; from before that was noted: it has had none
                (:elsewhere world) (update :elsewhere update-vals indexed))]
    (-> (reduce #(maps/on %1 %2 (comp gone/cleared systems/with-state)) world (maps/ids world))
        systems/caught-up
        mods/compared)))

(defn- a-world? [w]
  (and (map? w) (map? (:entities w)) (nat-int? (:clock w 0))
       (let [{:keys [width height tiles]} (when (map? (:grid w)) (:grid w))]
         (and (pos-int? width) (pos-int? height) (vector? tiles) (= (count tiles) (* (long width) (long height)))))
       (every? (fn [[id e]] (and (map? e) (= id (:id e)))) (:entities w))
       (or (nil? (:game-id w)) (plain? (:game-id w)))))       ;; the names of its saves begin with it

(defn- thawed
  "What is in the file of `slot`: {:version :world}. One from before there were versions is of version 0, and of one
   from a later version nobody knows how to read it: it has no :world. Throws if there is no world in it."
  [slot]
  (let [{v :version :keys [frozen] :as in} (nippy/thaw-from-file (path slot))
        no-world #(throw (ex-info % {:slot slot}))]
    (cond
      (and (int? v) (< (long version) (long v))) {:version v}
      (and v (not (and (int? v) (bytes? frozen) (= (:sum in) (sum v frozen))))) (no-world "This file is not as it was written.")
      :else (let [world (if v (nippy/thaw frozen) in)]
              (if (a-world? world) {:version (or v 0) :world world} (no-world "There is no world in this file."))))))

(def damaged "What the player reads of a file that cannot be read." "The file of this colony is damaged and cannot be opened.")

(def not-ready
  "What the player reads when the file is in order and something else is not: a slip in a mod, or in the game. Nobody
   is to throw a sound colony away for that."
  "The file of this colony is sound, but the game could not make it ready. A mod may be at fault.")

(defn- cannot [says cause] (ex-info says {:says says} cause))

(defn open
  "The world in the file of `slot`, for the player. Throws what has a sentence for them under :says in its data,
   if it is of another version or cannot be read."
  [slot]
  (when-not (.exists (File. (path slot)))
    (throw (cannot "This colony is not there any more." nil)))
  (let [{v :version :keys [world]} (try (thawed slot) (catch Throwable t (throw (cannot damaged t))))]
    (cond
      (< (long v) (long version))   (throw (cannot "This colony is from an older version of the game and cannot be opened." nil))
      (> (long v) (long version))   (throw (cannot "This colony is from a newer version of the game and cannot be opened." nil))
      :else (try (whole world) (catch Throwable t (throw (cannot not-ready t)))))))

(defn- before-research
  "Bring a colony from before research and sleep up to date: it already builds in stone,
   and its colonists' rest fell to nothing back when that meant nothing, so they start
   fresh instead of all dropping at once."
  [world]
  (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc-in [:needs :rest] 1.0))
          (assoc world :research (assoc research/empty-state :done #{:stonework}))
          (entity/pawns world)))

(defn load!
  "The world in the file of `slot`, whatever its version, for scripts and the REPL; the atom is not touched.
   What an old one has not got it gets, as well as can be. Throws if the file is missing or broken."
  ([] (load! "autosave"))
  ([slot]
   (let [{:keys [world]} (thawed slot)
         world (merge {:map-id 1 :next-map-id 2 :elsewhere {} :ground-seed (:rng-seed world 0)} world)
         world (cond-> world
                 (nil? (:next-entity-id world)) (assoc :next-entity-id (inc (entity/max-entity-id world)))
                 (nil? (:mine-cells world))     (assoc :mine-cells #{})
                 (nil? (:roof-grid world))      roof/ensure-grid
                 (nil? (:research world))       (-> indexed before-research))]
     (whole world))))
