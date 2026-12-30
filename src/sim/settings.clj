(ns sim.settings
  "What the player has chosen for themselves and not for a colony: how large the interface is,
   in which scale temperatures are written (sim.temperature), the terms they last chose to play
   by, to be offered again for the next colony (sim.terms, which knows what of them there still is),
   and whose word is to hold where mods disagree (sim.mods).
   Kept between runs in a small EDN file beside the saves, never in the world, so it is the
   same in every game and no save knows of it.

   A file that is missing, broken or holds something odd counts as nothing chosen."
  (:require
   [clojure.edn     :as edn]
   [clojure.java.io :as io])
  (:import
   (java.io File)))

(set! *warn-on-reflection* true)

(def ^:dynamic *path* "Where they are kept." "settings.edn")

(def ^:private at-first {:size :auto :scale :fahrenheit :terms nil :mods {} :trusted #{}})

(defonce ^:private chosen (atom at-first))

(defn chosen-of
  "The value of setting `k`."
  [k]
  (get @chosen k))

(defn- sound
  "What of `m` can be used."
  [m]
  (let [{:keys [size scale terms mods trusted]} (when (map? m) m)]
    (cond-> at-first
      (or (= :auto size) (and (int? size) (<= 50 (long size) 400))) (assoc :size size)
      (#{:fahrenheit :celsius} scale) (assoc :scale scale)
      (map? terms) (assoc :terms terms)
      (and (map? mods) (every? vector? (keys mods))) (assoc :mods mods)
      (and (set? trusted) (every? string? trusted)) (assoc :trusted trusted))))

(defn load!
  "Read the settings of the last run."
  []
  (reset! chosen (try (sound (edn/read-string (slurp (io/file *path*))))
                      (catch Exception _ at-first))))

(defn choose!
  "Set `k` to `v` and write it down. A disk that cannot be written to costs the player the
   setting in the next run, and nothing in this one."
  [k v]
  (let [now (swap! chosen assoc k v)]
    (try (spit ^File (io/file *path*) (str (pr-str now) "\n"))
         (catch java.io.IOException e
           (binding [*out* *err*]
             (println "[sim.settings] could not be kept:" (.getMessage e)))))
    now))
