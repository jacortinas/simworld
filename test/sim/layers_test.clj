(ns sim.layers-test
  "Which part of the game may stand on which. Nobody requires what is above them: a system can be left
   out, or rewritten, and nothing under it will notice.

   Anybody may ask what is at or below their own layer a question. To make a system do something one
   announces what happened (sim.events); who writes what of a person is in sim.person."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing]]))

(def ^:private layers
  "From the bottom up. What is not named is a feature, or the shell if it draws."
  '[[:kernel      plug defs rng curve calendar log text differs derived field schedule store events keys temperature settings]
    [:world       tile roof entity zone maps world reservation tick-delta damage elements letters record record.hands holdings
                  terms danger rhythm cargo look person]
    [:space       pathgrid regions rooms fog gloom light roof-support roof-plan pathfinding distance movement door trigger]
    [:people      health stats skill mood rest pawngen research food]
    [:runtime     job mental think ai simulation formation]
    [:environment weather heat wet snow fire flora traffic]
    [:features]
    [:shell       command actions orders choosing tools inspect detail doing people alerts under-way save saves keeping clock app
                  input core ui-state render screens]])

;; What requires something above it today, and why. It may get less, and never more: whoever adds a line
;; has built something that cannot be left out.
(def ^:private exceptions
  '{;; the ops of a tick are one closed list, and some of them are about mood and roofs
    sim.tick-delta #{sim.mood sim.roof-support}
    ;; puts a new world together, and has the lists of all systems loaded
    sim.world      #{sim.first-names sim.pawngen sim.research sim.systems sim.worldgen}
    sim.simulation #{sim.flora sim.roof-collapse sim.storyteller sim.systems}
    ;; what can be zoned and dug hangs on what anybody has seen, and seeing on who is awake
    sim.zone       #{sim.gloom}
    sim.gloom      #{sim.rest}
    ;; how fast somebody walks is a stat
    sim.movement   #{sim.stats}
    ;; sowing and felling still stand in the kit of jobs and among the core's givers
    sim.job        #{sim.farming sim.flora}
    sim.think      #{sim.farming sim.flora}
    ;; what a script can do is written where scripts are read
    sim.trigger    #{sim.mood sim.research sim.roof-collapse}
    ;; their buttons and alerts stand in the file of the system
    sim.blaze      #{sim.doing}
    sim.draft      #{sim.actions}
    sim.stock      #{sim.alerts}
    sim.torches    #{sim.actions}})

(def ^:private layer-of
  (into {} (for [[i [_ & names]] (map-indexed vector layers), n names] [(symbol (str "sim." n)) i])))

(def ^:private features 6)
(def ^:private shell 7)

(defn- layer [ns]
  (or (layer-of ns)
      (if (re-find #"^sim\.(render|ui|art|screens)\." (str ns)) shell features)))

(defn- ns-form [file]
  (with-open [r (java.io.PushbackReader. (io/reader file))] (read r)))

(defn- required-by [[_ _ & clauses]]
  (for [clause clauses :when (and (sequential? clause) (= :require (first clause)))
        lib    (rest clause)
        :let   [lib (if (sequential? lib) (first lib) lib)]
        :when  (str/starts-with? (str lib) "sim.")]
    lib))

(def ^:private requires
  "{namespace #{what it requires}} of all the game."
  (delay (into (sorted-map)
               (for [file (file-seq (io/file "src/sim")) :when (str/ends-with? (str file) ".clj")
                     :let [form (ns-form file)]]
                 [(second form) (into (sorted-set) (required-by form))]))))

(defn- upward
  "{namespace #{what it requires that is above it}} in `requires`."
  [requires]
  (into (sorted-map)
        (for [[ns libs] requires
              :let [above (into (sorted-set) (filter #(< (long (layer ns)) (long (layer %)))) libs)]
              :when (seq above)]
          [ns above])))

(deftest nobody-requires-what-is-above-them
  (is (< 200 (count @requires)) "it has read the game")
  (is (= exceptions (upward @requires))
      "what is new here requires upward: announce an event, or plug in at a point. What is gone from here comes off the list"))

(deftest a-wrong-one-is-found
  (is (= '{sim.tile #{sim.fire sim.think}, sim.fire #{sim.ui.kit}, sim.heat #{sim.a-new-one}}
         (upward '{sim.tile #{sim.defs sim.fire sim.think}, sim.fire #{sim.heat sim.ui.kit}, sim.a-new-one #{sim.fire}, sim.heat #{sim.a-new-one}})))
  (testing "however it is written"
    (is (= '[sim.job sim.heat] (required-by '(ns sim.x "says" (:refer-clojure :exclude [take]) (:require [clojure.set :as set] [sim.job :as job] sim.heat) (:import (java.util List))))))))

(deftest every-name-in-the-layers-is-a-namespace
  (is (empty? (remove @requires (keys layer-of)))))
