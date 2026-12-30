(ns sim.mod-check
  "Whether the mods there are keep the two promises that everything in the game stands on: the same colony plays the same day
   every time, and one that was saved in the middle goes on as if it had not been.

   `differs` plays a day three times, at the same time on three threads: twice as it is, and once with a save every now and
   then. A mod that rolls dice of its own, looks at the wall clock, or remembers something in an atom instead of the world,
   makes them differ, and it is told when they first did and in what. `suspects` are the places in the code of mods that look
   like it. For the REPL, `(check-mods!)`: nothing of the game that is played is touched."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [sim.app         :as app]
   [sim.entity      :as entity]
   [sim.mods        :as mods]
   [sim.save        :as save]
   [sim.simulation  :as simulation]
   [sim.world       :as world]
   [sim.worldgen    :as worldgen]))

(set! *warn-on-reflection* true)

(def ^:const ^:private stride "Ticks between two looks at whether all three are still the same." 500)
(def ^:const ^:private saved-every "Looks." 5)

(defn a-colony "A small new colony, for when none is played." []
  (let [opts {:width 80 :height 80}]
    (app/with-colony (worldgen/generate (world/initial-world opts) opts))))

(defn- played [world n] (nth (iterate simulation/tick world) n))

(defn- where-differs
  "[path a b]: the first place, in the order of what the keys are called, in which the data `a` and `b` are not the same."
  [a b]
  (loop [path [] a a b b]
    (let [ks (cond (and (map? a) (map? b))                                       (sort-by pr-str (distinct (concat (keys a) (keys b))))
                   (and (vector? a) (vector? b) (= (count a) (count b))) (range (count a)))
          k  (first (filter #(not= (get a % ::none) (get b % ::none)) ks))]
      (if (nil? k) [path a b] (recur (conj path k) (get a k) (get b k))))))

(defn- in-short [x] (let [s (binding [*print-length* 6 *print-level* 3] (pr-str x))] (if (< 90 (count s)) (str (subs s 0 87) "...") s)))

(defn- told
  "What it is to have `a` in one play and `b` in the other after `tick`, `how` that one came about."
  [how a b]
  (let [[[k id & more :as path] x y] (where-differs (save/bare a) (save/bare b))
        thing (when (= :entities k) (entity/entity a id))]
    {:tick (:clock a) :how how :path path :one x :other y
     :says (str "After tick " (:clock a) " "
                (case how :again "two plays of the same day are not the same" :saved "a colony that was saved and opened is not the one that was not")
                ": " (if thing (str (or (:name thing) (:label thing) (some-> (:def thing) name)) " (" id "), " (in-short (vec more))) (in-short path))
                " is " (in-short x) " in one and " (in-short y) " in the other.")}))

(defn- first-tick
  "The tick by tick play from the worlds `a` and `b`, which are the same, to where they are not, or nil if they stay so."
  [how a b]
  (loop [a a b b n stride]
    (when (pos? n)
      (let [a (simulation/tick a) b (simulation/tick b)]
        (if (= (save/bare a) (save/bare b)) (recur a b (dec n)) (told how a b))))))

(defn differs
  "nil if `world` plays the next `ticks` the same way each time, or where it does not: {:tick :how :path :one :other :says}."
  [world ticks]
  (let [world (save/again world)]
    (loop [n 0, one world, again world, saved world]
      (when (< (* n (long stride)) (long ticks))
        (let [saved (cond-> saved (= 1 (rem n (long saved-every))) save/through-a-file)     ; not at once: it has yet to remember something
              [one' again' saved'] (mapv deref (mapv #(future (played % stride)) [one again saved]))
              bare (save/bare one')]
          (cond (not= bare (save/bare again')) (or (first-tick :again one again) (told :again one' again'))
                (not= bare (save/bare saved')) (or (first-tick :saved one saved) (told :saved one' saved'))
                :else (recur (inc n) one' again' saved')))))))

(def ^:private by-chance
  #"\((?:rand|rand-int|rand-nth|random-sample|random-uuid|shuffle)[\s)]|Math/random|System/(?:nanoTime|currentTimeMillis)|java\.util\.Random|\(Random\.|Instant/now|LocalDate")

(defn suspects
  "[\"drum.clj, line 12: (rand-int 6)\" ...]: where the code of the mods goes by chance or by the wall clock."
  []
  (for [{:keys [dir files]} (mods/code-files), path files
        [i line] (map-indexed vector (str/split-lines (slurp path)))
        :let [code (str/replace line #";.*$" "")]
        :when (re-find by-chance code)]
    (str (.relativize (.toPath (.getCanonicalFile (io/file dir ".."))) (.toPath (io/file path))) ", line " (inc (long i)) ": " (str/trim code))))
