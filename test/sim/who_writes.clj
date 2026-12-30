(ns sim.who-writes
  "Finds out who really writes which key of a person while the game runs.

   Every system, listener, incident and so on that is plugged in, every step of a job and every choice
   is a FRAME, with the namespace it belongs to. What the world gained between two frames is of the
   innermost one. A frame also knows which of the functions that sim.person names were called in it."
  (:require
   [clojure.string  :as str]
   [sim.ai          :as ai]
   [sim.differs     :as differs]
   [sim.entity      :as entity]
   [sim.job         :as job]
   [sim.mod-folder  :as mod-folder]
   [sim.person      :as person]
   [sim.plug        :as plug]
   [sim.tick-delta  :as td]))

(def ^:private ^:dynamic *seen* nil)      ; {:frames (frame ...) :world as of the last frame :wrong {[key frame] first}}

(defn- keys-that-differ [a b]
  (filter #(not= (get a %) (get b %)) (into (set (keys a)) (keys b))))

(defn- wrong-writes
  "What `frame` has written in people who are in `was` and `now`, and should not have: {[key id-of-frame] person}."
  [was now {:keys [id ns called runs]}]
  (let [wrong (volatile! {})]
    (differs/each (:entities was) (:entities now)
      (fn [who a b]
        (when (and a b (= :pawn (:kind b)))
          (doseq [k (keys-that-differ a b)
                  ;; whoever goes on with a job writes how far it is, and sim.ai clears it away
                  :when (not (and (= who runs) (#{:job :idle-until :strolled?} k)))
                  :when (not (person/may-write? k ns called))]
            (vswap! wrong assoc [k id ns] who)))))
    @wrong))

(defn- settle!
  "All that has changed up to `world` was the innermost frame."
  [world]
  (let [{:keys [frames] was :world} @*seen*]
    (when (and was (seq frames) (not (identical? was world)))
      (vswap! *seen* update :wrong #(merge (wrong-writes was world (first frames)) %)))
    (vswap! *seen* assoc :world world)))

(defn- framed
  "`f`, whose first argument is a world, as a frame; `runs` is whose job it is a step of."
  [id ns f & [runs]]
  (fn [world & args]
    (if-not (and *seen* (:entities world))
      (apply f world args)
      (do (settle! world)
          (vswap! *seen* update :frames conj {:id id :ns ns :called #{} :runs runs})
          (try (let [out (apply f world args)]
                 (when (:entities out) (settle! out))
                 out)
               (finally (vswap! *seen* update :frames rest)))))))

(defn- noted
  "The function `sym`, which leaves word that it was called."
  [sym f]
  (fn [& args]
    (when (and *seen* (seq (:frames @*seen*)))
      (vswap! *seen* update :frames (fn [[frame & more]] (cons (update frame :called conj sym) more))))
    (apply f args)))

(def ^:private what-runs
  "By which key of an entry it is called with a world, and gives one."
  {:tick/normal :run, :tick/rare :run, :tick/long :run, :step :run, :event :hear, :incident :happen,
   :element :pour, :reaction :react, :catch-up :run})

(defn- home-of
  "The namespace in which the function `f` stands, or `else` if it is put together out of others."
  [f else]
  (let [n (first (str/split (Compiler/demunge (.getName (class f))) #"/"))]
    (if (mod-folder/of-the-game? (symbol n)) (symbol n) else)))

(defn- all-framed [plugged]
  (reduce-kv (fn [plugged point k]
               (let [wrap (fn [{:keys [id owner] :as entry}] (update entry k #(framed [point id] (home-of % owner) %)))]
                 (-> plugged
                     (update-in [point :by-id] update-vals wrap)
                     (update-in [point :in-order] #(mapv wrap %)))))
             plugged what-runs))

(defn- one-after-the-other
  "td/reconcile-sequential, with each step of a job a frame."
  [world advance]
  (reduce (fn [world {:keys [id]}]
            (if-let [pawn (entity/entity world id)]
              (let [type (:type (:job pawn))]
                ((framed [:job type] (home-of (:go-on (plug/entry :job type) identity) 'sim.job) #(td/apply-delta % (advance % pawn)) id) world))
              world))
          world (entity/pawns world)))

(defn wrong-writers
  "Who has written a key of a person that is not theirs (sim.person) while `(f)` ran, which plays the
   game: {[key frame namespace] id of the first of whom}. By job, one after the other."
  [f]
  (let [plugged @#'plug/plugged
        before  @plugged
        named   (into {} (for [sym (person/functions) :let [v (requiring-resolve sym)]] [v (noted sym @v)]))]
    (try
      (swap! plugged all-framed)
      (with-redefs-fn (assoc named
                             #'td/reconcile-sequential one-after-the-other
                             #'ai/redeliberate (framed [:choose] 'sim.ai ai/redeliberate))
        #(binding [*seen* (volatile! {:frames () :world nil :wrong {}})]
           (f)
           (:wrong @*seen*)))
      (finally (reset! plugged before)))))
