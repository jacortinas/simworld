(ns sim.keeping
  "When the game of the player is saved, and by whom: a thread of its own, one save after the other.
   A world never changes, so nobody waits for it, and least of all the picture on the screen.

   By itself the game is saved once a day at dawn (sim.clock tells of every tick), and when the player leaves it by
   whatever way (sim.app, sim.render.gdx). Not when it is the same as in the last save, and not once a
   tick has crashed: the world of before would only crash again.

   Nothing of this happens unless `turn-on!` was called, which only sim.core does. Tests, scripts and the
   REPL play without leaving anything among the saves of the player.

   What it knows is in `state`:
     :on?      see above
     :game     the :game-id of the game that is played, nil if there is none
     :kept     the world that was given to the thread last
     :sitting  a new object each time that a game is begun or gone on with, nil while there is none
     :writing  how many worlds the thread has still to write
     :by-hand  the last one that the player saved, {:world :done?}
     :crashed? a tick has thrown
     :picture  how it looked a moment ago, {:w :h :rgba}, from sim.render.photo
     :saves    all saves there are (sim.saves/all), looked for again after every change
     :damaged  the slots that could not be opened
     :unsaved  what could not be saved, until the player has read of it or it is saved after all:
               {:world :kind :camera :picture :sitting :why}"
  (:require
   [sim.calendar :as calendar]
   [sim.saves    :as saves]
   [sim.ui-state :as ui]))

(set! *warn-on-reflection* true)

(def ^:private at-first
  {:on? false :game nil :sitting nil :writing 0 :kept nil :by-hand nil :crashed? false :picture nil :saves [] :damaged #{} :unsaved nil})

(defonce state (atom at-first))
(defonce ^:private writer (agent nil :error-mode :continue))

(defn turn-on! "From now on games are saved by themselves." [] (swap! state assoc :on? true) nil)
(defn on? [] (:on? @state))

;; ---------------------------------------------------------------------------
;; What there is
;; ---------------------------------------------------------------------------

(defn look! "Look for the saves again." [] (swap! state assoc :saves (saves/all)) nil)
(defn all-saves "All saves, the newest first, as of the last look." [] (:saves @state))

(defn to-continue
  "The save to go on with, or nil."
  []
  (let [{:keys [damaged] entries :saves} @state]
    (saves/latest (remove (comp damaged :slot) entries))))

(defn writing?
  "Is something still being written? Then `to-continue` may not be the one that the player left last."
  []
  (pos? (long (:writing @state))))

(defn damaged? "Has it been tried in vain to open the save `slot`?" [slot] (contains? (:damaged @state) slot))
(defn damaged! "The save `slot` could not be opened." [slot] (swap! state update :damaged conj slot) nil)

(defn wait!
  "Wait until all that was to be written is written, or for so many milliseconds. False if that was not enough."
  ([] (wait! 60000))
  ([ms]
   (let [done (promise)]
     (send-off writer (fn [_] (deliver done true) nil))
     (deref done ms false))))

(defn delete!
  "Take the save `slot` away for good."
  [slot]
  ;; It may be the one that the game as it is now is in: then that is not saved any more.
  (swap! state assoc :kept nil :by-hand nil)
  (send-off writer (fn [_] (try (saves/delete! slot) (finally (look!))) nil))
  nil)

;; ---------------------------------------------------------------------------
;; The game that is played
;; ---------------------------------------------------------------------------

(defn begin!
  "The player plays `world` now. If it comes from `save` (sim.saves/all) it is saved already, and that is the one to
   go on with, though there may be newer ones."
  [world {:keys [slot]}]
  (swap! state assoc :game (:game-id world) :sitting (Object.) :kept (when slot world) :by-hand nil :crashed? false :picture nil)
  (when (and slot (on?))
    (let [at (System/currentTimeMillis)]
      (send-off writer (fn [_] (try (saves/opened! slot at) (finally (look!))) nil))))
  nil)

(defn end! "The player plays nothing any more." [] (swap! state assoc :game nil :sitting nil :kept nil :by-hand nil :picture nil) nil)

(defn sitting "Another object for each time that somebody sat down to play, nil if nobody does." [] (:sitting @state))

(defn crashed!
  "A tick has thrown, of what was played in the `sitting`."
  [sitting]
  (swap! state #(cond-> % (identical? sitting (:sitting %)) (assoc :crashed? true)))
  nil)

(defn playing? "Is there a game that can be saved?" [] (some? (:game @state)))
(defn crashed? [] (:crashed? @state))

(defn picture!
  "So it looks now."
  [picture]
  (swap! state #(cond-> % (:game %) (assoc :picture picture)))
  nil)

(defn trouble
  "What could not be saved: {:why a sentence, :left? is it a game that is not played any more, so that nothing but this
   program knows of it?}, or nil."
  []
  (let [{:keys [unsaved sitting]} @state]
    (when unsaved {:why (:why unsaved) :left? (not (identical? sitting (:sitting unsaved)))})))

(defn forget-trouble! [] (swap! state assoc :unsaved nil) nil)

(defn- write!
  "Have the thread save what `job` has, see :unsaved. `spare` as in sim.saves/add!."
  [{:keys [world kind camera picture] :as job} spare]
  (swap! state #(cond-> (update % :writing inc) (= :by-hand kind) (assoc :by-hand {:world world :done? false})))
  (send-off writer
            (fn [_]
              (try (saves/add! world {:kind kind :at (System/currentTimeMillis) :camera camera :picture picture :spare spare})
                   (swap! state #(cond-> %
                                   (identical? (:sitting job) (:sitting (:unsaved %))) (assoc :unsaved nil)
                                   (identical? world (:world (:by-hand %)))            (assoc-in [:by-hand :done?] true)))
                   (catch Throwable t
                     (binding [*out* *err*]
                       (println "[sim.keeping] the colony could not be saved:")
                       (.printStackTrace t))
                     (swap! state #(cond-> (assoc % :unsaved (assoc job :why (or (.getMessage t) (str t))))
                                     (identical? world (:kept %))             (assoc :kept nil)
                                     (identical? world (:world (:by-hand %))) (assoc :by-hand nil))))
                   (finally (try (look!) (finally (swap! state update :writing dec)))))
              nil))
  nil)

(defn- write-this!
  "Have the thread save `world`, which is played now."
  [world kind spare]
  (let [{:keys [picture sitting]} (swap! state assoc :kept world)]
    (write! {:world world :kind kind :camera (ui/camera) :picture picture :sitting sitting} spare)))

(defn try-again!
  "Have the thread save once more what could not be saved."
  []
  (when-let [{:keys [unsaved]} @state]
    (when unsaved (write! (dissoc unsaved :why) nil))))

(defn- ours?
  "Is `world` of the game that is played, and sound?"
  [{:keys [game crashed?]} world]
  (and game (= game (:game-id world)) (not crashed?)))

(defn by-itself!
  "Save `world` if that is worth it: see the top. `spare` is a slot that may not make room for it."
  ([world] (by-itself! world nil))
  ([world spare]
   (let [{:keys [on? kept] :as now} @state]
     (when (and on? (ours? now world) (not (identical? world kept)))
       (write-this! world :own spare)))))

(defn by-hand!
  "Save `world` because the player wants it, in any case."
  [world]
  (when (ours? @state world) (write-this! world :by-hand nil)))

(defn by-hand
  "Has the player saved `world`, as it is: :saving, :saved or nil."
  [world]
  (let [{saved :world :keys [done?]} (:by-hand @state)]
    (when (and saved (identical? saved world)) (if done? :saved :saving))))

(defn close!
  "Save `world` if that is worth it, and wait until it is done: the program is about to end."
  [world]
  (try (when (:left? (trouble)) (try-again!))
       (by-itself! world)
       (wait!)
       (catch java.util.concurrent.RejectedExecutionException _ false)))    ; it has ended already

(defn new-tick!
  "`before` became `after`: with a new day, it is saved."
  [before after]
  (let [day #(quot (long (:clock % 0)) (long calendar/ticks-per-day))]
    (when-not (= (day before) (day after)) (by-itself! after))))
