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
     :trouble  why the last one could not be saved, a sentence, until the player has read it"
  (:require
   [sim.calendar :as calendar]
   [sim.saves    :as saves]
   [sim.ui-state :as ui]))

(set! *warn-on-reflection* true)

(def ^:private at-first
  {:on? false :game nil :sitting nil :writing 0 :kept nil :by-hand nil :crashed? false :picture nil :saves [] :damaged #{} :trouble nil})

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
  (send-off writer (fn [_] (try (saves/delete! slot) (finally (look!))) nil))
  nil)

;; ---------------------------------------------------------------------------
;; The game that is played
;; ---------------------------------------------------------------------------

(defn begin!
  "The player plays `world` now. If it comes from a save, `from-save?`, it is saved already."
  [world from-save?]
  (swap! state assoc :game (:game-id world) :sitting (Object.) :kept (when from-save? world) :by-hand nil :crashed? false :picture nil :trouble nil)
  nil)

(defn end! "The player plays nothing any more." [] (swap! state assoc :game nil :sitting nil :kept nil :by-hand nil :picture nil) nil)

(defn crashed! "A tick has thrown." [] (swap! state assoc :crashed? true) nil)

(defn sitting "Another object for each time that somebody sat down to play, nil if nobody does." [] (:sitting @state))
(defn playing? "Is there a game that can be saved?" [] (some? (:game @state)))
(defn crashed? [] (:crashed? @state))

(defn picture!
  "So it looks now."
  [picture]
  (swap! state #(cond-> % (:game %) (assoc :picture picture)))
  nil)

(defn trouble [] (:trouble @state))
(defn forget-trouble! [] (swap! state assoc :trouble nil) nil)

(defn- write!
  "Have the thread save `world`."
  [world kind spare]
  (let [{:keys [picture]} @state
        camera (ui/camera)]
    (swap! state #(cond-> (update (assoc % :kept world) :writing inc) (= :by-hand kind) (assoc :by-hand {:world world :done? false})))
    (send-off writer
              (fn [_]
                (try (saves/add! world {:kind kind :at (System/currentTimeMillis) :camera camera :picture picture :spare spare})
                     (swap! state #(cond-> (assoc % :trouble nil)
                                     (and (= :by-hand kind) (identical? world (:world (:by-hand %)))) (assoc-in [:by-hand :done?] true)))
                     (catch Throwable t
                       (binding [*out* *err*]
                         (println "[sim.keeping] the colony could not be saved:")
                         (.printStackTrace t))
                       (swap! state #(cond-> (assoc % :trouble (or (.getMessage t) (str t)))
                                       (identical? world (:kept %))             (assoc :kept nil)
                                       (identical? world (:world (:by-hand %))) (assoc :by-hand nil))))
                     (finally (look!) (swap! state update :writing dec)))
                nil))
    nil))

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
       (write! world :own spare)))))

(defn by-hand!
  "Save `world` because the player wants it, in any case."
  [world]
  (when (ours? @state world) (write! world :by-hand nil)))

(defn by-hand
  "Has the player saved `world`, as it is: :saving, :saved or nil."
  [world]
  (let [{saved :world :keys [done?]} (:by-hand @state)]
    (when (and saved (identical? saved world)) (if done? :saved :saving))))

(defn close!
  "Save `world` if that is worth it, and wait until it is done: the program is about to end."
  [world]
  (try (by-itself! world)
       (wait!)
       (catch java.util.concurrent.RejectedExecutionException _ false)))    ; it has ended already

(defn new-tick!
  "`before` became `after`: with a new day, it is saved."
  [before after]
  (let [day #(quot (long (:clock % 0)) (long calendar/ticks-per-day))]
    (when-not (= (day before) (day after)) (by-itself! after))))
