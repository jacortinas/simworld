(ns sim.keeping
  "When the game of the player is saved, and by whom: a thread of its own, one save after the other.
   A world never changes, so nobody waits for it, and least of all the picture on the screen.

   By itself the game is saved once a day at dawn (sim.clock tells of every tick), and when the player leaves it by
   whatever way (sim.app, sim.render.gdx). Not when it is the same as in the last save, and not once a
   tick has crashed: the world of before would only crash again.

   Nothing of this happens unless `turn-on!` was called, which only sim.core does, the real program, with a REPL beside
   it or not. Tests and scripts play without leaving anything among the saves of the player.

   What it knows is in `state`:
     :on?      see above
     :game     the :game-id of the game that is played, nil if there is none
     :kept     the world that was given to the thread last
     :slot     the save that it is in, nil until it is written
     :sitting  a new atom each time that a game is begun or gone on with, nil while there is none. In it is the save that
               the game was played on from, the one that was opened or the last one written since, nil for a new colony.
               From that comes its line (sim.saves), and only the thread that saves changes it
     :writing  how many worlds the thread has still to write
     :by-hand  the last one that the player saved, {:world :done?}
     :crashed? a tick has thrown
     :undrawn? drawing it has thrown, and the window is about to close
     :picture  how it looked a moment ago, {:w :h :rgba}, from sim.render.photo
     :saves    all saves there are (sim.saves/all), looked for again after every change
     :damaged  the slots that could not be opened
     :unsaved  what could not be saved, until the player has read of it or it is saved after all, the last of each
               :sitting: [{:world :name :kind :camera :picture :sitting :why} ...]"
  (:require
   [sim.calendar :as calendar]
   [sim.saves    :as saves]
   [sim.ui-state :as ui]))

(set! *warn-on-reflection* true)

(def ^:private at-first
  {:on? false :game nil :sitting nil :writing 0 :kept nil :slot nil :by-hand nil :crashed? false :undrawn? false
   :picture nil :saves [] :damaged #{} :unsaved []})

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

(defn undrawn-save!
  "The save `slot` could not be drawn. That outlasts this program, or the next one would begin by going on with it."
  [slot]
  (swap! state update :saves (partial mapv #(cond-> % (= slot (:slot %)) (assoc :undrawn? true))))
  (when (on?)
    (send-off writer (fn [_] (try (saves/undrawn! slot) (finally (look!))) nil)))
  nil)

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
  [world {:keys [slot] :as save}]
  (swap! state assoc :game (:game-id world) :sitting (atom (when slot (assoc save :clock (:clock world 0))))
         :kept (when slot world) :slot slot :by-hand nil :crashed? false :undrawn? false :picture nil)
  (when (and slot (on?))
    (send-off writer (fn [_] (try (saves/opened! slot (System/currentTimeMillis)) (finally (look!))) nil)))
  nil)

(defn end! "The player plays nothing any more." [] (swap! state assoc :game nil :sitting nil :kept nil :slot nil :by-hand nil :picture nil) nil)

(defn sitting "Another object for each time that somebody sat down to play, nil if nobody does." [] (:sitting @state))

(defn crashed!
  "A tick has thrown, of what was played in the `sitting`."
  [sitting]
  (swap! state #(cond-> % (identical? sitting (:sitting %)) (assoc :crashed? true)))
  nil)

(defn undrawn!
  "Drawing the game that is played has thrown. The window closes over that, and the colony is saved as ever, but marked:
   it is the newest save, and going on with it would only close the next window."
  []
  (swap! state assoc :undrawn? true)
  nil)

(defn playing? "Is there a game that can be saved?" [] (some? (:game @state)))
(defn crashed? [] (:crashed? @state))

(defn picture!
  "So it looks now."
  [picture]
  (swap! state #(cond-> % (:game %) (assoc :picture picture)))
  nil)

(defn- left? [{:keys [sitting]} job] (not (identical? sitting (:sitting job))))
(defn- in-trouble [{:keys [unsaved] :as now}] (or (first (filter #(left? now %) unsaved)) (first unsaved)))
(defn- without "`now` with nothing unsaved of `sitting`." [now sitting]
  (update now :unsaved (fn [jobs] (into [] (remove #(identical? sitting (:sitting %))) jobs))))

(defn trouble
  "What could not be saved: {:name of the colony, :why a sentence, :left? is it a game that is not played any more, so
   that nothing but this program knows of it?}, or nil. Of several one that was left comes first."
  []
  (let [now @state]
    (when-let [{:keys [name why] :as job} (in-trouble now)]
      {:name name :why why :left? (left? now job)})))

(defn forget-trouble!
  "The player has read of what `trouble` says, and lets it be."
  []
  (swap! state #(cond-> % (in-trouble %) (without (:sitting (in-trouble %)))))
  nil)

(defn- write!
  "Have the thread save what `job` has, see :unsaved. `spare` as in sim.saves/add!."
  [{:keys [world kind camera picture undrawn? sitting] :as job} spare]
  (swap! state #(cond-> (update % :writing inc) (= :by-hand kind) (assoc :by-hand {:world world :done? false})))
  (send-off writer
            (fn [_]
              (try (let [from (:slot @sitting)
                         slot (or (when-let [slot (saves/add! world {:kind kind :at (System/currentTimeMillis) :camera camera :picture picture
                                                                     :spare spare :undrawn? undrawn? :from @sitting})]
                                    (reset! sitting (saves/entry slot))
                                    slot)
                                  ;; It is as good as in the one that was opened.
                                  (do (when undrawn? (saves/undrawn! from)) from))]
                     (swap! state #(cond-> (without % sitting)
                                     (identical? world (:kept %))             (assoc :slot slot)
                                     (identical? world (:world (:by-hand %))) (assoc-in [:by-hand :done?] true))))
                   (catch Throwable t
                     (binding [*out* *err*]
                       (println "[sim.keeping] the colony could not be saved:")
                       (.printStackTrace t))
                     (swap! state #(cond-> (update (without % sitting) :unsaved conj (assoc job :why (or (.getMessage t) (str t))))
                                     (identical? world (:kept %))             (assoc :kept nil)
                                     (identical? world (:world (:by-hand %))) (assoc :by-hand nil))))
                   (finally (try (look!) (finally (swap! state update :writing dec)))))
              nil))
  nil)

(defn- write-this!
  "Have the thread save `world`, which is played now."
  [world kind spare]
  (let [{:keys [picture sitting undrawn?]} (swap! state assoc :kept world :slot nil)]
    (write! {:world world :name (saves/colony-name world) :kind kind :camera (ui/camera) :picture picture :sitting sitting
             :undrawn? undrawn?} spare)))

(defn try-again!
  "Have the thread save once more every game that was left and could not be saved. Not while it still writes: it may be
   at that already."
  []
  (when-not (writing?)
    (let [{:keys [unsaved] :as now} @state]
      (doseq [job unsaved :when (left? now job)] (write! (dissoc job :why) nil)))))

(defn- ours?
  "Is `world` of the game that is played, and sound?"
  [{:keys [game crashed?]} world]
  (and game (= game (:game-id world)) (not crashed?)))

(defn by-itself!
  "Save `world` if that is worth it: see the top. `spare` is a slot that may not make room for it."
  ([world] (by-itself! world nil))
  ([world spare]
   (let [{:keys [on? kept slot undrawn?] :as now} @state]
     (when (and on? (ours? now world))
       (cond (not (identical? world kept)) (write-this! world :own spare)
             (and undrawn? slot)           (undrawn-save! slot))))))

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
  (try (when (or (writing?) (trouble)) (wait!) (try-again!))
       (by-itself! world)
       (wait!)
       (catch java.util.concurrent.RejectedExecutionException _ false)))    ; it has ended already

(defn new-tick!
  "`before` became `after`: with a new day, it is saved."
  [before after]
  (let [day #(quot (long (:clock % 0)) (long calendar/ticks-per-day))]
    (when-not (= (day before) (day after)) (by-itself! after))))
