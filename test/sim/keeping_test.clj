(ns sim.keeping-test
  "The saves of the player: which there are, when the game makes one by itself, and that Continue brings back the
   very tick in which one left, whatever the way. This plays the real app, without a window, in a folder of its own."
  (:require
   [clojure.java.io :as io]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.app         :as app]
   [sim.calendar    :as calendar]
   [sim.clock       :as clock]
   [sim.command     :as command]
   [sim.entity      :as entity]
   [sim.keeping     :as keeping]
   [sim.letters     :as letters]
   [sim.save        :as save]
   [sim.saves       :as saves]
   [sim.screens     :as screens]
   [sim.screens.play :as play]
   [sim.screens.worldgen]
   [sim.simulation  :as simulation]
   [sim.systems]
   [sim.ui-state    :as ui]
   [sim.world       :as world]
   [sim.worldgen    :as worldgen])
  (:import
   (javax.imageio ImageIO)))

(defn- as-the-player
  "`f` with an empty folder and saving turned on, and all as it was afterwards."
  [f]
  (let [dir   (io/file (System/getProperty "java.io.tmpdir") (str "sim-keeping-test-" (System/nanoTime)))
        atoms [world/world app/app keeping/state ui/ui-state]
        were  (mapv deref atoms)]
    (try (binding [save/*save-dir* (str dir)]
           (reset! app/app app/initial-app)
           (swap! keeping/state merge {:on? true :game nil :writing 0 :kept nil :slot nil :crashed? false :undrawn? false :picture nil :saves [] :damaged #{} :by-hand nil :sitting nil :unsaved []})
           (f))
         (finally
           (clock/stop!)
           (clock/pause!)
           (keeping/wait!)
           (run! (fn [[a was]] (reset! a was)) (map vector atoms were))
           (run! #(io/delete-file % true) (reverse (file-seq dir)))))))

(use-fixtures :each as-the-player)

(def ^:private small {:width 48 :height 48 :clearing-radius 6})
(def ^:private land (delay (worldgen/generate (world/initial-world small) (assoc small :seed 5))))
(defn- a-new-game [id] (assoc @land :game-id id))

(defn- begin-new! [id] (app/enter-play! (a-new-game id) 32))
(defn- saved [] (keeping/wait!) (keeping/all-saves))

(defn- open!
  "What the loading screen does, without the rehearsal."
  [save]
  @(app/open-save! save)
  (let [{:keys [status result save]} (:worldgen @app/app)]
    (when (= :done status)
      (app/settle-saved! result save 32)
      (app/begin!))
    status))

(defn- play-to!
  "Tick by hand until tick `n`, so that it is the same game on a busy machine too: the clock's own thread stands by,
   paused, and only the one that saves is at work."
  [n]
  (while (< (:clock @world/world) n) (clock/one-tick!))
  @world/world)

(defn- until-it-crashes!
  "Let the clock itself run until a tick has thrown."
  []
  (clock/resume!)
  (loop [i 0] (when (and (nil? (clock/crash)) (< i 6000)) (Thread/sleep 5) (recur (inc i)))))

;; --- leaving and coming back ---------------------------------------------------------

(deftest whoever-leaves-comes-back-to-the-very-tick
  (doseq [[way leave!] {"to the main menu"  #(app/quit-to-menu!)
                        "by the window"     #(do (clock/stop!) (keeping/close! @world/world) (reset! app/app app/initial-app))}]
    (testing way
      (begin-new! way)
      (is (= 3 (count (entity/colonists @world/world))))
      (let [left (play-to! 60)]
        (ui/center-camera! 700.0 300.0 0.7)
        (is (= 60 (:clock left)))
        (leave!)
        (when (= "to the main menu" way) (is (nil? (:game-id @world/world)) "it is gone from the atom"))
        (saved)
        (let [entry (keeping/to-continue)]
          (is (= [way :own 1 3] ((juxt :game-id :kind :day :people) entry)))
          (is (= :done (open! entry)))
          (is (= left @world/world) "nobody new, nobody missing, not one tick more")
          (is (= {:x 700.0 :y 300.0 :zoom 0.7} (ui/camera)))
          (is (= :play (app/current-screen)))
          (is (clock/paused?*) "and time waits for the player")
          (app/quit-to-menu!)
          (is (= [entry] (map #(dissoc % :opened-at) (filter #(= way (:game-id %)) (saved)))) "nothing has changed, so there is nothing to save"))))))

(deftest continue-at-once-waits-for-the-file
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [entry (first (saved))
        left  (play-to! 40)]
    (app/open-save! entry)                 ; Load, in the middle of a game
    (is (= :worldgen (app/current-screen)))
    (keeping/wait!)
    (is (= 2 (count (keeping/all-saves))) "the game that was played is saved first")
    (is (= left (save/open (:slot (keeping/to-continue)))))))

(deftest continue-at-once-is-the-last-one-and-not-the-one-before
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (saved)
  (let [left (play-to! 40) go (promise) save! save/save!]
    (with-redefs [save/save! (fn [& more] (deref go 30000 nil) (apply save! more))]      ; a slow disk
      (app/quit-to-menu!)
      (is (keeping/writing?))
      (let [opening (app/open-save! nil)]
        (deliver go true)
        @opening))
    (is (= left (get-in @app/app [:worldgen :result])))
    (is (= (first (keeping/all-saves)) (get-in @app/app [:worldgen :save])))
    (is (not (keeping/writing?)))))

(deftest a-new-day-is-saved-and-no-other-tick
  (let [dawn calendar/ticks-per-day]
    (begin-new! "a")
    (swap! world/world assoc :clock (- dawn 20))
    (play-to! (+ dawn 30))
    (let [[{:keys [slot day time kind]} & more] (saved)]
      (is (nil? more))
      (is (= [:own 2 "6:00"] [kind day time]))
      (is (= dawn (:clock (save/open slot)))))))

(deftest who-plays-without-being-the-player-leaves-nothing
  (swap! keeping/state assoc :on? false)
  (begin-new! "a")
  (play-to! 5)
  (app/quit-to-menu!)
  (is (= [] (saved)))
  (testing "nor does a world that no game was begun with"
    (swap! keeping/state assoc :on? true)
    (keeping/close! (a-new-game "b"))
    (is (= [] (saved)))))

(deftest a-crash-costs-no-save
  (begin-new! "a")
  (let [good (play-to! 10)]
    (keeping/by-itself! good)
    (is (= 1 (count (saved))))
    (with-redefs [simulation/tick (fn [_] (throw (ex-info "boom" {})))]
      (binding [*err* (java.io.StringWriter.)]
        (until-it-crashes!)))
    (is (some? (clock/crash)))
    (swap! world/world assoc :log [:something])
    (keeping/by-hand! @world/world)
    (app/quit-to-menu!)
    (is (= [good] (map (comp save/open :slot) (saved))) "the one before is still there, and the only one")
    (is (some #(re-find #"^crash-\d+\.npy$" %) (.list (io/file save/*save-dir*))) "what the clock keeps is no save of the player's")
    (testing "and another game is saved again"
      (begin-new! "b")
      (app/quit-to-menu!)
      (is (= "b" (:game-id (first (saved))))))))

(deftest what-cannot-be-opened-ends-on-the-title-screen
  (begin-new! "a")
  (app/quit-to-menu!)
  (saved)
  (begin-new! "b")
  (app/quit-to-menu!)
  (let [[b a] (saved)]
    (is (= ["b" "a"] (map :game-id [b a])))
    (spit (save/path (:slot b)) "nonsense")
    (is (= b (keeping/to-continue)))
    (is (= :failed (binding [*err* (java.io.StringWriter.)] (open! b))))
    (is (= "The file of this colony is damaged and cannot be opened." (:says (ex-data (get-in @app/app [:worldgen :error])))))
    (app/quit-to-menu!)
    (is (= :main-menu (app/current-screen)))
    (is (= a (keeping/to-continue)) "the next time it is the one before that")))

(deftest a-disk-that-is-full-is-told-of
  (begin-new! "a")
  (binding [*err* (java.io.StringWriter.)]
    (with-redefs [save/save! (fn [& _] (throw (java.io.IOException. "No space left on device")))]
      (keeping/by-itself! @world/world)
      (saved))
    (is (= {:why "No space left on device" :left? false} (dissoc (keeping/trouble) :name)))
    (app/quit-to-menu!)
    (is (= 1 (count (saved))) "and tried again")
    (is (nil? (keeping/trouble)))))

(defmacro ^:private with-a-full-disk [& body]
  `(binding [*err* (java.io.StringWriter.)]
     (with-redefs [save/save! (fn [& _#] (throw (java.io.IOException. "No space left on device")))] ~@body)))

(deftest a-colony-that-was-left-and-not-saved-is-not-lost
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (saved)
  (let [left (play-to! 40)]
    (with-a-full-disk
      (app/quit-to-menu!)
      @(app/open-save! nil))
    (is (= {:why "No space left on device" :left? true} (dissoc (keeping/trouble) :name)))
    (is (re-find #"could not be saved" (:says (ex-data (get-in @app/app [:worldgen :error])))) "and Continue does not go back to the one before")
    (app/quit-to-menu!)
    (is (some? (keeping/to-continue)) "which is not to blame")
    (with-a-full-disk (keeping/try-again!) (saved))
    (is (:left? (keeping/trouble)))
    (testing "another game does not make one forget it"
      (begin-new! "b")
      (app/quit-to-menu!)
      (saved)
      (is (:left? (keeping/trouble))))
    (keeping/try-again!)
    (is (= left (save/open (:slot (first (saved))))))
    (is (nil? (keeping/trouble)))))

(deftest two-colonies-that-could-not-be-saved-are-both-kept
  (doseq [[way after!] {"try again" #(do (app/quit-to-menu!) (saved) (keeping/try-again!) (keeping/try-again!))
                        "close"     #(keeping/close! @world/world)}]
    (testing way
      (with-a-full-disk
        (begin-new! (str way 1))
        (app/quit-to-menu!)
        (begin-new! (str way 2))
        (keeping/by-itself! @world/world)
        (saved)
        (is (:left? (keeping/trouble)) "the one that was left is told of first"))
      (after!)
      (is (= [(str way 1) (str way 2)] (sort (filter #(.startsWith ^String % way) (map :game-id (saved))))) "each once, though pressed twice")
      (is (nil? (keeping/trouble)))
      (keeping/end!)))
  (testing "letting one go keeps the other"
    (with-a-full-disk
      (doseq [id ["c" "d"]] (begin-new! id) (app/quit-to-menu!))
      (saved))
    (keeping/forget-trouble!)
    (keeping/try-again!)
    (is (= ["d"] (filter #{"c" "d"} (map :game-id (saved)))))))

(deftest a-damaged-save-is-marked-though-another-colony-is-unsaved
  (begin-new! "a")
  (app/quit-to-menu!)
  (let [[a] (saved)]
    (spit (save/path (:slot a)) "rubbish")
    (with-a-full-disk (begin-new! "b") (app/quit-to-menu!) (saved))
    (binding [*err* (java.io.StringWriter.)] @(app/open-save! a))
    (is (keeping/damaged? (:slot a)))))

(deftest a-game-without-an-id-is-left-too
  (begin-new! nil)
  (is (not (keeping/playing?)))
  (let [slot (saves/add! (a-new-game "a") {:kind :own :at 1000})]
    (is (= :done (open! {:slot slot})))
    (binding [*err* (java.io.StringWriter.)]
      (with-redefs [simulation/tick (fn [_] (throw (ex-info "boom" {})))]
        (until-it-crashes!)))
    (is (keeping/crashed?) "the clock is that of the game now played")))

(deftest the-window-tries-once-more-as-it-closes
  (begin-new! "a")
  (with-a-full-disk (app/quit-to-menu!) (saved))
  (keeping/close! @world/world)
  (is (= ["a"] (map :game-id (saves/all)))))

(deftest whoever-deletes-the-last-save-and-leaves-still-has-the-colony
  (begin-new! "a")
  (let [w (play-to! 10)]
    (keeping/by-hand! w)
    (let [[entry] (saved)]
      (is (= :saved (keeping/by-hand w)))
      (keeping/delete! (:slot entry))
      (is (= [] (saved)))
      (is (nil? (keeping/by-hand w)) "it can be saved again")
      (app/quit-to-menu!)
      (is (= [w] (map (comp save/open :slot) (saved)))))))

(deftest one-comes-back-to-the-game-one-left-and-not-to-the-newest-file
  (begin-new! "a")
  (app/quit-to-menu!)
  (begin-new! "b")
  (app/quit-to-menu!)
  (let [[b a] (saved)]
    (is (= "b" (:game-id (keeping/to-continue))))
    (open! a)
    (app/quit-to-menu!)
    (is (= 2 (count (saved))))
    (is (= (:slot a) (:slot (keeping/to-continue))) "opened, looked at, and left as it was")
    (is (= (:slot a) (:slot (saves/latest (saves/all)))) "in the next run too")
    (is (= [(:slot b) (:slot a)] (map :slot (keeping/all-saves))) "the list goes by when they were saved")))

(deftest a-crash-in-the-last-tick-counts-too
  (begin-new! "a")
  (let [ticking (promise) go (promise)]
    (binding [*err* (java.io.StringWriter.)]
      (with-redefs [simulation/tick (fn [_] (deliver ticking true) (deref go 30000 nil) (throw (ex-info "boom" {})))]
        (clock/resume!)
        (deref ticking 30000 nil)
        (let [leaving (future (app/quit-to-menu!))]
          (Thread/sleep 50)
          (deliver go true)
          @leaving))))
  (is (= [] (saved)))
  (is (.exists (io/file (save/path "crash-0"))) "but the world it was in is there to be looked at"))

(deftest odd-cameras-do-no-harm
  (doseq [camera [nil {} {:x "a" :y 1.0 :zoom 1.0} '(1 2 3) {:x 1e300 :y -1e300 :zoom 1e300} {:x 1.0 :y 1.0 :zoom 0} {:x ##NaN :y 1.0 :zoom ##Inf} 7]]
    (app/settle-saved! @land {:slot "a" :camera camera} 32)
    (let [{:keys [x y zoom]} (ui/camera)]
      (is (and (<= -1536 x 3072) (<= -1536 y 3072) (<= ui/min-zoom zoom ui/max-zoom)) (pr-str camera)))))

;; --- what cannot be drawn ---------------------------------------------------------------

(defn- open-and-draw!
  "The loading screen as it is, with (draw ctx) for the picture of the game, until it is over. Returns the screen one is on."
  [save draw]
  @(app/open-save! save)
  (binding [*err* (java.io.StringWriter.)]
    (with-redefs [play/draw draw, screens/draw-panes! (fn [& _]), screens/after-a-fault! (fn [_])]
      (dotimes [_ 200]
        (when (= :worldgen (app/current-screen)) (screens/draw-screen :worldgen {:tile-size 32 :app @app/app})))))
  (app/current-screen))

(defn- broken [_] (throw (ex-info "cannot be drawn" {})))

(deftest a-colony-that-cannot-be-drawn-does-not-close-the-game-again-and-again
  (doseq [id ["a" "b"]] (begin-new! id) (play-to! 5) (app/quit-to-menu!))
  (let [[b a] (saved)]
    (is (= b (keeping/to-continue)))
    (is (= :worldgen (open-and-draw! nil broken)))
    (is (= :failed (get-in @app/app [:worldgen :status])))
    (is (re-find #"cannot be drawn" (:says (ex-data (get-in @app/app [:worldgen :error])))))
    (app/quit-to-menu!)
    (is (= a (keeping/to-continue)) "at once")
    (saved)
    (is (= a (keeping/to-continue) (saves/latest (saves/all))) "and in the next run of the program")
    (is (not (keeping/damaged? (:slot b))) "it is whole, and may be tried again")
    (testing "and once it can be drawn it is a save like any other"
      (is (= :play (open-and-draw! (first (saved)) (fn [_]))))
      (app/quit-to-menu!)
      (saved)
      (is (= (:slot b) (:slot (keeping/to-continue)))))))

(deftest a-new-world-that-cannot-be-drawn-is-told-of-too
  (app/transition! :enter-worldgen)
  (app/transition! :worldgen-done (a-new-game "a"))
  (binding [*err* (java.io.StringWriter.)]
    (with-redefs [play/draw broken, screens/draw-panes! (fn [& _]), screens/after-a-fault! (fn [_])]
      (dotimes [_ 3] (screens/draw-screen :worldgen {:tile-size 32 :app @app/app}))))
  (is (= [:worldgen :failed] [(app/current-screen) (get-in @app/app [:worldgen :status])]))
  (is (= [] (saved))))

(deftest a-window-that-closed-over-a-drawing-fault-is-not-gone-on-with
  (doseq [[what since] {"something has happened since the last save" 30, "nothing has" 20}]
    (testing what
      (begin-new! what)
      (play-to! 10)
      (keeping/by-itself! @world/world)
      (saved)
      (play-to! 20)
      (keeping/by-itself! @world/world)
      (saved)
      (let [left (play-to! since)]
        (keeping/undrawn!)
        (clock/stop!)
        (keeping/close! left)
        (let [mine (filter #(= what (:game-id %)) (saves/all))]
          (is (= since (:clock (first mine))) "nothing of it is lost")
          (is (= [true] (keep :undrawn? mine)))
          (is (= (:slot (second mine)) (:slot (saves/latest (saves/all))))))
        (keeping/end!)))))

;; --- the files ------------------------------------------------------------------------

(defn- add! [id at & {:as opts}] (saves/add! (a-new-game id) (merge {:kind :own :at at} opts)))

(deftest every-colony-keeps-its-last-five-and-all-by-hand
  (let [oldest (add! "a" 1)]
    (add! "a" 2 :kind :by-hand)
    (add! "b" 3)
    (spit (io/file save/*save-dir* "a-4.npy.part") "half")
    (doseq [at (range 5 9)] (add! "a" at))
    (is (= 5 (count (filter #(= [:own "a"] ((juxt :kind :game-id) %)) (saves/all)))))
    (add! "a" 9 :spare oldest)
    (is (some #(= oldest (:slot %)) (saves/all)) "not the one that somebody is about to open")
    (add! "a" 10)
    (is (= [["a" 10] ["a" 9] ["a" 8] ["a" 7] ["a" 6] ["b" 3] ["a" 2]] (map (juxt :game-id :saved-at) (saves/all))))
    (is (not-any? #(re-find #"part$" %) (.list (io/file save/*save-dir*))))
    (saves/delete! "a-2-by-hand")
    (saves/delete! "../a-3")
    (is (= [10 9 8 7 6 3] (map :saved-at (saves/all))))
    (is (= 12 (count (.list (io/file save/*save-dir*)))) "with all that belonged to it")))

;; What this guards: a colony of day 61, whose save of day 3 is opened to look at it, five times over.
(deftest whoever-goes-back-to-an-old-save-still-has-the-colony-of-today
  (let [on-day (fn [day save!] (swap! world/world assoc :clock (* (dec day) calendar/ticks-per-day)) (save! @world/world) (keeping/wait!))
        there? (fn [slot] (some #(= slot (:slot %)) (saved)))]
    (begin-new! "a")
    (on-day 3 keeping/by-hand!)
    (doseq [day [57 58 59 60]] (on-day day keeping/by-itself!))
    (swap! world/world assoc :clock (* 60 calendar/ticks-per-day))
    (app/quit-to-menu!)
    (let [[today :as all] (saved)
          day-3 (last all)]
      (is (= [61 60 59 58 57 3] (map :day all)))
      (open! day-3)
      (dotimes [i 5]
        (let [left (play-to! (+ 3 (:clock @world/world)))]
          (app/quit-to-menu!)
          (is (there? (:slot today)) (str "left " (inc i) " times"))
          (is (= left (save/open (:slot (keeping/to-continue)))) "and Continue goes on with what was played last")
          (is (= (concat [61 60 59 58 57] (repeat (+ 2 i) 3)) (sort > (map :day (saved)))) "the five, those of the new line, and the one by hand")
          (open! nil)))
      (app/quit-to-menu!)
      (testing "though the files are from before they told the tick"
        (doseq [f (file-seq (io/file save/*save-dir*)) :when (re-find #"\.edn$" (str f))]
          (spit f (pr-str (dissoc (read-string (slurp f)) :clock :line))))
        (let [before (map :slot (saved))]
          (open! (last (saved)))
          (dotimes [_ 7] (play-to! (+ 3 (:clock @world/world))) (app/quit-to-menu!) (saved) (open! nil))
          (is (every? there? before) "nor the line, and then not one of them goes"))))))

;; --- lines ----------------------------------------------------------------------------

(defn- leave! [] (app/quit-to-menu!) (saved))
(defn- play-on!
  "Play for so many `days`, each of which is saved at dawn, and leave a little later. Returns the save that is left."
  [days]
  (dotimes [_ days]
    (swap! world/world update :clock #(- (* calendar/ticks-per-day (inc (quot (long %) calendar/ticks-per-day))) 1))
    (clock/one-tick!))
  (play-to! (+ 2 (:clock @world/world)))
  (leave!)
  (keeping/to-continue))

(defn- there [] (set (map :slot (saved))))
(defn- lines [] (update-vals (group-by :line (saved)) #(sort > (map :day %))))

(deftest a-long-play-from-an-old-save-is-as-safe-as-what-it-began-from
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), today (play-on! 8)]
    (open! old)
    (let [other (play-on! 6)]
      (is (= [9 7] (map :day [today other])))
      (is (= #{nil (:line other)} (set (keys (lines)))))
      (is (= [9 9 8 7 6 1] ((lines) nil)))
      (is (= [7 7 6 5 4] ((lines) (:line other))) "five of each, and the one by hand")
      (dotimes [_ 2] (open! (first (filter #(= (:slot today) (:slot %)) (saved)))) (play-to! (+ 9 (:clock @world/world))) (leave!))
      (is (contains? (there) (:slot other)))
      (testing "and the other way round"
        (open! (first (filter #(= (:slot other) (:slot %)) (saved))))
        (let [on (play-on! 7)]
          (is (= (:line other) (:line on)) "it goes on in its line")
          (is (contains? (there) (:slot today))))))))

(deftest an-old-save-opened-twice-gives-two-lines
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), today (play-on! 1)
        again (fn [] (open! (first (filter #(= (:slot old) (:slot %)) (saved)))) (play-on! 1))
        one (again), two (again)]
    (is (= 3 (count (distinct (map :line [today one two])))))
    (is (nil? (:line today)))
    (is (= (:slot two) (:slot (keeping/to-continue)) (:slot (saves/latest (saves/all)))))
    (testing "each goes on by itself"
      (open! one)
      (is (= (:line one) (:line (play-on! 1))))
      (is (contains? (there) (:slot two))))
    (testing "and none of it is in the world"
      (is (= (dissoc (save/open (:slot one)) :log) (dissoc (save/open (:slot two)) :log))))))

(deftest whoever-only-looks-at-an-old-save-leaves-nothing-behind
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), today (play-on! 1), before (there)]
    (open! old)
    (leave!)
    (is (= before (there)))
    (is (= (:slot old) (:slot (keeping/to-continue))))
    (testing "but what was ordered while the time stood is kept, in a new line"
      (open! old)
      (command/set-work-priority! (:id (first (entity/colonists @world/world))) :haul 1)
      (let [left @world/world]
        (leave!)
        (let [new-one (keeping/to-continue)]
          (is (= (conj before (:slot new-one)) (there)))
          (is (some? (:line new-one)))
          (is (= (:clock left) (:clock new-one)) "no time has gone by")
          (is (= left (save/open (:slot new-one)))))))
    (testing "so it is in the latest one, in its line, and what is saved by hand"
      (open! (first (filter #(= (:slot today) (:slot %)) (saved))))
      (swap! world/world assoc :colony-name "Here")
      (leave!)
      (is (= [nil "Here"] ((juxt :line :name) (keeping/to-continue))))
      (open! old)
      (keeping/by-hand! @world/world)
      (saved)
      (is (= [:by-hand true] ((juxt :kind (comp some? :line)) (first (keeping/all-saves))))))))

(deftest a-crash-a-drawing-fault-and-a-save-by-hand-in-each-line
  (doseq [[what first-line?] {"the first line" true, "a line begun later" false}]
    (testing what
      (begin-new! what)
      (play-to! 5)
      (keeping/by-hand! @world/world)
      (let [mine  (fn [] (filter #(= what (:game-id %)) (saved)))
            old   (first (mine))
            today (play-on! 1)
            at    (if first-line? today (do (open! old) (play-on! 1)))
            line  (:line at)
            opened! (fn [slot] (open! (first (filter #(= slot (:slot %)) (mine)))))]
        (is (= first-line? (nil? line)))
        (testing "by hand: it stays however many come after it, and in the line"
          (opened! (:slot at))
          (play-to! (+ 3 (:clock @world/world)))
          (keeping/by-hand! @world/world)
          (let [by-hand (first (mine))
                last-one (play-on! 7)]
            (is (= [line line] (map :line [by-hand last-one])))
            (is (contains? (there) (:slot by-hand)))
            (testing "a crash: nothing is written, and one goes on in the line"
              (opened! (:slot last-one))
              (binding [*err* (java.io.StringWriter.)]
                (with-redefs [simulation/tick (fn [_] (throw (ex-info "boom" {})))] (until-it-crashes!)))
              (let [before (there)]
                (leave!)
                (is (= before (there))))
              (opened! (:slot last-one))
              (is (= line (:line (play-on! 0)))))
            (testing "a drawing fault: that save stays, and what is played on from the one before is another line"
              (opened! (:slot (keeping/to-continue)))
              (play-to! (+ 3 (:clock @world/world)))
              (keeping/undrawn!)
              (leave!)
              (let [undrawn (first (mine)), next-one (keeping/to-continue)]
                (is (= [true line] ((juxt :undrawn? :line) undrawn)))
                (is (= line (:line next-one)))
                (opened! (:slot next-one))
                (is (not= line (:line (play-on! 7))))
                (is (contains? (there) (:slot undrawn)))))
            (is (contains? (there) (:slot by-hand)))
            (is (or first-line? (contains? (there) (:slot today))) "and the colony of the first line is there")))))))

(deftest what-a-save-gets-as-it-is-opened-is-no-change-by-the-player
  (begin-new! "a")
  (swap! world/world assoc :mods ["Kitchen"])
  (swap! world/world dissoc :once)
  (swap! world/world entity/add-entity (assoc (entity/make-item :wood [1 1] 5) :def :gone-for-good))
  (play-to! 1)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), _ (play-on! 1), before (there)]
    (open! old)
    (is (every? (set (map :def (letters/letters @world/world))) [:mods-missing :things-gone]))
    (is (some? (:once @world/world)))
    (leave!)
    (is (= before (there)))
    (testing "but a letter that the player puts away is one"
      (open! old)
      (command/dismiss-letter! (:id (first (letters/letters @world/world))))
      (let [left (count (letters/letters @world/world))]
        (leave!)
        (is (= (inc (count before)) (count (there))))
        (is (= left (count (letters/letters (save/open (:slot (keeping/to-continue)))))))))))

(deftest what-was-played-with-a-mod-stays-when-one-plays-on-without-it
  (begin-new! "a")
  (swap! world/world assoc :mods ["Kitchen"])
  (play-on! 6)
  (let [with-it (fn [] (set (map :slot (filter #(= ["Kitchen"] (:mods %)) (saved)))))
        before  (with-it)]
    (is (= saves/own-kept (count before)))
    (open! (keeping/to-continue))
    (is (= [] (:mods @world/world)))
    (let [without (play-on! 7)]
      (is (= before (with-it)) "all of them")
      (is (some? (:line without)))
      (testing "and without it one line is enough"
        (open! without)
        (is (= (:line without) (:line (play-on! 1))))))
    (testing "with the mod back it goes on where it was"
      (let [old (first (filter (comp before :slot) (saved)))]
        (is (nil? (:line (saves/entry (saves/add! (assoc (save/open (:slot old)) :mods ["Kitchen"]) {:kind :own :at 1 :from old})))))))))

(deftest looking-at-an-old-save-that-cannot-be-drawn-marks-that-one
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), _ (play-on! 1), before (there)]
    (open! old)
    (keeping/undrawn!)
    (leave!)
    (is (= before (there)))
    (is (= [(:slot old)] (map :slot (filter :undrawn? (saves/all)))))
    (testing "and one that the player had changed is written and marked itself"
      (open! old)
      (swap! world/world assoc :colony-name "Elsewhere")
      (keeping/undrawn!)
      (leave!)
      (let [[new-one :as more] (remove #(before (:slot %)) (saves/all))]
        (is (= 1 (count more)))
        (is (= "Elsewhere" (:name new-one)))
        (is (:undrawn? new-one))))))

(deftest a-colony-of-an-old-save-that-could-not-be-written-has-its-line-all-the-same
  (begin-new! "a")
  (play-to! 5)
  (keeping/by-hand! @world/world)
  (let [old (first (saved)), today (play-on! 1)]
    (open! old)
    (with-a-full-disk (play-to! 30) (leave!))
    (keeping/try-again!)
    (is (= 30 (:clock (first (saved)))))
    (is (some? (:line (first (saved)))))
    (testing "and one whose save was deleted meanwhile"
      (open! old)
      (keeping/delete! (:slot old))
      (play-to! 40)
      (leave!)
      (is (= 3 (count (dissoc (group-by :line (saved)) :none)))))
    (is (contains? (there) (:slot today)))))

(deftest a-save-about-to-be-opened-stays-in-its-line
  (let [from (fn [slot] (saves/entry slot))
        a1   (add! "a" 1)
        b    (reduce (fn [slots at] (conj slots (add! "a" at :from (when (seq slots) (from (peek slots)))))) [a1] (range 2 6))
        six  (saves/add! (assoc (a-new-game "a") :clock 9) {:kind :own :at 6 :from (from (peek b)) :spare a1})]
    (is (= (set (conj b six)) (set (map :slot (saves/all)))))
    (is (= #{nil} (set (map :line (saves/all)))))))

(deftest a-computer-whose-clock-was-ahead-loses-nothing
  (let [later (+ (System/currentTimeMillis) 900000000)]
    (dotimes [i 5] (add! "a" (+ later i)))
    (let [slot (add! "a" 1000)]
      (is (= slot (:slot (first (saves/all))) (:slot (saves/latest (saves/all)))))
      (is (= 5 (count (saves/all)))))))

(deftest a-save-opened-counts-as-the-last-though-the-clock-was-ahead
  (let [later (+ (System/currentTimeMillis) 900000000)
        slot  (add! "a" 1000)]
    (add! "b" later)
    (open! (first (filter #(= slot (:slot %)) (saves/all))))
    (app/quit-to-menu!)
    (is (= slot (:slot (saves/latest (saved)))))))

(deftest a-date-at-the-end-of-time-spoils-nothing
  (let [put (fn [n edn] (spit (io/file save/*save-dir* (str n ".npy")) "?")
              (when edn (spit (io/file save/*save-dir* (str n ".edn")) (pr-str edn))))]
    (add! "a" 1000)
    (put "last" {:version 99 :saved-at 4102444800000 :name "x"})
    (put "undated" nil)
    (.setLastModified (io/file save/*save-dir* "undated.npy") 5000000000000)
    (let [slot (add! "a" 2000)
          mine (first (filter #(= slot (:slot %)) (saves/all)))]
      (is (= ["a" :own save/version] ((juxt :game-id :kind :version) mine)) "it can still be read what it is")
      (is (= slot (:slot (saves/latest (saves/all))))))))

(deftest odd-small-files-do-no-harm
  (let [slot (add! "a" 5000)
        put  (fn [n s] (spit (io/file save/*save-dir* (str n ".npy")) "?") (spit (io/file save/*save-dir* (str n ".edn")) s))]
    (put "least" (pr-str {:version 1 :saved-at Long/MIN_VALUE :name "x"}))
    (put "most" (pr-str {:version 1 :saved-at Long/MAX_VALUE :name "x"}))
    (put "opened" (pr-str {:version 1 :saved-at 1 :opened-at Long/MAX_VALUE :name "x"}))
    (put "deep" (apply str (repeat 200000 "[")))
    (put "types" (pr-str {:version 1 :saved-at 2 :name "x" :day "Monday" :people :many :time 7 :kind 4 :game-id [1] :camera "here"}))
    (is (= 6 (count (saves/all))))
    (is (= slot (:slot (saves/latest (saves/all)))))
    (is (= (add! "a" 6) (:slot (first (saves/all)))) "and one more can be saved")))

(deftest the-list-opens-whatever-lies-in-the-folder
  (is (= [] (saves/all)) "no folder at all")
  (let [slot (add! "a" 5000)]
    (spit (io/file save/*save-dir* "found.npy") "?")
    (spit (io/file save/*save-dir* "odd.npy") "?")
    (spit (io/file save/*save-dir* "odd.edn") "{:version")
    (spit (io/file save/*save-dir* "alone.edn") (pr-str {:version 1 :saved-at 1 :name "Nobody"}))
    (spit (io/file save/*save-dir* "crash-77.npy") "?")
    (spit (io/file save/*save-dir* "notes.txt") "?")
    (.mkdirs (io/file save/*save-dir* "folder.npy"))
    (is (= #{slot "found" "odd"} (set (map :slot (saves/all)))))
    (is (= slot (:slot (saves/latest (saves/all)))) "only one of them says that it can be opened")
    (testing "one of another version is listed and not offered"
      (spit (io/file save/*save-dir* (str slot ".edn")) (pr-str {:version (inc save/version) :saved-at 5000 :name "Later"}))
      (is (some #{"Later"} (map :name (saves/all))))
      (is (nil? (saves/latest (saves/all)))))))

(deftest a-picture-lies-beside-it
  (let [w 4 h 2
        rgba (byte-array (mapcat (fn [i] (if (< i 4) [255 0 0 255] [0 0 255 255])) (range (* w h))))     ; red below, blue above
        slot (add! "a" 1 :picture {:w w :h h :rgba (byte-array (map unchecked-byte rgba))})
        img  (ImageIO/read (saves/picture-file slot))]
    (is (= [w h] [(.getWidth img) (.getHeight img)]))
    (is (= [0xff0000ff 0xffff0000] (map #(bit-and 0xffffffff (.getRGB img 0 %)) [0 1])) "the right way up")
    (is (nil? (saves/picture-file (add! "a" 2))))))

(deftest of-saves-from-before-there-were-lines-none-goes-whichever-is-played-on
  (let [on-day (fn [day] (assoc (a-new-game "a") :clock (* (dec day) calendar/ticks-per-day)))]
    (doseq [[at day] (map vector (range 1 7) [57 58 59 60 61 3])] (saves/add! (on-day day) {:kind :own :at at}))
    (keeping/look!)
    (let [before (there), [day-3 day-61] (saved)]
      (is (= [3 61] (map :day [day-3 day-61])))
      (doseq [[what save] {"the one written last" day-3, "the one that came furthest" day-61}]
        (testing what
          (open! save)
          (is (some? (:line (play-on! 7))))
          (is (every? (there) before)))))))
