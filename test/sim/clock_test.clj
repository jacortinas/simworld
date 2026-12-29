(ns sim.clock-test
  "The clock under overload: ticks that cost more than their interval must not
   bank a debt, delay a pause, or let a stopped thread come back to life. Each
   test swaps simulation/tick for a cheap stand-in, so no colony is simulated."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.clock      :as clock]
   [sim.letters    :as letters]
   [sim.save       :as save]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

(def ^:private drain-ticks @#'clock/drain-ticks)

(defn- with-counter
  "Run (f ticks) with simulation/tick replaced by a counter whose every tick
   takes `ms` milliseconds, restoring the world atom afterwards."
  [ms f]
  (let [saved @world/world
        ticks (atom 0)]
    (try
      (with-redefs [simulation/tick (fn [w]
                                      (swap! ticks inc)
                                      (when (pos? (long ms)) (Thread/sleep (long ms)))
                                      w)]
        (f ticks))
      (finally (reset! world/world saved)))))

(deftest drain-applies-every-owed-tick-when-it-keeps-up
  (with-counter 0
    (fn [ticks]
      (is (= 5 (drain-ticks 1005 200 (constantly true))) "the remainder carries over")
      (is (= 5 @ticks)))))

(deftest drain-drops-what-it-cannot-catch-up-on
  (testing "10 ms ticks owed 1 ms apart: the drain stops at its time limit and
            keeps less than one interval, so the next call starts clean"
    (with-counter 10
      (fn [ticks]
        (let [interval 1000000
              left     (long (drain-ticks (* 1000 interval) interval (constantly true)))]
          (is (< left interval) "no debt is carried")
          (is (<= 1 (long @ticks) 10) "about 50 ms of ticking, not 1000 ticks"))))))

(deftest drain-stops-within-one-tick-of-a-pause
  (with-counter 0
    (fn [ticks]
      (is (= 0 (drain-ticks 1000 10 #(< (long @ticks) 3))))
      (is (= 3 @ticks)))))

(deftest a-letter-about-a-danger-stops-the-game-in-its-tick
  (let [saved @world/world
        posts (fn [letter]
                (reset! world/world (world/initial-world {}))
                (clock/resume!)
                (with-redefs [simulation/tick (fn [w] (cond-> (update w :clock inc)
                                                        (= 2 (:clock w)) (letters/post {:def letter})))]
                  (drain-ticks 10 1 #(not (clock/paused?*))))
                [(:clock @world/world) (clock/paused?*)])]
    (try
      (is (= [3 true] (posts :vault-warning)))
      (is (= [10 false] (posts :newcomer)) "other news can wait")
      (finally (clock/pause!) (reset! world/world saved)))))

(deftest a-stopped-clock-never-revives
  (testing "stop! gives up waiting on a tick longer than its timeout; a start!
            right after must leave exactly one ticking thread"
    (let [threads (atom #{})
          saved   @world/world]
      (clock/stop!)
      (try
        (with-redefs [simulation/tick (fn [w]
                                        (swap! threads conj (Thread/currentThread))
                                        (Thread/sleep (if (= 1 (count @threads)) 1300 1))
                                        w)]
          (clock/start!)
          (clock/resume!)
          (while (empty? @threads) (Thread/sleep 1))
          (clock/stop!)
          (is (not (clock/running?*)))
          (clock/start!)
          (is (clock/running?*))
          (Thread/sleep 500)                   ; the first thread's tick is over by now
          (let [seen (atom #{})]
            (reset! threads #{:warm :up})      ; past the slow first-tick branch
            (Thread/sleep 100)
            (reset! seen (disj @threads :warm :up))
            (is (= 1 (count @seen)) "only the new clock is ticking"))
          (clock/stop!))
        (finally
          (clock/stop!)
          (clock/pause!)
          (reset! world/world saved))))))

(defn- crash-at
  "Run the clock on `w` until its tick throws, at the clock of `w` plus two, with the saves
   going to `dir`. Returns what `f` gives while the crash is known."
  [w dir f]
  (let [saved @world/world
        last  (+ 2 (:clock w))]
    (clock/stop!)
    (try
      (reset! world/world w)
      (binding [save/*save-dir* dir
                *err*           (java.io.StringWriter.)]
        (with-redefs [simulation/tick (fn [w] (if (= last (:clock w))
                                                (throw (ex-info "boom" {:clock (:clock w)}))
                                                (update w :clock inc)))]
          (clock/start!)
          (clock/resume!)
          (loop [n 0] (when (and (clock/running?*) (< n 5000)) (Thread/sleep 1) (recur (inc n))))
          (f (str *err*))))
      (finally (clock/stop!) (clock/pause!) (reset! world/world saved)))))

(defn- temp-dir []
  (str (java.nio.file.Files/createTempDirectory "crash" (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest a-crash-leaves-a-save-that-crashes-again
  (let [dir (temp-dir)
        w   (assoc (world/initial-world {:width 10 :height 10}) :clock 40)]
    (crash-at w dir
      (fn [told]
        (is (not (clock/running?*)))
        (is (clock/paused?*) "and whoever starts it again finds it paused, as ever")
        (is (= {:tick 42 :file (str dir "/crash-42.npy")} (dissoc (clock/crash) :error :who)))
        (is (re-find #"boom" (:error (clock/crash))))
        (is (re-find #"boom" told))
        (let [loaded (save/load! "crash-42")]
          (is (= (dissoc @world/world :schedule :kinds :item-cells)
                 (dissoc loaded :schedule :kinds :item-cells)))
          (is (thrown-with-msg? Exception #"boom" (simulation/tick loaded)) "the same again"))))
    (testing "a new start forgets it"
      (clock/start!)
      (is (nil? (clock/crash)))
      (clock/stop!))))

(deftest a-clock-that-was-stopped-does-not-crash-the-next-game
  (testing "its last tick outlives stop! and then throws, when another colony is there already"
    (let [saved @world/world
          dir   (temp-dir)
          began (promise)
          throw? (promise)
          err   (java.io.StringWriter.)]
      (clock/stop!)
      (try
        (binding [save/*save-dir* dir, *err* err]
          (with-redefs [simulation/tick (fn [w] (if (realized? began)
                                                  (update w :clock inc)
                                                  (do (deliver began true) @throw? (throw (ex-info "late" {})))))]
            (clock/start!)
            (clock/resume!)
            @began
            (clock/stop!)
            (clock/start!)
            (deliver throw? true)
            (loop [n 0] (when (and (not (re-find #"late" (str err))) (< n 3000)) (Thread/sleep 1) (recur (inc n))))
            (Thread/sleep 50)
            (is (re-find #"late" (str err)) "it is told")
            (is (nil? (clock/crash)))
            (is (clock/running?*))
            (is (not (clock/paused?*)))
            (is (empty? (.list (java.io.File. ^String dir))))))
        (finally (clock/stop!) (clock/pause!) (reset! world/world saved))))))

(deftest a-crash-that-cannot-be-saved-is-still-told
  (let [file (str (java.io.File/createTempFile "not-a-folder" ""))]
    (crash-at (world/initial-world {:width 10 :height 10}) file
      (fn [told]
        (is (re-find #"boom" told))
        (is (re-find #"could not be saved" told))
        (is (= 2 (:tick (clock/crash))))
        (is (nil? (:file (clock/crash))))))))

(deftest the-worlds-own-time-is-its-tick-count
  (is (= 0 (clock/world-ms {})))
  (is (= 1000 (clock/world-ms {:clock 30})) "a second is thirty ticks")
  (is (= 1033 (clock/world-ms {:clock 31})) "it moves with every tick"))
