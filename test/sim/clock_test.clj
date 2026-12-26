(ns sim.clock-test
  "The clock under overload: ticks that cost more than their interval must not
   bank a debt, delay a pause, or let a stopped thread come back to life. Each
   test swaps simulation/tick for a cheap stand-in, so no colony is simulated."
  (:require
   [clojure.test   :refer [deftest is testing]]
   [sim.clock      :as clock]
   [sim.letters    :as letters]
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

(deftest the-worlds-own-time-is-its-tick-count
  (is (= 0 (clock/world-ms {})))
  (is (= 1000 (clock/world-ms {:clock 30})) "a second is thirty ticks")
  (is (= 1033 (clock/world-ms {:clock 31})) "it moves with every tick"))
