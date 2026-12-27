(ns sim.render.nap-test
  "The game lies still while the screen sleeps."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.clock      :as clock]
   [sim.render.nap :as nap]))

(deftest the-game-is-paused-while-the-screen-sleeps
  (let [paused? (clock/paused?*), state @#'nap/state, before @state
        sleeps? (atom false), looks (atom 0), s 1000000000]
    (try
      (reset! state {:looked nil :asleep? false})
      (with-redefs [nap/display-asleep? (fn [] (swap! looks inc) @sleeps?)
                    println             (constantly nil)]
        (clock/resume!)
        (is (= [false false false] (mapv nap/asleep? [0 1 (dec s)])))
        (is (= 1 @looks) "looked at once a second")
        (is (not (clock/paused?*)))
        (reset! sleeps? true)
        (is (nap/asleep? s))
        (is (clock/paused?*))
        (testing "whatever lets the clock go on meanwhile, such as a new map that is done"
          (clock/resume!)
          (is (nap/asleep? (inc s)))
          (is (clock/paused?*)))
        (testing "awake at the very next look, and still paused"
          (reset! sleeps? false)
          (is (not (nap/asleep? (+ 2 s))))
          (is (clock/paused?*))))
      (finally
        (reset! state before)
        (if paused? (clock/pause!) (clock/resume!))))))

(deftest a-screen-can-be-asked
  (is (boolean? (#'nap/display-asleep?))))
