(ns sim.render.pace-test
  "When the next frame begins."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.render.pace :as pace])
  (:import
   (com.badlogic.gdx Gdx Graphics)))

(deftest a-frame-lasts-as-many-refreshes-as-still-make-sixty-a-second
  (is (= [1 1 1 2 2 4] (mapv #(pace/refreshes-each (/ 1e9 %)) [59.976 60 75 120 144 240])))
  (is (= 1 (pace/refreshes-each (/ 1e9 30))) "a slow screen gets one for each"))

(defn- run
  "Slots of `n` frames, each taking the next of `costs`, on a screen that refreshed at 0 and every
   `period`. Drawing begins as soon as next-start says."
  [n period costs]
  (loop [now 3.0, last-slot nil, costs (cycle costs), out []]
    (if (= n (count out))
      out
      (let [refresh     (* period (Math/floor (/ now period)))
            [wait slot] (pace/next-start now refresh period last-slot)
            begins      (+ now wait)]
        (recur (+ begins (first costs)) slot (rest costs) (conj out [begins (Math/round (double (/ slot period)))]))))))

(deftest one-frame-for-each-refresh
  (let [frames (run 50 16.673e6 [3e6 9e6 14e6])]
    (is (= (range 50) (map second frames)))
    (is (every? #(< (Math/abs (- (first %) (* 16.673e6 (second %)))) 1.0) (rest frames))
        "each begins right at a refresh, whatever the last one cost")))

(deftest every-second-refresh-of-a-fast-screen
  (is (= (range 0 40 2) (map second (run 20 8.333e6 [3e6 9e6 14e6])))))

(deftest a-slow-frame-is-followed-at-once
  (let [[a b c d] (run 4 16e6 [5e6 20e6 5e6 5e6])]
    (is (= [16e6 1] b))
    (testing "in the middle of a refresh, to be ready for the next"
      (is (= [36e6 2] c)))
    (is (= [48e6 3] d) "and then in step again")))

(deftest a-screen-that-goes-to-sleep-does-not-end-the-game
  (let [before Gdx/graphics, asked (atom 0)]
    (try
      (doseq [trouble [#(NullPointerException. "videoMode is null") #(ArrayIndexOutOfBoundsException. "no monitors")]]
        (set! Gdx/graphics (proxy [Graphics] [] (getMonitor [] (swap! asked inc) (throw (trouble)))))
        (is (nil? (#'pace/window-display))))
      (is (= 2 @asked))
      (finally (set! Gdx/graphics before)))))
