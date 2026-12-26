(ns sim.ui.environment-test
  "The environment cluster's pure content: the incident readout (including the
   stale-entry trap the storyteller's lazy pruning creates) and the tick-rate
   sampler. The panel draw is the GL edge."
  (:require
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.defs          :as defs]
   [sim.ui.environment :as env]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- world-at [clock incidents]
  {:clock clock :active-incidents incidents})

(deftest rows-report-a-calm-world-as-clear
  (let [rows (env/panel-rows (world-at 0 []) 60 30)]
    (is (= 2 (count rows)) "the panel is a fixed height, so the row count is fixed")
    (is (= {:type :note :s "Clear"} (first rows)))
    (is (= "60 fps  30 tps" (:s (second rows))))))

(deftest a-running-incident-is-reported-by-its-content-label
  (let [rows (env/panel-rows (world-at 500 [{:def :cold-snap :until 999}]) 60 30)]
    (is (= "Cold snap" (:s (first rows))) "the label comes from incidents.edn")
    (is (= :text (:type (first rows))) "a live condition is a text row, not a dim note")))

(deftest a-finished-incident-is-not-reported
  (testing "the stale-entry trap: :active-incidents is only pruned every 600
            ticks, so the widget must filter on :until itself or show a cold snap
            for up to twenty seconds after it ends"
    (let [w (world-at 1500 [{:def :cold-snap :until 999}])]
      (is (= [] (env/active-incidents w)))
      (is (nil? (env/conditions-label w)))
      (is (= "Clear" (:s (first (env/panel-rows w 60 30))))))))

(deftest an-unknown-incident-def-degrades-to-no-row
  (let [w (world-at 10 [{:def :made-up-disaster :until 999}])]
    (is (nil? (env/conditions-label w)) "a dangling def contributes nothing, never throws")
    (is (= "Clear" (:s (first (env/panel-rows w 60 30)))))))

(deftest several-incidents-share-one-line
  (let [w (world-at 10 [{:def :cold-snap :until 999} {:def :cold-snap :until 500}])]
    (is (= "Cold snap, Cold snap" (env/conditions-label w))
        "the panel height is fixed, so conditions join onto one line")))

;; --- tick-rate sampler -----------------------------------------------------

(deftest sample-tps-primes-then-holds-then-recomputes
  (let [primed (env/sample-tps {} 1000 0)]
    (is (= {:last-ms 1000 :last-tick 0 :tps 0.0} primed) "the first call sets a baseline")
    (testing "inside the window the previous value is returned untouched"
      (is (= primed (env/sample-tps primed 1500 15))))
    (testing "once the window elapses a fresh rate is computed from real deltas"
      (let [s (env/sample-tps primed 2000 30)]
        (is (= 2000 (:last-ms s)))
        (is (= 30 (:last-tick s)))
        (is (< (Math/abs (- 30.0 (double (:tps s)))) 1e-9) "30 ticks in 1.0 s = 30 tps")))
    (testing "a paused sim reads zero rather than going stale"
      (is (== 0.0 (double (:tps (env/sample-tps primed 2000 0))))))
    (testing "another world, whose clock is back at the start, is no negative speed"
      (is (= {:last-ms 9000 :last-tick 0 :tps 0.0}
             (env/sample-tps {:last-ms 1000 :last-tick 8000 :tps 90.0} 9000 0))))))

(deftest panel-rect-sits-in-its-column-slot
  (let [[x y w h] (env/panel-rect 800 600)]
    (is (= 190 w))
    (is (= 56.0 (double y)) "the :environment slot: pad 8 + offset 48")
    (is (= 792.0 (+ (double x) (double w))) "right-pinned at pad")
    (is (= 70 h) "fixed height, matching the sim.ui.layout column entry")))
