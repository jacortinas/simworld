(ns sim.stats-test
  "Stats are pure derived numbers: base + Sum(trait offsets), floored. A trait-less
   pawn sits at the 1.0 baseline (so movement/construction timing is unchanged),
   traits nudge move-speed / work-speed, and the wiring actually changes play (a
   nimble pawn crosses cells faster, a hard-worker builds faster)."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs       :as defs]
   [sim.stats      :as stats]
   [sim.world      :as world]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.tick-delta :as td]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(deftest baseline-is-1
  (testing "a trait-less pawn sits at the 1.0 baseline for every stat"
    (let [p {:traits #{}}]
      (is (= 1.0 (stats/stat p :move-speed)))
      (is (= 1.0 (stats/stat p :work-speed-global)))
      (is (= 1.0 (stats/stat p :no-such-stat)) "an unknown stat defaults to 1.0"))))

(deftest traits-offset-stats
  (testing "trait :stat-offsets add to the base"
    (is (< 1.0 (stats/stat {:traits #{:nimble}} :move-speed))            "nimble is faster")
    (is (> 1.0 (stats/stat {:traits #{:slowpoke}} :move-speed))          "slowpoke is slower")
    (is (< 1.0 (stats/stat {:traits #{:hard-worker}} :work-speed-global)) "hard-worker works faster")
    (is (> 1.0 (stats/stat {:traits #{:lazy}} :work-speed-global))       "lazy works slower")))

(deftest stat-is-floored
  (testing "stacked negative offsets cannot drive a stat to zero/negative"
    (is (<= 0.1 (stats/stat {:traits #{:slowpoke :lazy}} :move-speed)))))

;; ---------------------------------------------------------------------------
;; Wiring: the stats actually change play, end to end.
;; ---------------------------------------------------------------------------

(defn- step [w pid]
  (td/apply-delta w (job/advance-delta w (entity/entity w pid))))

(defn- ticks-to-walk
  "Drive a pawn (with `traits`) on a go-to to `target`; return the tick count to
   complete, or :never."
  [traits target]
  (let [w0    (world/initial-world {:width 20 :height 5})
        [w p] (entity/spawn w0 (assoc (entity/make-pawn "p" [0 0]) :traits traits))
        pid   (:id p)
        w     (job/assign w pid (job/go-to target))]   ; primes the path
    (loop [w w n 0]
      (cond
        (job/complete? (:job (entity/entity w pid))) n
        (> n 5000) :never
        :else (recur (step w pid) (inc n))))))

(deftest nimble-pawn-walks-faster
  (testing "a nimble pawn completes a walk in fewer ticks than a baseline pawn"
    (let [base   (ticks-to-walk #{} [8 0])
          nimble (ticks-to-walk #{:nimble} [8 0])]
      (is (number? base))
      (is (number? nimble))
      (is (< nimble base) "nimble (move-speed > 1) arrives sooner"))))

(defn- ticks-to-build
  "Drive a builder (with `traits`) standing adjacent to a ready wall blueprint in
   the :build phase; return the tick count until it promotes to a built wall."
  [traits]
  (let [w0        (world/initial-world {:width 12 :height 12})
        [w1 b]    (entity/spawn w0 (assoc (entity/make-pawn "b" [4 5]) :traits traits))
        [w2 bp]   (entity/spawn w1 (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5}))
        pid (:id b) bid (:id bp)
        w   (entity/update-entity w2 pid assoc :job
                                  (assoc (job/construct bid [4 5]) :phase :build :state :in-progress))]
    (loop [w w n 0]
      (cond
        (entity/built? (entity/entity w bid)) n
        (> n 2000) :never
        :else (recur (step w pid) (inc n))))))

(deftest hard-worker-builds-faster
  (testing "a hard-worker completes a build in fewer ticks than a baseline pawn"
    (let [base (ticks-to-build #{})
          hw   (ticks-to-build #{:hard-worker})]
      (is (number? base))
      (is (number? hw))
      (is (< hw base) "hard-worker (work-speed > 1) finishes sooner"))))
