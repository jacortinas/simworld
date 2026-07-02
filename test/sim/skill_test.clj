(ns sim.skill-test
  "Skill xp/level math is pure (governing, level-factor, work-speed, gain-xp),
   same discipline as sim.stats-test and sim.mood-test: a bare template pawn
   stays bit-identical, only an entry in :skills deviates. The final block
   wires it through a real job tick (the :construct :build phase, mirroring
   sim.construction-test's setup), so the xp landing on the pawn and the
   level-up log/thought aren't just asserted in isolation."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs       :as defs]
   [sim.skill      :as skill]
   [sim.log        :as log]
   [sim.world      :as world]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.tick-delta :as td]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

;; --- governing ---------------------------------------------------------

(deftest governing-inverts-skills-edn
  (testing "work type -> the skill whose :governs set contains it"
    (is (= :construction (skill/governing :build)))
    (is (= :mining        (skill/governing :mine)))
    (is (= :plants        (skill/governing :chop)))
    (is (nil? (skill/governing :haul)) "hauling trains no skill")))

;; --- level-factor --------------------------------------------------------

(deftest level-factor-neutral-when-untrained
  (testing "no :skills entry, or a nil skill-id, reads as neutral 1.0"
    (is (== 1.0 (skill/level-factor {} :construction)) "no entry for the skill")
    (is (== 1.0 (skill/level-factor {:skills {}} :construction)))
    (is (== 1.0 (skill/level-factor {:skills {:construction {:level 10}}} nil))
        "nil skill-id (ungoverned work) is always neutral")))

(deftest level-factor-scales-with-level
  (testing "0.5 at level 0, 1.0 at 10, 1.5 at 20"
    (let [pawn (fn [lvl] {:skills {:construction {:level lvl :passion :none :xp 0.0}}})]
      (is (== 0.5 (skill/level-factor (pawn 0) :construction)))
      (is (== 1.0 (skill/level-factor (pawn 10) :construction)))
      (is (== 1.5 (skill/level-factor (pawn 20) :construction))))))

;; --- work-speed ------------------------------------------------------------

(deftest work-speed-bare-pawn-is-1
  (testing "no :skills, no :traits: bit-identical to the pre-skills 1.0 speed"
    (is (== 1.0 (skill/work-speed {} :build)))))

(deftest work-speed-scales-with-skill-level
  (testing "a level-20 construction pawn works 1.5x speed"
    (let [pawn {:skills {:construction {:level 20 :passion :none :xp 0.0}}}]
      (is (== 1.5 (skill/work-speed pawn :build))))))

(deftest work-speed-ignores-skills-for-ungoverned-work
  (testing "hauling has no governing skill, so a skilled pawn still runs at 1.0"
    (let [pawn {:skills {:construction {:level 20 :passion :none :xp 0.0}}}]
      (is (== 1.0 (skill/work-speed pawn :haul))))))

;; --- gain-xp -----------------------------------------------------------

(deftest gain-xp-nil-when-untrained
  (testing "no entry for the skill: nothing to train, nil"
    (is (nil? (skill/gain-xp {} :construction)))
    (is (nil? (skill/gain-xp {:mining {:level 5 :passion :none :xp 0.0}} :construction)))))

(deftest gain-xp-nil-at-cap
  (testing "a level-20 (max-level) skill has stopped accruing xp"
    (is (nil? (skill/gain-xp {:construction {:level 20 :passion :major :xp 0.0}} :construction)))))

(deftest gain-xp-scales-by-passion
  (testing "passion multiplies the per-tick xp gain: 0.35 / 1.0 / 1.5"
    (let [skills {:construction {:level 0 :passion :none :xp 0.0}}
          {:keys [skills leveled?]} (skill/gain-xp skills :construction)]
      (is (== 0.35 (get-in skills [:construction :xp])))
      (is (false? leveled?))))
  (let [skills {:construction {:level 0 :passion :minor :xp 0.0}}
        {:keys [skills]} (skill/gain-xp skills :construction)]
    (is (== 1.0 (get-in skills [:construction :xp]))))
  (let [skills {:construction {:level 0 :passion :major :xp 0.0}}
        {:keys [skills]} (skill/gain-xp skills :construction)]
    (is (== 1.5 (get-in skills [:construction :xp])))))

(deftest gain-xp-levels-up-and-carries-remainder
  (testing "xp crossing the level-0 threshold (100.0) levels up, remainder carries"
    (let [skills {:construction {:level 0 :passion :minor :xp 99.5}}
          {:keys [skills leveled? passion]} (skill/gain-xp skills :construction)]
      (is (true? leveled?))
      (is (= :minor passion))
      (is (= 1 (get-in skills [:construction :level])))
      (is (< (Math/abs (- 0.5 (get-in skills [:construction :xp]))) 1e-9)
          "99.5 + 1.0 - 100.0 = 0.5 carries into the new level"))))

(deftest gain-xp-below-threshold-does-not-level
  (testing "xp short of the threshold: level unchanged, leveled? false"
    (let [skills {:construction {:level 0 :passion :minor :xp 50.0}}
          {:keys [skills leveled?]} (skill/gain-xp skills :construction)]
      (is (false? leveled?))
      (is (= 0 (get-in skills [:construction :level])))
      (is (== 51.0 (get-in skills [:construction :xp]))))))

(deftest xp-to-level-ramps-linearly
  (testing "level 0 needs 100.0, level 19 (the last rung to cap) needs 2000.0"
    (is (== 100.0 (skill/xp-to-level 0)))
    (is (== 2000.0 (skill/xp-to-level 19)))))

;; --- integration: xp lands through a real :construct job tick --------------

(defn- step [w pid]
  (td/apply-delta w (job/advance-delta w (entity/entity w pid))))

(defn- build-scene
  "A builder (with `skills`) standing adjacent to a ready wall blueprint, job
   already fast-forwarded to the :build phase (mirrors sim.stats-test's
   ticks-to-build / sim.construction-test's blueprint setup, minus the
   go-to-site walk since the xp assertion only needs one :build tick)."
  [skills]
  (let [w0      (world/initial-world {:width 12 :height 12})
        [w1 b]  (entity/spawn w0 (assoc (entity/make-pawn "b" [4 5]) :skills skills))
        [w2 bp] (entity/spawn w1 (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5}))
        pid (:id b) bid (:id bp)
        w   (entity/update-entity w2 pid assoc :job
                                  (assoc (job/construct bid [4 5]) :phase :build :state :in-progress))]
    [w pid bid]))

(deftest work-tick-grants-skill-xp-through-the-job-layer
  (testing "one :build work tick grants the governing skill (construction) xp
            scaled by passion, landing on the pawn via a real job/advance-delta"
    (let [[w0 pid _bid] (build-scene {:construction {:level 0 :passion :major :xp 0.0}})
          w1 (step w0 pid)
          xp (get-in (entity/entity w1 pid) [:skills :construction :xp])]
      (is (< (Math/abs (- 1.5 xp)) 1e-9) "major passion: 1.5 xp for one work tick"))))

(deftest work-tick-level-up-logs-and-adds-passion-thought
  (testing "a work tick that crosses the threshold levels the pawn up, logs
            :skill/level-up, and (since the skill is a passion, not :none)
            adds a :passion-leveled memory thought"
    (let [[w0 pid _bid] (build-scene {:construction {:level 0 :passion :major :xp 99.0}})
          w1 (step w0 pid)
          pawn' (entity/entity w1 pid)]
      (is (= 1 (get-in pawn' [:skills :construction :level])) "99.0 + 1.5 crosses 100.0")
      (is (some #(= :passion-leveled (:def %)) (:thoughts pawn'))
          "leveling a passion skill adds the catharsis-style mood thought")
      (is (seq (log/of-type w1 :skill/level-up)) ":skill/level-up was logged"))))
