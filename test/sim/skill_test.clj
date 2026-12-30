(ns sim.skill-test
  "Skill xp/level math is pure (governing, level-factor, work-speed, gain-xp),
   same discipline as sim.stats-test and sim.mood-test: a bare template pawn
   stays bit-identical, only an entry in :skills deviates. The final block
   wires it through a real job tick (the :construct :build phase, mirroring
   sim.construction-test's setup), so the xp landing on the pawn and the
   level-up log/thought aren't just asserted in isolation."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.calendar   :as calendar]
   [sim.defs       :as defs]
   [sim.skill      :as skill]
   [sim.log        :as log]
   [sim.world      :as world]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.simulation :as simulation]
   [sim.terms      :as terms]
   [sim.tick-delta :as td]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- fading "How skills fade under `option` of the house." [option]
  (:fading (terms/settled (assoc-in (terms/usual) [:house :skills] option))))

;; --- governing ---------------------------------------------------------

(deftest governing-inverts-skills-edn
  (testing "work type -> the skill whose :governs set contains it"
    (is (= :construction (skill/governing :build)))
    (is (= :mining        (skill/governing :mine)))
    (is (= :plants        (skill/governing :chop)))
    (is (nil? (skill/governing :haul)) "hauling trains no skill"))
  (testing "one skill at the most for each, or the answer would hang on their order"
    (is (apply distinct? (mapcat :governs (vals (defs/all :skill))))))
  (testing "and it follows the content when that is loaded anew"
    (defs/load-sources! {:skill [{:cooking {:label "Cooking" :governs #{:build}}}]})
    (is (= :cooking (skill/governing :build)))
    (is (nil? (skill/governing :mine)))
    (defs/load!)
    (is (= :construction (skill/governing :build)))))

;; --- level-factor --------------------------------------------------------

(deftest level-factor-neutral-when-untrained
  (testing "no :skills entry, or a nil skill-id, reads as neutral 1.0"
    (is (== 1.0 (skill/level-factor {} :construction)) "no entry for the skill")
    (is (== 1.0 (skill/level-factor {:skills {}} :construction)))
    (is (== 1.0 (skill/level-factor {:skills {:construction {:level 10}}} nil))
        "nil skill-id (ungoverned work) is always neutral")))

(deftest each-skill-has-its-own-speed-by-level
  (let [at (fn [skill-id lvl]
             (skill/level-factor {:skills {skill-id {:level lvl :passion :none :xp 0.0}}} skill-id))
        near? (fn [a b] (< (Math/abs (- (double a) (double b))) 1e-9))]
    (testing "level 8 is the 100% that work amounts are written for"
      (is (every? #(near? 1.0 (at % 8)) [:construction :mining :plants :intellectual])))
    (testing "a novice digs at a tenth, but builds at almost a third"
      (is (near? 0.1 (at :mining 0)))
      (is (near? 0.3 (at :construction 0))))
    (is (near? 2.44 (at :mining 20)))))

;; --- work-speed ------------------------------------------------------------

(deftest work-speed-bare-pawn-is-1
  (testing "no :skills, no :traits: bit-identical to the pre-skills 1.0 speed"
    (is (== 1.0 (skill/work-speed nil {} :build)))))

(deftest work-speed-scales-with-skill-level
  (let [pawn {:skills {:construction {:level 20 :passion :none :xp 0.0}}}]
    (is (== 2.05 (skill/work-speed nil pawn :build)))))

(deftest hurt-hands-and-eyes-slow-the-work-that-needs-them
  (let [near?    (fn [a b] (< (Math/abs (- (double a) (double b))) 1e-9))
        lost     (fn [part] {:health [{:def :missing :part part :severity 30.0 :age 90000 :tended? true}]})
        one-arm  (lost :left-arm)
        one-eyed (lost :left-eye)]
    (testing "one arm gone: building at half, a researcher only a quarter slower"
      (is (near? 0.5 (skill/work-speed nil one-arm :build)))
      (is (near? 0.75 (skill/work-speed nil one-arm :research))))
    (testing "one eye gone: worse for a miner than for a builder"
      (is (< (skill/work-speed nil one-eyed :mine) (skill/work-speed nil one-eyed :build) 1.0)))
    (is (near? 1.0 (skill/work-speed nil one-eyed :haul)) "hauling takes no eyes")))

(deftest work-speed-ignores-skills-for-ungoverned-work
  (testing "hauling has no governing skill, so a skilled pawn still runs at 1.0"
    (let [pawn {:skills {:construction {:level 20 :passion :none :xp 0.0}}}]
      (is (== 1.0 (skill/work-speed nil pawn :haul))))))

;; --- gain-xp -----------------------------------------------------------

(deftest gain-xp-nil-when-untrained
  (testing "no entry for the skill: nothing to train, nil"
    (is (nil? (skill/gain-xp {:skills {}} :construction)))
    (is (nil? (skill/gain-xp {:skills {:mining {:level 5 :passion :none :xp 0.0}}} :construction)))))

(deftest the-top-level-banks-xp-but-never-levels
  (let [{:keys [skills leveled?]}
        (skill/gain-xp {:skills {:construction {:level 20 :passion :major :xp 29998.9}}} :construction)]
    (is (false? leveled?))
    (is (= 20 (get-in skills [:construction :level])))
    (is (== 29999.0 (get-in skills [:construction :xp])))))

(deftest gain-xp-scales-by-passion
  (testing "half a point per tick of building, times 0.35 / 1.0 / 1.5"
    (doseq [[passion xp] {:none 0.175 :minor 0.5 :major 0.75}]
      (is (== xp (-> {:skills {:construction {:level 0 :passion passion :xp 0.0}}}
                     (skill/gain-xp :construction)
                     (get-in [:skills :construction :xp])))))))

;; Talking teaches a few points at a time, and no work type governs it.
(deftest some-things-teach-all-at-once
  (let [talk (fn [entry] (get-in (skill/gain-xp {:skills {:social (merge {:level 0 :passion :minor :xp 0.0} entry)}} :social 10)
                                 [:skills :social :xp]))]
    (is (== 10.0 (talk nil)))
    (is (== 15.0 (talk {:passion :major})))
    (is (== 2.0 (talk {:xp-today 4001.0})) "which counts toward a full day like any other")))

(deftest gain-xp-levels-up-and-carries-remainder
  (testing "xp crossing the level-0 threshold (1000) levels up, remainder carries"
    (let [skills {:construction {:level 0 :passion :minor :xp 999.75}}
          {:keys [skills leveled? passion]} (skill/gain-xp {:skills skills} :construction)]
      (is (true? leveled?))
      (is (= :minor passion))
      (is (= 1 (get-in skills [:construction :level])))
      (is (== 0.25 (get-in skills [:construction :xp]))))))

(deftest gain-xp-below-threshold-does-not-level
  (testing "xp short of the threshold: level unchanged, leveled? false"
    (let [skills {:construction {:level 0 :passion :minor :xp 50.0}}
          {:keys [skills leveled?]} (skill/gain-xp {:skills skills} :construction)]
      (is (false? leveled?))
      (is (= 0 (get-in skills [:construction :level])))
      (is (== 50.5 (get-in skills [:construction :xp]))))))

(deftest xp-to-level-climbs-in-two-slopes
  (is (= [1000.0 5000.0 10000.0 12000.0 30000.0]
         (map skill/xp-to-level [0 4 9 10 19]))))

(deftest a-day-can-only-teach-so-much
  (testing "past 4000 xp in one skill the rest of the day teaches a fifth, until midnight"
    (let [gain   (fn [skills] (- (get-in (:skills (skill/gain-xp {:skills skills} :mining)) [:mining :xp])
                                 (get-in skills [:mining :xp])))
          fresh  {:mining {:level 9 :passion :minor :xp 0.0}}
          sated  {:mining {:level 9 :passion :minor :xp 0.0 :xp-today 4001.0}}]
      (is (== 0.14 (gain fresh)))
      (is (< (Math/abs (- 0.028 (double (gain sated)))) 1e-9))
      (is (== 0.14 (gain (skill/fade sated 0.0 true (fading :fade))))))))

(deftest the-day-of-learning-starts-at-midnight
  (let [w     (-> (world/initial-world {})
                  (assoc :clock (- (calendar/tick-of 1 0) 200) :storyteller {:def :nobody})
                  (entity/add-entity (assoc (entity/make-pawn "P" [2 2]) :skills
                                            {:mining {:level 5 :passion :none :xp 0.0 :xp-today 4500.0}})))
        w'    (->> (iterate simulation/tick w)
                   (drop-while #(get-in (first (entity/pawns %)) [:skills :mining :xp-today]))
                   first)]
    (is (<= (calendar/tick-of 1 0) (:clock w') (+ 125 (calendar/tick-of 1 0))))))

(deftest a-high-skill-fades-while-unused
  (let [days (fn [option n level xp]
              (:mining (nth (iterate #(skill/fade % (/ 1.0 240) false (fading option))
                                     {:mining {:level level :passion :none :xp xp}})
                            (* n 240))))
        day  (partial days :fade 1)]
    (is (== 500.0 (:xp (day 9 500.0))) "below level 10 nothing is forgotten")
    (is (< 469.9 (:xp (day 10 500.0)) 470.1))
    (testing "a day costs an idle master 3600, and 1000 below zero the level goes"
      (let [{:keys [level xp]} (day 20 0.0)]
        (is (= 19 level))
        (is (< 26000.0 xp 28000.0))))
    (testing "the house may have it otherwise"
      (is (= {:level 20 :passion :none :xp 500.0} (days :never-fade 60 20 500.0)) "nothing is ever forgotten")
      (let [{:keys [level xp]} (days :keep-level 60 20 5000.0)]
        (is (= [20 0.0] [level xp]) "the xp goes, and the level stays"))
      (is (= -400.0 (:xp (days :keep-level 1 20 -400.0))) "what was lost before that is not given back"))))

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
      (is (== 0.75 xp) "major passion: 0.5 x 1.5 for one work tick"))))

(deftest work-tick-level-up-logs
  (testing "a work tick that crosses the threshold levels the pawn up and logs it"
    (let [[w0 pid _bid] (build-scene {:construction {:level 0 :passion :major :xp 999.5}})
          w1 (step w0 pid)
          pawn' (entity/entity w1 pid)]
      (is (= 1 (get-in pawn' [:skills :construction :level])) "999.5 + 0.75 crosses 1000")
      (is (seq (log/of-type w1 :skill/level-up)) ":skill/level-up was logged"))))
