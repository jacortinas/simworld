(ns research.research-test
  "Research end to end: choosing, the bench job, finishing, ideas and what is locked."
  (:require
   [clojure.string :as str]
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [research.research :as research]
   [sim.alerts     :as alerts]
   [sim.defs       :as defs]
   [sim.entity     :as entity]
   [sim.job        :as job]
   [sim.letters    :as letters]
   [sim.moment     :as moment]
   [sim.mood       :as mood]
   [sim.simulation :as simulation]
   [sim.think      :as think]
   [sim.tick-delta :as td]
   [sim.world      :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- base [] (world/initial-world {:width 12 :height 12}))
(defn- add [w e] (entity/add-entity w e))
(defn- pawn [w nm] (first (filter #(= nm (:name %)) (entity/pawns w))))
(defn- with-bench [w] (add w (entity/make-built :research-bench [5 5])))

;; --- choosing and locks ----------------------------------------------------

(deftest choosing-a-node
  (let [w (research/choose (base) :stonework)]
    (is (= :stonework (research/current w)))
    (is (nil? (research/current (research/choose w nil))) "and stopping")
    (is (= w (research/choose w :no-such-node)) "a node that does not exist is ignored")
    (is (nil? (research/current (research/finish w :stonework))))
    (is (nil? (research/current (research/choose (research/finish w :stonework) :stonework)))
        "a finished node cannot be chosen again")))

(deftest prerequisites-hold-a-node-back
  (with-redefs [research/node-of {:a {:label "A" :points 10 :unlocks [:wall]}
                               :b {:label "B" :points 10 :unlocks [:bed] :requires [:a]}}]
    (let [w (base)]
      (is (not (research/available? w :b)))
      (is (= [:a] (research/missing w :b)))
      (is (= w (research/choose w :b)))
      (is (research/available? (research/finish w :a) :b)))))

(deftest a-node-locks-what-it-unlocks
  (let [w (base)]
    (is (= :stonework (research/locked-by w :wall)))
    (is (= :carpentry (research/locked-by w :bed)))
    (is (nil? (research/locked-by w :wood-wall)) "known from the start")
    (is (nil? (research/locked-by (research/finish w :stonework) :wall)))
    (is (= :carpentry (research/locked-by (research/finish w :stonework) :bed)))))

;; --- the job ---------------------------------------------------------------

(deftest a-colonist-researches-at-the-bench
  (let [w  (-> (base) with-bench (add (entity/make-pawn "Mira" [2 2]))
               (research/choose :stonework))
        w' (run w 400)
        p  (pawn w' "Mira")]
    (is (= :research (get-in p [:job :type])))
    (is (= 4 (second (:pos p))) "stands behind the bench, facing the player over it")
    (is (contains? #{5 6} (first (:pos p))))
    (is (pos? (research/points w' :stonework)))
    (testing "nothing chosen, or no bench: nobody researches"
      (is (not= :research (get-in (pawn (run (research/choose w nil) 400) "Mira") [:job :type])))
      (is (zero? (research/points (run (-> (base) (add (entity/make-pawn "Mira" [2 2]))
                                           (research/choose :stonework)) 400)
                                  :stonework))))))

(deftest a-bench-seats-one
  (let [w  (-> (base) with-bench
               (add (entity/make-pawn "Mira" [2 2]))
               (add (entity/make-pawn "Bo" [3 2]))
               (research/choose :stonework))
        at-bench (fn [w] (count (filter #(= :research (get-in % [:job :type])) (entity/pawns w))))]
    (is (= 1 (at-bench (run w 400))))
    (is (= 2 (at-bench (run (add w (entity/make-built :research-bench [8 8])) 400))))))

(deftest speed-and-training-follow-the-intellectual-skill
  (let [at    (fn [level]
                (-> (base) with-bench
                    (add (assoc (entity/make-pawn "Mira" [5 4])
                                :skills {:intellectual {:level level :passion :minor :xp 0.0}}))
                    (research/choose :stonework)
                    (run 600)))
        slow  (at 0)
        quick (at 20)]
    (is (< (* 2 (research/points slow :stonework)) (research/points quick :stonework)))
    (is (pos? (get-in (pawn slow "Mira") [:skills :intellectual :xp])))))

(deftest a-session-ends-so-that-a-researcher-can-eat
  (let [w (-> (base) with-bench
              (add (assoc-in (entity/make-pawn "Mira" [5 4]) [:needs :food] 0.4))
              (add (entity/make-item :food [1 1]))
              (research/choose :stonework)
              (run 1500))]
    (is (< 500 (research/points w :stonework)) "hard at work, not hungry yet")
    (is (seq (entity/items w)))
    (is (empty? (entity/items (run w 3000))) "gets up and eats once hungry")))

(deftest finishing-opens-the-building-and-says-so
  (let [w  (-> (base) with-bench (add (entity/make-pawn "Mira" [5 4]))
               (research/choose :stonework)
               (assoc-in [:research :points :stonework] 11990.0)
               (run 400))
        l  (last (letters/letters w))]
    (is (research/done? w :stonework))
    (is (nil? (research/locked-by w :wall)))
    (is (nil? (research/current w)))
    (is (= "Research done: Stonework" (letters/title l)))
    (is (str/includes? (letters/body l) "New to the colony: Stone wall."))
    (is (not= :research (get-in (pawn w "Mira") [:job :type])) "and the bench is left")))

(deftest switching-keeps-the-work-already-done
  (let [w (-> (base) (research/choose :stonework)
              (td/apply-delta (td/delta (research/work-ops :stonework 120.5 1)))
              (research/choose :carpentry)
              (td/apply-delta (td/delta (research/work-ops :carpentry 3.0 1))))]
    (is (= 120.5 (research/points w :stonework)))
    (is (= 3.0 (research/points w :carpentry)))))

;; --- ideas -----------------------------------------------------------------

(defn- mined [w id n] (reduce (fn [w _] (moment/deed-done w :rock-mined id)) w (range n)))

(deftest an-idea-comes-to-whoever-did-the-most
  (let [w0 (-> (base) (add (entity/make-pawn "Mira" [2 2])) (add (entity/make-pawn "Bo" [3 3])))
        [mira bo] (map :id (entity/pawns w0))
        almost (-> w0 (mined mira 7) (mined bo 12))]
    (is (nil? (research/idea (run almost 130) :stonework)) "19 is not 20")
    (let [w (run (mined almost mira 1) 130)
          l (last (letters/letters w))]
      (is (= {:by "Bo" :pawn bo} (research/idea w :stonework)))
      (is (= 8400.0 (research/cost w :stonework)) "30% off")
      (is (= "Idea: Bo, Stonework" (letters/title l)))
      (is (str/starts-with? (letters/body l) "Bo has swung a pick"))
      (is (= [bo] (:targets l)))
      (is (some #(= :had-idea (:def %)) (mood/memory-thoughts (entity/entity w bo))))
      (testing "once only"
        (is (= 1 (count (filter #(= :idea (:def %)) (letters/letters (run (mined w mira 50) 260))))))))
    (testing "the dead have no ideas: the next most does"
      (is (= mira (:pawn (-> (mined almost mira 1) (entity/remove-entity bo) (run 130)
                             (research/idea :stonework))))))
    (testing "a finished node wants none"
      (is (empty? (letters/letters (assoc (run (mined (research/finish almost :stonework) bo 9) 130)
                                          :letters [])))))))

(deftest an-idea-can-finish-a-node-on-the-spot
  (let [w0 (-> (base) (add (entity/make-pawn "Mira" [2 2])) (research/choose :stonework)
               (assoc-in [:research :points :stonework] 9000.0))
        id (:id (pawn w0 "Mira"))]
    (is (not (research/done? (run w0 130) :stonework)))
    (is (research/done? (run (mined w0 id 20) 130) :stonework) "9000 of 8400")))

(deftest people-bring-ideas-with-them
  (let [miner (assoc (entity/make-pawn "Mira" [2 2]) :backstory {:childhood :bookworm :adulthood :miner})
        w     (add (base) miner)
        w     (research/bring-ideas w (:id (pawn w "Mira")))
        l     (last (letters/letters w))]
    (is (= "Mira" (:by (research/idea w :stonework))))
    (is (str/includes? (letters/body l) "Mira did this kind of work before coming here (Deep Miner)"))
    (is (not (str/includes? (letters/body l) "{")) "every blank is filled")
    (testing "a second miner adds nothing"
      (let [w2 (add w (assoc miner :name "Bo"))]
        (is (= w2 (research/bring-ideas w2 (:id (pawn w2 "Bo")))))))
    (testing "somebody without one brings none"
      (let [w2 (add (base) (assoc miner :backstory {:adulthood :cook}))]
        (is (= w2 (research/bring-ideas w2 (:id (pawn w2 "Mira")))))))))

(deftest starting-colonists-bring-theirs
  (let [tiles (for [x (range 10) y (range 4)] [x y])
        w     (world/seed-colony (world/initial-world {:width 12 :height 12}) 5 tiles)]
    (is (some #(= :miner (get-in % [:backstory :adulthood])) (entity/pawns w)) "forty people, one miner at least")
    (is (some? (research/idea w :stonework)))))

(deftest an-unregistered-deed-is-refused
  (is (thrown? AssertionError (moment/deed-ops :no-such-deed 1))))

;; --- around it -------------------------------------------------------------

(deftest an-idle-bench-raises-a-note
  (let [note (fn [w] (first (filter #(= :no-research (:id %)) (alerts/alerts w))))
        w    (with-bench (base))]
    (is (nil? (note (base))) "no bench, nothing to say")
    (is (= :research (:go (note w))))
    (is (nil? (note (research/choose w :stonework))))
    (is (nil? (note (reduce research/finish w (research/nodes)))) "nothing left to choose")))

(deftest research-is-a-work-type-the-player-can-switch-off
  (is (some #{:research} (map :id (think/work-types))))
  (let [w (-> (base) with-bench
              (add (assoc (entity/make-pawn "Mira" [2 2]) :work-priorities {:research 0}))
              (research/choose :stonework))]
    (is (zero? (research/points (run w 400) :stonework)))))

(deftest parallel-research-equals-sequential
  (let [w  (reduce (fn [w i] (-> w
                                 (add (entity/make-built :research-bench [(* 3 i) 5]))
                                 (add (entity/make-pawn (str "p" i) [(* 3 i) 4]))))
                   (research/choose (world/initial-world {:width 40 :height 12}) :stonework)
                   (range 10))
        w  (run w 200)
        f  (fn [w p] (job/advance-delta w p))
        at (filter :job (entity/pawns w))]
    (is (= 10 (count (filter #(= :research (get-in % [:job :type])) at))))
    (is (= (:research (td/reconcile-sequential w f)) (:research (td/reconcile-parallel w f))))))
