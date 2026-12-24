(ns sim.pawngen-test
  "Pawn generation must be DETERMINISTIC (same seed -> same colonist), produce
   well-formed fields (gender, age in range, 1-3 non-conflicting traits, every
   skill rolled with a level/passion), and honor backstory skill-gain biases."
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.set  :as set]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.world   :as world]
   [sim.pawngen :as pawngen]))

(deftest generate-is-deterministic
  (testing "the same rng state yields the same colonist; different seeds differ"
    (let [[a _] (pawngen/generate 12345)
          [b _] (pawngen/generate 12345)
          [c _] (pawngen/generate 99999)]
      (is (= a b) "same seed reproduces every field")
      (is (not= a c) "a different seed produces a different colonist"))))

(deftest fields-are-well-formed
  (let [[f _] (pawngen/generate 7)]
    (testing "gender, age, name"
      (is (#{:male :female} (:gender f)))
      (is (<= 19 (:age f) 65))
      (is (re-find #"\S \S" (:name f)) "name is 'First Last'"))
    (testing "backstory: a valid childhood + adulthood"
      (is (= :childhood (:slot (defs/backstory (get-in f [:backstory :childhood])))))
      (is (= :adulthood (:slot (defs/backstory (get-in f [:backstory :adulthood]))))))
    (testing "traits: 1-3, distinct, non-conflicting, all real"
      (let [ts (:traits f)]
        (is (set? ts))
        (is (<= 1 (count ts) 3))
        (is (every? defs/trait ts) "every trait id is defined")
        (doseq [t ts]
          (is (empty? (set/intersection ts (:conflicts (defs/trait t))))
              "no chosen trait conflicts with another chosen trait"))))
    (testing "skills: every defined skill rolled with a level 0-20 and a passion"
      (let [sk (:skills f)]
        (is (= (set (keys (defs/all :skill))) (set (keys sk))) "all skills present")
        (doseq [[_ {:keys [level passion xp]}] sk]
          (is (<= 0 level 20))
          (is (#{:none :minor :major} passion))
          (is (= 0.0 xp)))))))

(deftest backstory-gain-floors-the-skill
  (testing "a backstory skill-gain is a floor on that skill (level = base + gain,
            base >= 0). Soldiers gain shooting +3, and no childhood touches
            shooting, so every soldier's shooting is at least 3."
    (let [soldiers (for [seed (range 300)
                         :let [[f _] (pawngen/generate seed)]
                         :when (= :soldier (get-in f [:backstory :adulthood]))]
                     f)]
      (is (seq soldiers) "the sample hit some soldiers")
      (is (every? #(>= (get-in % [:skills :shooting :level]) 3) soldiers)
          "every soldier's shooting is at least the +3 gain"))))

(deftest colonists-arrive-a-little-tired-and-not-in-step
  (let [needs (for [seed (range 30)] (:needs (first (pawngen/pawn seed [0 0]))))]
    (is (every? #(= 0.8 (:food %)) needs))
    (is (every? #(<= 0.9 (:rest %) 1.0) needs))
    (is (< 25 (count (set (map :rest needs)))))
    (is (= needs (for [seed (range 30)] (:needs (first (pawngen/pawn seed [0 0]))))))))

(deftest pawn-builds-a-colonist-entity
  (testing "pawngen/pawn yields an id-less colonist entity carrying the generated fields"
    (let [[p _] (pawngen/pawn 42 [3 4])]
      (is (= :pawn (:kind p)))
      (is (= :colonist (:def p)))
      (is (= [3 4] (:pos p)))
      (is (nil? (:id p)) "id-less until add (mint-at-add)")
      (is (string? (:name p)))
      (is (seq (:traits p)) "generated traits overwrote the empty template")
      (is (seq (:skills p)) "generated skills overwrote the empty template"))))

(deftest seed-colony-generates-reproducible-colonists
  (testing "the PURE world/seed-colony adds one generated colonist per tile from a
            NUMERIC seed, deterministically (regression: the seed must be a number,
            not a keyword, or rng/derive-seed-style casts blow up)"
    (let [w0    (world/initial-world {:width 20 :height 20 :seed 123})
          tiles [[5 5] [6 6] [7 7]]
          w1    (world/seed-colony w0 123 tiles)
          w2    (world/seed-colony w0 123 tiles)
          pawns (entity/pawns w1)]
      (is (= 3 (count pawns)) "one colonist per tile")
      (is (every? :name pawns))
      (is (every? #(seq (:traits %)) pawns) "each colonist is generated (has traits)")
      (is (every? #(seq (:skills %)) pawns) "each colonist has skills")
      (is (= (map :name pawns) (map :name (entity/pawns w2)))
          "same seed reproduces the same colony")
      (is (not= (map :name pawns) (map :name (entity/pawns (world/seed-colony w0 999 tiles))))
          "a different seed produces a different colony"))))
