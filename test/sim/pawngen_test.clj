(ns sim.pawngen-test
  "Pawn generation must be DETERMINISTIC (same seed -> same colonist), produce
   well-formed fields (gender, age in range, 1-3 traits of different scales, every
   skill rolled with a level/passion), and make people of the kinds RimWorld makes."
  (:require
   [clojure.test :refer [deftest is testing]]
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

(def ^:private crowd
  "Two thousand people."
  (delay (mapv #(first (pawngen/generate %)) (range 2000))))

(defn- share [pred people] (/ (count (filter pred people)) (double (count people))))
(defn- mean [xs] (/ (reduce + 0.0 xs) (count xs)))

(deftest fields-are-well-formed
  (doseq [f (take 200 @crowd)]
    (is (#{:male :female} (:gender f)))
    (is (re-find #"\S \S" (:name f)) "name is 'First Last'")
    (is (= :childhood (:slot (defs/backstory (get-in f [:backstory :childhood])))))
    (is (every? defs/trait (:traits f)) "every trait id is defined")
    (is (<= 1 (count (:traits f)) 3))
    (is (= (defs/ids :skill) (set (keys (:skills f)))) "all skills present")
    (doseq [{:keys [level passion xp]} (vals (:skills f))]
      (is (and (int? level) (<= 0 level 20)))
      (is (#{:none :minor :major} passion))
      (is (= 0.0 xp)))))

(deftest ages-follow-the-curve
  (let [ages (sort (map :age @crowd))]
    (is (<= 14 (first ages)))
    (is (<= 36 (nth ages 1000) 40) "half are under 38 or so")
    (is (< 0.08 (share #(< (:age %) 20) @crowd) 0.13))
    (is (< 0.05 (share #(< 65 (:age %)) @crowd) 0.09)))
  (testing "the young have had no working life yet"
    (is (every? #(= (< (:age %) 20) (nil? (get-in % [:backstory :adulthood]))) @crowd))))

(deftest nobody-has-two-traits-of-one-scale
  (let [scales (fn [f] (keep #(:scale (defs/trait %)) (:traits f)))]
    (is (some #(< 1 (count (scales %))) @crowd))
    (is (every? #(or (empty? (scales %)) (apply distinct? (scales %))) @crowd)))
  (testing "each is as common as its weight says, whatever other traits there are"
    (let [have (fn [id] (share #((:traits %) id) @crowd))]
      (is (< 1.8 (/ (have :tough) (have :nervous)) 3.0)))))

(deftest every-trait-does-something
  (testing "by a key of its own, or because other content names it"
    (let [content (defs/load!)
          named   (into #{} (filter keyword?) (tree-seq coll? seq (dissoc content :trait)))]
      (doseq [[id t] (:trait content)]
        (is (or (seq (dissoc t :label :scale :weight)) (named id)) id)))))

(deftest skill-comes-from-the-past-and-the-years
  (let [level (fn [skill people] (mean (map #(get-in % [:skills skill :level]) people)))
        cook? #(= :cook (get-in % [:backstory :adulthood]))]
    (is (< 1.8 (level :shooting (remove #(#{:soldier :hunter} (get-in % [:backstory :adulthood])) @crowd)) 2.4))
    (is (< 6.5 (level :cooking (filter cook? @crowd)) 8.0))
    (is (< (+ 1.0 (level :cooking (filter #(and (cook? %) (< (:age %) 30)) @crowd)))
           (level :cooking (filter #(and (cook? %) (< 55 (:age %))) @crowd))))))

(deftest passions-go-to-what-they-are-good-at
  (let [with (fn [passion f] (keep #(when (= passion (:passion %)) (:level %)) (vals (:skills f))))]
    (is (< 1.5 (mean (map #(count (with :major %)) @crowd)) 1.8))
    (is (< 1.9 (mean (map #(count (with :minor %)) @crowd)) 2.2))
    (is (every? (fn [f]
                  (let [[major minor none] (map #(with % f) [:major :minor :none])]
                    (and (or (empty? major) (empty? minor) (<= (apply max minor) (apply min major)))
                         (<= (apply max none) (apply min (concat major minor))))))
                @crowd))))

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
