(ns sim.written-rules-test
  "Rules that CLAUDE.md states and nothing else would notice being broken: the game would only
   get slow, or play another story from the same seed, or have a color of its own somewhere."
  (:require
   [clojure.java.io :as io]
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing]]
   [sim.entity      :as entity]
   [sim.simulation  :as simulation]
   [sim.sources     :as sources]
   [sim.systems]
   [sim.world       :as world]
   [sim.zone        :as zone]))

;; --- a giver never looks through all items or trees itself (sim.think/context) -------------

(defn- busy-colony
  "`n` idle colonists, every other one hungry, with something to do for each kind of work that
   has to do with items or trees."
  [n]
  (let [w (-> (world/initial-world {:width 60 :height 60})
              (zone/add-stockpile [50 50] [55 55]))
        w (reduce (fn [w i]
                    (entity/add-entity w (assoc-in (entity/make-pawn (str "p" i) [i 0])
                                                   [:needs :food] (if (even? i) 0.1 1.0))))
                  w (range n))]
    (reduce entity/add-entity w
            (concat (for [i (range 50)] (entity/make-item :food [i 10] 10))
                    (for [i (range 50)] (entity/make-item :stone [i 12] 75))
                    (for [i (range 5)]  (entity/make-blueprint :wall [(* 2 i) 20]))
                    (for [i (range 5)]  (assoc (entity/make-tree [(* 2 i) 24]) :chop? true))))))

(defn- scans
  "How often all items, and all trees, are gone through while `n` colonists choose a job."
  [n]
  (let [calls (atom {:items 0 :trees 0})
        items entity/items
        trees entity/trees
        w     (busy-colony n)]
    (with-redefs [entity/items (fn [w] (swap! calls update :items inc) (items w))
                  entity/trees (fn [w] (swap! calls update :trees inc) (trees w))]
      (let [jobs (into #{} (map (comp :type :job))
                       (entity/pawns (simulation/redeliberate-idle-system w nil)))]
        (assoc @calls :jobs jobs)))))

(deftest choosing-jobs-goes-through-the-items-once-however-many-choose
  (let [few (scans 30) many (scans 60)]                 ; enough to run out of the best work
    (is (every? (:jobs few) [:eat :deliver]) "the test is about these")
    (is (= (:items few) (:items many)))
    (is (= (:trees few) (:trees many)))))

;; --- what the source may not say ----------------------------------------------------------

(defn- forms
  "Every list, symbol and so on in the code of `file`; comments and docstrings say nothing."
  [^java.io.File file]
  (with-open [r (java.io.PushbackReader. (io/reader file))]
    (doall (mapcat #(tree-seq coll? seq %)
                   (take-while #(not= ::end %) (repeatedly #(read {:eof ::end} r)))))))

(defn- offenders
  "[file form] for all in `files` that `bad?` says yes to."
  [files bad?]
  (for [f files, form (forms f) :when (bad? form)] [(str f) form]))

(def ^:private not-rules
  "What may ask the wall clock or be random: the screen, the clock itself, a new game's seed;
   and sim.rng, which defines a shuffle of its own."
  #"src/sim/(app|clock|core|input|keeping|reload|rng)\.clj")

(defn- by-chance?
  "Does `form` give another answer each time the same story is played?"
  [form]
  (or (contains? '#{rand rand-int rand-nth random-sample random-uuid shuffle Math/random
                    System/nanoTime System/currentTimeMillis}
                 form)
      (and (seq? form) (= 1 (count form))                ; one with a seed is fine
           (contains? '#{java.util.Random. Random.} (first form)))))

(deftest the-rules-of-the-game-leave-nothing-to-chance
  (testing "every roll comes from the seed (sim.rng), and time is the tick count"
    (let [files (remove #(or (sources/draws? %) (re-matches not-rules (str %))) sources/all)]
      (is (< 40 (count files)))
      (is (empty? (offenders files by-chance?))))))

(def ^:private keeps-the-seeds "Who gives a world its seeds, or says whose they are."
  #"src/sim/(rng|world|worldgen|maps|save)\.clj")

(deftest every-roll-goes-by-the-seed-of-the-game-or-by-that-of-the-map
  (testing "rng/for-game for who people are and what comes to them, rng/for-map for what belongs to the place"
    (let [files (remove #(re-matches keeps-the-seeds (str %)) sources/all)
          words '#{:rng-seed :ground-seed rng-seed}]
      (is (empty? (offenders files words))))))

(deftest no-rule-asks-which-game-it-is
  (testing ":game-id is drawn at random and only says which saves belong together"
    (let [files (remove #(re-matches #"src/sim/(app|maps|save|saves|keeping)\.clj" (str %)) sources/all)]
      (is (empty? (offenders files '#{:game-id}))))))

(deftest no-test-writes-among-the-saves-of-the-player
  (doseq [f (remove #(str/ends-with? (str %) "written_rules_test.clj") sources/tests)       ; it has the words in it
          :let [text (slurp f)]
          :when (re-find #"save/(save!|by-itself!|by-hand!)|saves/add!" text)]
    (is (re-find #"binding \[save/\*save-dir\*" text) (str f " saves without a folder of its own"))))

(deftest only-the-panel-mixes-colors
  (let [files (remove #(re-find #"/panel\.clj$" (str %)) (filter #(or (re-find #"src/sim/(ui|screens)/" (str %))
                                 (and (re-find #"^builtin/" (str %)) (str/includes? (slurp %) "[sim.ui.")))
                            sources/all))]
    (is (< 15 (count files)))
    (is (empty? (offenders files #(and (seq? %) (contains? '#{Color. com.badlogic.gdx.graphics.Color.} (first %))))))))

(def ^:private takes-a-job-away
  "Who may leave a person with no job: `job/interrupt` itself, whoever makes a new one, whoever puts
   somebody on another map, and whoever clears away a job that is finished."
  #"src/sim/(job|entity|maps|ai)\.clj")

(defn- clears-a-job?
  "Does `form` say that the :job of something is nil, or take it off?"
  [form]
  (and (sequential? form)
       (or (some (fn [[k v]] (and (#{:job [:job]} k) (nil? v))) (partition 2 1 form))
           (and (= 'dissoc (first form)) (some #{:job} form)))))

(deftest nobody-is-made-to-drop-what-they-do-but-by-interrupt
  (testing "by hand one forgets what they carry, and it is in nobody's hands for ever"
    (let [files (remove #(or (sources/draws? %) (re-matches takes-a-job-away (str %)))
                        sources/all)]
      (is (< 100 (count files)))
      (is (empty? (offenders files clears-a-job?)))))
  (testing "in every way that it has been written"
    (is (every? clears-a-job? '[(assoc p :idle-until nil :job nil) [:job nil] (td/assoc-in-op id [:job] nil) (dissoc p :job)]))
    (is (not-any? clears-a-job? '[(assoc p :job j) [:job {}] (:job nil-or-not) (dissoc p :move)]))))

(deftest the-reader-finds-what-it-looks-for
  (let [f (java.io.File/createTempFile "rules" ".clj")]
    (spit f "(ns x) ; (rand)\n(defn f \"(rand-int 3)\" [] (inc (rand-int 3)) (java.util.Random. 4) (java.util.Random.))")
    (is (= '[rand-int (java.util.Random.)] (map second (offenders [f] by-chance?))))))
