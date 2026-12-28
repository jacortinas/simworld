(ns sim.tellers-test
  "The storytellers there are: that their rhythms really differ, that each keeps to what is said of
   them, and that another one can be added without a line of code."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.danger      :as danger]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.events      :as events]
   [sim.letters     :as letters]
   [sim.storyteller :as storyteller]
   [sim.terms       :as terms]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(def ^:private day 30000)

(defn- colony [teller seed n]
  (reduce (fn [w i] (entity/add-entity w (entity/make-pawn (str "P" i) [(+ 6 (long i)) 7])))
          (assoc-in (world/initial-world {:width 20 :height 15 :seed seed}) [:storyteller :def] teller)
          (range n)))

(defn- play
  "`w` after so many `days` in which only the storyteller is at work, and [[day incident times] ...], what came. Whoever asks to
   stay is let in at once if `welcome?`."
  [w days & [welcome?]]
  (loop [w w, out []]
    (let [[evs w] (events/drain (storyteller/storyteller-system w nil))
          w       (events/apply-events w evs)
          w       (if welcome? (reduce storyteller/welcome w (keep #(when (:joiner %) (:id %)) (letters/letters w))) w)
          out     (into out (keep (fn [e] (when (= :incident (:type e)) [(/ (:clock w) (double day)) (:incident e) (:times e)]))) evs)]
      (if (<= (* days day) (:clock w))
        [w out]
        (recur (update w :clock + storyteller/check-interval) out)))))

(defn- dangers [came] (filter (comp danger/grade second) came))
(defn- mean [xs] (/ (reduce + 0.0 xs) (count xs)))

(defn- longest-quiet [came days]
  (let [ds (map first (dangers came))] (apply max (map - (concat ds [days]) (cons 0.0 ds)))))

(defn- close-together "How many dangers came within three days of the one before." [came]
  (let [ds (map first (dangers came))] (count (filter #(< % 3.0) (map - (rest ds) ds)))))

(deftest the-rhythms-really-differ
  (let [stories (into {} (for [teller [:clerk :drunk :grandmother]]
                           [teller (mapv #(second (play (colony teller % 3) 60)) (range 200))]))
        of      (fn [f] (update-vals stories #(mean (map f %))))]
    (let [{:keys [clerk drunk grandmother]} (of #(count (dangers %)))]
      (is (< 5.2 clerk 6.4))
      (is (< 8.0 drunk 10.0))
      (is (< 2.8 grandmother 3.2)))
    (testing "troubles pile up with the Drunk, now and then with the Clerk, and never with the Grandmother"
      (let [{:keys [clerk drunk grandmother]} (of close-together)]
        (is (< 0.4 clerk 0.9))
        (is (< 1.6 drunk))
        (is (= 0.0 grandmother))))
    (testing "how long it is quiet"
      (is (< 12 (reduce max (map #(longest-quiet % 60) (:drunk stories))) 13.1) "never more than 13 days with the Drunk")
      (is (< 18 (:grandmother (of #(longest-quiet % 60)))))
      (is (= [13 false] [(long (reduce min (map (comp first first dangers) (:grandmother stories))))
                         (boolean (some #(< 4 (count (dangers %))) (:grandmother stories)))])))
    (testing "what the Drunk brings can be half as bad or half as bad again; with the others it is what it is"
      (let [times (fn [teller] (map peek (mapcat dangers (teller stories))))]
        (is (< 0.5 (apply min (times :drunk)) 0.55))
        (is (< 1.45 (apply max (times :drunk)) 1.5))
        (is (= #{1.0} (set (concat (times :clerk) (times :grandmother)))))))
    (testing "nobody begins with a danger"
      (is (every? #(<= 2.0 (first %)) (mapcat dangers (apply concat (vals stories))))))))

(deftest the-same-seed-is-the-same-story
  (doseq [teller (keys (defs/all :storyteller))]
    (is (= (play (colony teller 4 3) 40 true) (play (colony teller 4 3) 40 true)))
    (is (not= (second (play (colony teller 4 3) 40)) (second (play (colony teller 5 3) 40))))))

(deftest the-grandmother-stops-at-five
  (let [at-the-end (fn [teller] (mapv #(count (entity/colonists (first (play (colony teller % 3) 100 true)))) (range 25)))]
    (is (= #{5} (set (at-the-end :grandmother))))
    (is (< 5 (mean (at-the-end :clerk)))))
  (is (not-any? #{:wanderer-joins} (map second (second (play (colony :grandmother 3 5) 100)))) "and sends nobody to five"))

(deftest a-death-is-followed-by-a-rest-and-with-the-grandmother-by-one-twice-as-long
  (let [death  (fn [w & [faction]] (events/handle w (events/event :pawn-died {:pawn-id 1 :name "Ana" :at [1 1] :faction faction})))
        rest   (fn [teller level & [faction]]
                 (- (storyteller/rests-until (death (assoc (colony teller 1 3) :clock 900000 :terms {:difficulty level}) faction)) 900000))]
    (is (= 90000.0 (rest :clerk :gentle)))
    (is (= 180000.0 (rest :grandmother :gentle)))
    (is (= 0.0 (rest :drunk :gentle)))
    (is (= [162000.0 72000.0] [(rest :grandmother :fair) (rest :grandmother :cruel)]) "shorter where there is less mercy")
    (is (neg? (rest :clerk :gentle :rovers)) "for our own dead only")
    (testing "each of them counts, up to five"
      (let [w (assoc (colony :clerk 1 3) :clock 900000 :terms {:difficulty :gentle})]
        (is (= [1080000.0 1350000.0 1350000.0] (map #(storyteller/rests-until (nth (iterate death w) %)) [2 5 9])))))
    (testing "and no danger comes while it lasts"
      (doseq [seed (range 20)]
        (let [w (death (assoc (colony :clerk seed 3) :clock (* 11 day) :terms {:difficulty :gentle}))]
          (is (every? #(<= 14.0 (first %)) (dangers (second (play w 40))))))))))

(deftest a-storyteller-is-content-and-nothing-else
  (defs/add-content! "defs/lighthouse.edn")
  (try
    (let [[_ came] (play (colony :lighthouse 1 2) 60)]
      (is (= [1.0 :wanderer-joins] (pop (first came))))
      (is (= (for [n (range 7)] [(+ 3 (* 9 n)) :flashstorm 2.0]) (map #(update % 0 long) (rest came)))
          "a storm every nine days, twice as large"))
    (is (= :lighthouse (:storyteller (terms/sound {:storyteller :lighthouse}))) "and can be chosen")
    (is (= {:level-lost-at nil} (select-keys (terms/value (colony :lighthouse 1 2) :fading) [:level-lost-at])) "and bends a rule")
    (finally (defs/remove-content! "defs/lighthouse.edn"))))

(deftest what-is-not-wanted-at-all-never-comes
  (is (nil? (with-redefs [defs/storyteller (let [clerk (defs/storyteller :clerk)]
                                             (constantly (assoc clerk :taste (zipmap (keys (defs/all :incident)) (repeat 0)))))]
              (seq (second (play (colony :clerk 1 3) 60)))))))
