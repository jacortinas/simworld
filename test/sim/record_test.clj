(ns sim.record-test
  "The record by itself: what is written once, counted, or goes on, and what is kept of it all."
  (:require
   [clojure.test  :refer [deftest is testing]]
   [sim.defs      :as defs]
   [sim.entity    :as entity]
   [sim.record    :as record]
   [sim.rng       :as rng]
   [sim.save      :as save]
   [sim.world     :as world]))

(def ^:private day 30000)

(defn- colony
  "A world with so many of ours in it, whose ids are 1, 2, 3..., and then one stranger."
  [n]
  (let [w (reduce #(entity/add-entity %1 (entity/make-pawn (str "P" %2) [%2 1]))
                  (world/initial-world {:width 40 :height 12}) (range 1 (inc n)))]
    (entity/add-entity w (assoc (entity/make-pawn "Stranger" [1 5]) :faction :kilners))))

(defn- at [w tick] (assoc w :clock tick))
(defn- facts [w] (vals (:facts (:record w))))

(deftest what-is-written-has-an-id-a-time-and-a-name
  (let [[w id] (record/note (at (colony 2) 70) {:kind :found :who 1 :what "a cave"})]
    (is (= {:id id :kind :found :at 70 :who 1 :what "a cave"} (record/by-id w id)))
    (is (= {1 "P1"} (:people (:record w))))
    (is (= [id] (map :id (record/of w 1))))
    (is (empty? (record/of w 2)))))

(deftest only-what-concerns-one-of-ours-is-written
  (let [w (colony 1)]
    (is (= [w nil] (record/note w {:kind :found :who 2 :what "a cave"})) "a stranger's find is their own")
    (is (some? (second (record/note w {:kind :tended :who 1 :to 2}))) "but not who bandaged them")
    (is (some? (second (record/note w {:kind :pods}))) "and what has nobody in it is the colony's")
    (is (= [w nil] (record/note w {:kind :found :who 99 :what "a cave"})) "nobody we ever knew")))

(deftest those-alike-are-counted
  (let [once #(record/noted (at %1 %2) {:kind :tended :who 1 :to 2})
        w    (reduce once (colony 3) [10 20 30])]
    (is (= [{:id 1 :kind :tended :at 10 :who 1 :to 2 :times 3 :last 30}] (facts w)))
    (is (= 2 (count (facts (record/noted w {:kind :tended :who 2 :to 1})))) "by somebody else is something else")
    (is (= 1 (count (facts (once w (+ 30 day))))))
    (is (= 2 (count (facts (once w (+ 31 day))))) "more than a day after the last one it begins anew")))

(deftest what-is-done-all-the-time-is-counted-for-longer
  (let [twice (fn [kind] (count (facts (reduce #(record/noted (at %1 %2) {:kind kind :who 1}) (colony 1) [10 (* 5 day)]))))]
    (is (= [2 1] (map twice [:fell-asleep :fed-fire])))))

(deftest alike-means-from-the-same-as-well
  (let [[w a] (record/note (colony 2) {:kind :pods})
        [w b] (record/note w {:kind :pods})
        fed   (fn [w cause] (record/noted w {:kind :fed-fire :who 1 :because [cause]}))]
    (is (= [2 1] (map #(:times % 1) (filter #(= :fed-fire (:kind %)) (facts (-> w (fed a) (fed b) (fed a)))))))))

(deftest causes-are-those-there-are-and-each-once
  (let [[w a] (record/note (colony 2) {:kind :pods})
        [w b] (record/note w {:kind :guests :because [a nil 77]})
        [w c] (record/note w {:kind :pods :because [b a a]})
        [w d] (record/note w {:kind :pods :because [a]})
        [w e] (record/note w {:kind :guests :because [d b]})
        back  (fn [id steps] (map :id (record/causes w id steps)))]
    (is (= [a] (:because (record/by-id w b))) "nothing that is not there")
    (is (= [a b] (:because (record/by-id w c))))
    (is (= [b a] (back c 9)) "each once")
    (is (= [d a b] (back e 9)) "the latest first, and each followed by what it came from itself")
    (is (= [d b] (back e 1)))
    (is (= [] (back 77 9)))))

(deftest what-goes-on-begins-once-and-ends-once
  (with-redefs [defs/entry (let [entry defs/entry]
                             #(or ({:storm {:weight 30 :goes-on? true}
                                    :fever {:weight 30 :goes-on? true :one-for [:who :what]}} %2)
                                  (entry %1 %2)))]
    (let [w (record/begin (at (colony 2) 5) {:kind :storm})
          a (record/now w [:storm])
          w (record/begin (at w 9) {:kind :storm})]
      (is (= a (record/now w [:storm])))
      (is (= 1 (count (facts w))))
      (let [w (record/over (at w 20) [:storm])]
        (is (= 20 (:until (record/by-id w a))))
        (is (nil? (record/now w [:storm])))
        (is (= w (record/over (at w 20) [:storm])) "it cannot end twice")
        (testing "a second one is another fact, however soon"
          (is (< a (record/now (record/begin (at w 21) {:kind :storm}) [:storm])))))
      (testing "for each person and each thing by itself"
        (let [ill   (fn [w who what cause] (record/begin w {:kind :fever :who who :what what :because [cause]}))
              w     (-> w (ill 1 :red a) (ill 1 :blue a) (ill 2 :red a))]
          (is (= 4 (count (:now (:record w)))))
          (testing "from something else it is another"
            (let [[w b] (record/note w {:kind :pods})
                  old   (record/now w [:fever 1 :red])
                  w     (ill (at w 50) 1 :red b)]
              (is (= 50 (:until (record/by-id w old))))
              (is (= [b] (:because (record/by-id w (record/now w [:fever 1 :red])))))))
          (testing "and nothing goes on for whoever is no more"
            (is (= #{[:storm] [:fever 2 :red]} (set (keys (:now (:record (record/over-for w 1)))))))))))))

;; --- how much is kept ----------------------------------------------------------------------

(defn- dangerous-life
  "`w` after `n` facts of all kinds, at random, each from some of those before."
  [w people n seed]
  (loop [w w, seed (long seed), i 0]
    (if (= i n)
      w
      (let [[kind seed] (rng/pick seed (sort (defs/ids :fact)))
            [who seed]  (rng/next-int seed (inc people))
            [to seed]   (rng/next-int seed (inc people))
            [back seed] (rng/next-int seed 30)
            [gap seed]  (rng/next-int seed 4000)
            who         (when (pos? who) who)]
        (recur (record/noted (update w :clock + gap)
                             {:kind kind :who who :to (when (and who (pos? to) (not= who to)) to)
                              :because [(- (long (:next (:record w))) 1 back)]})
               (long seed) (inc i))))))

(deftest what-weighs-least-is-forgotten
  (doseq [seed (range 6)
          :let [w     (dangerous-life (colony 5) 5 1500 seed)
                w     (assoc w :letters [{:id 1 :fact 3}])
                w     (entity/update-entity w 2 assoc :health [{:def :cut :from 5}])
                kept  (record/tidied w)
                fs    (:facts (:record kept))]]
    (is (< (count fs) (count (facts w))))
    (is (every? (fn [{:keys [id because]}] (every? #(and (< % id) (contains? fs %)) because)) (vals fs))
        "whatever is kept has its causes, and they are older")
    (is (= kept (record/tidied kept)) "and once is enough")
    (is (contains? fs 3) "a letter still tells of it")
    (is (contains? fs 5) "somebody still bleeds from it")
    (is (<= (count (record/of kept 1)) (count (record/of w 1))))
    (testing "the heaviest of everybody are there"
      (doseq [who (range 1 6)
              :let [had (record/of w who)]]
        (is (every? #(contains? fs (:id %)) (take (long (defs/rule :facts-each)) (sort-by (juxt (comp - record/weight) (comp - :id)) had))))))))

(deftest a-quiet-life-is-kept-whole
  (let [w (dangerous-life (colony 5) 5 40 1)]
    (is (= (:facts (:record w)) (:facts (:record (record/tidied w))))))
  (testing "but nothing is counted on for ever"
    (let [w (record/noted (colony 1) {:kind :fed-fire :who 1})]
      (is (seq (:open (:record (record/tidied (at w day))))))
      (is (empty? (:open (:record (record/tidied (at w (* 11 day))))))))))

(deftest it-is-saved-as-it-is
  (binding [save/*save-dir* (str (System/getProperty "java.io.tmpdir") "/sim-record-test")]
    (let [w (dangerous-life (colony 3) 3 100 7)]
      (save/save! w "lived")
      (is (= (:record w) (:record (save/load! "lived"))))
      (is (sorted? (:facts (:record (save/load! "lived")))))
      (save/save! (dissoc w :record) "old")
      (is (= record/blank (:record (save/load! "old"))) "one from before has nothing to tell"))))
