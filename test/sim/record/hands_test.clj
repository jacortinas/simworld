(ns sim.record.hands-test
  "Who brought the roof down: in houses at random, where the truth is known, and in the game."
  (:require
   [clojure.test       :refer [deftest is testing use-fixtures]]
   [sim.damage         :as damage]
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.fire           :as fire]
   [sim.job            :as job]
   [sim.record         :as record]
   [sim.record.hands   :as hands]
   [sim.rng            :as rng]
   [sim.roof           :as roof]
   [sim.roof-collapse  :as roof-collapse]
   [sim.roof-support   :as roof-support]
   [sim.simulation     :as simulation]
   [sim.storyteller    :as storyteller]
   [sim.tick-delta     :as td]
   [sim.tile           :as tile]
   [sim.trigger        :as trigger]
   [sim.world          :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- plain "A meadow without a storyteller, and `entities` on it with the ids 1, 2, 3..." [& entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 24 :height 24 :seed 3}) :clock 0 :storyteller {:def :nobody})
          entities))

(defn- roofed [w kind cells]
  (reduce (fn [w [x y]] (roof/set-roof-in w x y kind)) w cells))

(defn- facts [w kind] (filter #(= kind (:kind %)) (vals (:facts (:record w)))))

;; --- houses at random ----------------------------------------------------------------------

(def ^:private house (for [x (range 4 18) y (range 4 18)] [x y]))

(defn- look
  "The next look at the roofs of `w`."
  [w]
  (roof-collapse/roof-collapse-system (update w :clock + 30) nil))

(defn- some-house
  "Fourteen walls anywhere, and as much roof of `kinds` over them as they hold. Three people stand by."
  [seed kinds]
  (let [[walls seed] (rng/shuffle seed (vec house))
        w (apply plain (concat (for [n ["Ana" "Bo" "Cy"]] (assoc (entity/make-pawn n [1 1]) :idle-until 1000000))
                               (map #(entity/make-built :wall %) (take 14 walls))))
        [w seed] (reduce (fn [[w seed] cell]
                           (let [[r seed]    (rng/next-double seed)
                                 [kind seed] (rng/pick seed kinds)]
                             [(cond-> w (< (double r) 0.8) (roofed kind [cell])) seed]))
                         [w seed] house)]
    [(loop [w w]
       (if-let [loose (seq (roof-support/unsupported-roof-cells w))] (recur (roofed w nil loose)) w))
     seed]))

(defn- taken
  "[world hands seed]: after some of its walls and roofs were taken away by some of the three."
  [w seed roofs?]
  (let [[walls seed]  (rng/shuffle seed (vec (entity/buildings w)))
        [n seed]      (rng/pick seed [0 1 1 2])
        n             (min (long n) (count walls))
        [tiles seed]  (rng/shuffle seed (filterv (fn [[x y]] (= :thin (roof/roof-at (:roof-grid w) x y))) house))
        [m seed]      (rng/pick seed (if roofs? [0 0 1 2] [0]))
        m             (min (long m) (count tiles))
        [hands seed]  (reduce (fn [[hands seed] _] (let [[h seed] (rng/pick seed [1 2 3])] [(conj hands h) seed]))
                              [[] seed] (range (+ n m)))]
    [(reduce td/apply-op w
             (concat (mapcat (fn [b h] [(td/remove-op (:id b)) (td/holder-gone-op (:pos b) h)]) (take n walls) hands)
                     (map td/unroof-op (take m tiles) (drop n hands))))
     (set hands) seed]))

(defn- falls
  "Every time something falls in one house: how many had a hand in it, whether there was a wave before, and
   whom the record names."
  [seed kinds roofs?]
  (let [[w seed] (some-house seed kinds)]
    (loop [w w, seed seed, hands #{}, wave? false, i 0, told []]
      (if (= i 30)
        told
        (let [[w new seed] (taken w seed roofs?)
              hands        (into hands new)]
          (if (empty? (roof-support/unsupported-roof-cells w))
            (recur (look w) seed #{} false (inc i) told)
            (let [[w ids] (hands/cause w)]
              (recur (look w) seed hands true (inc i)
                     (conj told {:hands hands :wave? wave? :named (map #(:who (record/by-id w %)) ids) :ids ids})))))))))

(deftest one-hand-is-named-and-of-several-nobody
  (doseq [[kinds roofs?] [[[:thin] false] [[:thin :thick] true]]]
    (let [told (mapcat #(falls % kinds roofs?) (range 60))
          one  (filter #(= 1 (count (:hands %))) told)
          more (remove #(= 1 (count (:hands %))) told)]
      (is (< 50 (count one)) "enough to tell")
      (is (< 50 (count more)))
      (is (some :wave? one))
      (is (every? #(= (seq (:hands %)) (seq (:named %))) one) "always, and never another")
      (is (every? #(empty? (:named %)) more)))))

;; --- in the game ---------------------------------------------------------------------------

(def ^:private room (for [x (range 10 14) y (range 10 13)] [x y]))

(defn- person [name at] (assoc (entity/make-pawn name at) :needs {:food 1.0 :rest 1.0 :recreation 1.0}))
(defn- under "Somebody who stays where they are, under the roof." [name] (assoc (person name [12 11]) :idle-until 1000000))
(defn- wall [at] (entity/make-built :wall at))

(defn- until-it-falls [w]
  (first (drop-while #(empty? (facts % :cave-in)) (take 4000 (iterate simulation/tick w)))))

(defn- why
  "The one cave-in in `w`, and [kind who] of all that it came from, step by step."
  [w]
  (let [[fall & more] (facts w :cave-in)]
    (is (and fall (nil? more)))
    [fall (map #(map (juxt :kind :who) %) (record/causes w (:id fall)))]))

(defn- takes-down [w id cell stand]
  (let [b (first (filter #(= cell (:pos %)) (entity/buildings w)))]
    (-> w (entity/update-entity (:id b) assoc :deconstruct? true)
        (job/assign id (assoc (job/deconstruct (:id b) stand) :priority :forced :source :player)))))

(deftest whoever-took-the-last-wall
  (let [start (-> (plain (person "Ana" [9 10]) (under "Bo") (wall [10 10])) (roofed :thin room))
        w     (until-it-falls (takes-down start 1 [10 10] [9 10]))
        [fall because] (why w)]
    (is (= {:cell [12 11] :roof #{:thin}} (select-keys fall [:cell :roof])))
    (is (= [[[:dug-away 1]]] because))
    (is (= [10 10] (:cell (first (facts w :dug-away)))))
    (is (= [[(:id fall)]] (map :because (facts w :hurt))) "and that is where the wound is from")
    (testing "one that came down long before has nothing to do with it"
      (let [two   (-> (plain (person "Ana" [9 10]) (under "Bo") (wall [10 10]) (wall [13 12])) (roofed :thin room))
            stood (nth (iterate simulation/tick (takes-down two 1 [10 10] [9 10])) 3000)
            other (first (entity/buildings stood))
            w     (until-it-falls (damage/harm stood (:id other) 99999))]
        (is (= [13 12] (:pos other)))
        (is (= [] (second (why w))) "nobody can say what destroyed the other")))))

(deftest whoever-mines-the-last-rock
  (let [w (-> (plain (person "Ana" [9 10]) (under "Bo"))
              (update :grid tile/set-tile 10 10 :stone)
              (roofed :thick room)
              (assoc :mine-cells #{[10 10]})
              (job/assign 1 (assoc (job/mine [10 10] [9 10]) :priority :forced :source :player))
              until-it-falls)
        [fall because] (why w)]
    (is (= [#{:thick} [[[:dug-away 1]]]] [(:roof fall) because]))))

(deftest a-wall-that-burnt-away
  (let [w     (-> (plain (person "Ana" [2 2]) (under "Bo") (wall [10 10])) (roofed :thin room))
        falls #(second (why (until-it-falls (damage/harm % 3 99999))))]
    (is (= [[[:burnt-away nil]] [[:blaze nil]]] (falls (-> w (assoc :fires {[9 10] 1.0}) (record/begin {:kind :blaze})))))
    (is (= [] (falls w)) "with no fire near what is ours nobody knows")
    (testing "one that was never ours may have fallen to anything"
      (is (= [] (falls (-> (plain (person "Ana" [2 2]) (under "Bo") (entity/make-built :old-wall [10 10]) (wall [20 20]))
                           (roofed :thin room) (assoc :fires {[19 20] 1.0}) (record/begin {:kind :blaze}))))))))

(deftest roof-that-is-taken-away
  (let [w     (-> (plain (person "Ana" [2 2]) (under "Bo") (wall [9 11])) (roofed :thick room))
        w     (assoc (roofed w :thin [[10 10] [10 11] [10 12]]) :clock 1)
        w     (until-it-falls (reduce td/apply-op w (for [y [10 11 12]] (td/unroof-op [10 y] 1))))]
    (is (= [[[:dug-away 1]]] (second (why w))) "the mountain hung on it")
    (testing "by cargo, it is nobody's doing"
      (let [w (roofed (plain (under "Bo")) :thin room)]
        (is (= {[:roof 10 10] :nobody} (:gone (:record (@#'storyteller/land-stack w :wood [10 10] 5)))))
        (is (= [w nil] (let [w (hands/took w [:roof 10 10] :nobody)] [(hands/at-rest w) (second (hands/cause w))])))))))

(deftest whoever-walks-into-the-old-house
  (let [w (-> (plain (person "Ana" [11 11]) (wall [10 10]))
              (roofed :thin room)
              (assoc :triggers [{:script :roof-gives-way :place [10 10 4 3] :area [10 10 4 3] :targets [[11 11]]}])
              (trigger/trigger-system nil))]
    (is (= [[[:walked-in 1]]] (second (why w))))
    (is (= [:walked-in :cave-in :hurt] (map :kind (vals (:facts (:record w))))))))

(deftest a-fall-that-hits-nothing-is-no-fact
  (let [w (look (-> (plain (person "Ana" [2 2])) (roofed :thin room) (hands/took [:holder 10 10] 1)))]
    (is (not (roof/roofed? w 12 11)))
    (is (= [] (facts w :cave-in) (facts w :dug-away)))
    (is (= {[:holder 10 10] 1} (:gone (:record w))) "until all is at rest")
    (is (= {} (:gone (:record (look w)))))))
