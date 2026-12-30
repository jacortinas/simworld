(ns sim.first-names-test
  "No two of a colony, living or dead, share a first name, and nobody else is touched by that."
  (:require
   [clojure.test    :refer [deftest is testing]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.first-names :as first-names]
   [sim.health      :as health]
   [sim.letters     :as letters]
   [sim.maps        :as maps]
   [sim.pawngen     :as pawngen]
   [sim.simulation  :as simulation]
   [sim.storyteller :as storyteller]
   [sim.systems     :as systems]
   [sim.world       :as world]))

(defn- firsts [people] (map (comp first-names/first-name :name) people))

(deftest two-hundred-people-and-no-pair
  (let [tiles  (for [x (range 20), y (range 10)] [x y])
        empty  (world/initial-world {:width 20 :height 20})
        people (entity/pawns (world/seed-colony empty 11 tiles))
        rolled (loop [s 11, out []]
                 (if (= 200 (count out)) out (let [[p s'] (pawngen/pawn s [0 0])] (recur (long s') (conj out p)))))]
    (is (= 200 (count people)))
    (is (apply distinct? (firsts people)))
    (testing "and nothing of it is rolled: all but the names is as the dice had it"
      (let [of #(select-keys % [:gender :age :backstory :traits :skills :look :needs])]
        (is (= (map of rolled) (map of people)))))
    (testing "and whoever clashed with nobody has the name they rolled"
      (is (= (:name (first rolled)) (:name (first people))))
      (doseq [[before was is'] (map vector (reductions conj #{} (firsts people)) rolled people)
              :when (not (before (first-names/first-name (:name was))))]
        (is (= (:name was) (:name is')))))))

(deftest on-a-clash-it-is-the-next-of-the-pool
  (let [called (fn [taken] (first (pawngen/pawn 5 [0 0] taken)))
        {:keys [name gender] :as was} (called nil)
        pool   (:names (defs/name-pool gender))
        given  (first-names/first-name name)
        now    (called #{given})]
    (is (= (second (drop-while #(not= given %) (cycle pool))) (first-names/first-name (:name now))))
    (is (= (dissoc was :name) (dissoc now :name)) "with the same face, past and hands")
    (is (= (second (pawngen/pawn 5 [0 0])) (second (pawngen/pawn 5 [0 0] #{given}))) "and whoever comes next is who they were")
    (testing "beyond the pool there is a longer list, and beyond that they come all the same"
      (is (not ((set pool) (first-names/first-name (:name (called (set pool)))))))
      (is (= name (:name (called (into (set pool) (mapcat #(:names (defs/name-pool %))) [:male-more :female-more]))))))))

(deftest every-name-is-there-once
  (is (apply distinct? (mapcat #(:names (defs/name-pool %)) [:male :female :male-more :female-more]))))

(deftest the-dead-the-far-and-those-who-ask-keep-theirs
  (let [w      (world/seed-colony (world/initial-world {:width 20 :height 20}) 3 [[3 3] [5 5]])
        [a b]  (entity/pawns w)
        [x y]  (firsts [a b])
        dead   (simulation/tick (health/kill w a))]
    (is (= #{x y} (first-names/taken w)))
    (testing "of whom there is not even a body any more"
      (is (= #{x y} (first-names/taken (reduce #(entity/remove-entity %1 (:id %2)) dead (entity/items dead))))))
    (testing "a save from before it was kept goes by the bodies"
      (is (= #{x} (:dead-names (systems/with-state (dissoc dead :dead-names))))))
    (testing "who waits for a yes has a name already"
      (is (contains? (first-names/taken (storyteller/ask-to-join w {:name "Zoltan Pike" :gender :male :skills {:mining {:level 3}}} {:def :wanderer-joins}))
                     "Zoltan")))
    (testing "and a stranger who dies here takes none"
      (let [[w s] (entity/spawn w (assoc (entity/make-pawn "Hugo Lang" [8 8]) :faction :traders))]
        (is (= #{x y} (first-names/taken (simulation/tick (health/kill w s)))))))
    (testing "on another map one is still of the colony"
      (let [w (-> (maps/add w (world/another-map w {:width 20 :height 20})) (maps/move (:id b) 2 [4 4]))]
        (is (= #{x y} (first-names/taken w)))))))

(deftest whoever-asks-has-a-name-of-their-own
  (let [ask  #(:subject (peek (vec (:letters (#'storyteller/fire-wanderer % 1)))))
        w    (world/initial-world {:width 20 :height 20})
        name (ask w)
        like (first-names/first-name name)]
    (is (not= like (first-names/first-name (ask (entity/add-entity w (entity/make-pawn (str like " Other") [3 3]))))))
    (is (= name (ask (entity/add-entity w (entity/make-pawn "Somebody Else" [3 3])))))))
