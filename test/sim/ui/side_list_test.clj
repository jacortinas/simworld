(ns sim.ui.side-list-test
  "The list at the right: what is in it, in what order, and where `N` leads."
  (:require
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing]]
   [sim.entity       :as entity]
   [sim.letters      :as letters]
   [sim.ui-state     :as ui]
   [sim.ui.colony    :as colony]
   [sim.ui.go        :as go]
   [sim.ui.side-list :as side-list]
   [sim.world        :as world]))

(defn- group [w id] (first (filter #(= id (:id %)) (side-list/groups w))))

(deftest what-kills-comes-first-then-who-asks-then-the-rest
  (let [tones (map :tone (side-list/needs (colony/busy)))
        i     (.indexOf ^java.util.List (mapv (comp first :key) (side-list/needs (colony/busy))) :letter)]
    (is (= :bad (first tones)))
    (is (every? #{:bad} (take i tones)))
    (is (not-any? #{:bad} (drop (inc i) tones)))))

(deftest a-letter-that-asks-is-no-news
  (let [w (colony/busy)]
    (is (= 4 (count (filter #(str/ends-with? (:label %) " died") (:lines (group w :news))))))
    (is (str/includes? (:label (first (:lines (group w :news)))) "Dora") "the newest first")
    (is (not-any? #(str/includes? (:label %) "Ottilie") (:lines (group w :news))))
    (is (some #(str/includes? (:label %) "Ottilie") (:lines (group w :needs))))))

(deftest a-group-with-nothing-in-it-is-not-there
  (is (= [:advice] (map :id (side-list/groups (assoc (colony/quiet) :entities {})))))
  (is (= [:needs :under-way :news :advice] (map :id (side-list/groups (colony/busy))))))

(deftest steps-go-round
  (let [steps (map #(hash-map :key %) [:a :b :c])]
    (is (= [:a :b :c :a] (map :key (rest (take 5 (iterate #(side-list/after steps (:key %)) {:key nil}))))))
    (is (= :a (:key (side-list/after steps :gone))))
    (is (nil? (side-list/after [] :a)))))

(deftest n-goes-through-all-that-needs-the-player
  (colony/with-atoms
   (fn []
     (let [w     (colony/busy)
           steps (mapcat :steps (side-list/needs w))]
       (reset! world/world w)
       (reset! ui/ui-state @#'ui/at-first)
       (let [seen (doall (repeatedly (count steps) (fn [] (ui/set-open-letter! nil) (side-list/next-need! 32) [(ui/last-need) (ui/open-letter) (ui/selected)])))]
         (is (= (map :key steps) (map first seen)) "each once, in the order of the list")
         (is (= 1 (count (filter second seen))) "the question is opened")
         (is (some #(nth % 2) seen) "and whoever it is about is selected"))
       (testing "the camera goes there"
         (let [[id pawn-id] (:key (first steps))]
           (ui/set-last-need! nil)
           (side-list/next-need! 32)
           (is (some? id))
           (is (= (go/jump-target w pawn-id 32) ((juxt :x :y) (ui/camera))))))))))

(deftest a-right-click-puts-news-away
  (colony/with-atoms
   (fn []
     (reset! world/world (colony/busy))
     (let [list (colony/pane (colony/frame [2560 1440] @world/world {}) :list)
           n    (count (letters/letters @world/world))]
       ((:back (colony/at list "Dora died")))
       (is (= (dec n) (count (letters/letters @world/world))))
       (is (= ::none (:back (colony/at list "Ottilie asks to stay") ::none)) "but not a question")))))

(deftest an-alert-about-a-thing-leads-to-it
  (let [w    (entity/add-entity (colony/quiet) (assoc (entity/make-built :campfire [9 9]) :burns-until 5000))
        line (first (filter #(= [:alert :fire-low] (:key %)) (side-list/needs w)))]
    (is (= [[:entity (:id (first (entity/buildings w)))]] (map :to (:steps line))))))
