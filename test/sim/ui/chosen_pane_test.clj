(ns sim.ui.chosen-pane-test
  "What is said of several who are chosen, and what a click on a line does."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.entity :as entity]
   [sim.keys :as keys]
   [sim.ui-state :as ui]
   [sim.ui.chosen-pane :as chosen-pane]
   [sim.ui.colony :as colony]
   [sim.world :as world]))

(use-fixtures :each colony/with-atoms)

(def ^:private w (colony/busy 5))
(def ^:private ours (mapv :id (entity/colonists w)))

(defn- pane [view] (colony/pane (colony/frame [1280 800] w view) :chosen))

(deftest it-is-there-for-several
  (is (nil? (pane {:chosen []})))
  (is (nil? (pane {:chosen [(first ours)]})) "one has a pane of their own")
  (is (nil? (pane {:chosen (vec (take 2 ours)) :open :work})) "there is one place for all")
  (is (nil? (pane {:chosen [(first ours) 99999]})) "somebody who is gone does not count"))

(deftest people-are-listed
  (let [said (colony/words (pane {:chosen (vec (take 2 ours))}))]
    (is (str/includes? said "2 people"))
    (is (str/includes? said "Mira"))
    (is (str/includes? said "Mood"))))

(deftest a-click-on-a-line-keeps-that-one
  (reset! world/world w)
  (ui/choose! ours)
  (with-redefs [keys/shift? (constantly true)]
    (colony/click! (pane {:chosen ours}) "Mira")
    (is (= (subvec ours 1) (ui/chosen)) "with Shift they go"))
  (colony/click! (pane {:chosen ours}) "Mira")
  (is (= [(first ours)] (ui/chosen))))

(deftest things-are-counted-by-what-they-are
  (let [wood (filter #(= :wood (:def %)) (entity/items w))
        said (colony/words (pane {:chosen (mapv :id (entity/items w))}))]
    (is (str/includes? said (str (reduce + (map :count wood)) " in " (count wood) " stacks"))))
  (testing "a plan is not the wall itself"
    (is (= ["Stone wall" "Stone wall, planned"]
           (sort (map :label (chosen-pane/sorts [(entity/make-built :wall [1 1]) (entity/make-blueprint :wall [2 1])])))))))

(deftest it-says-when-there-were-more
  (is (str/includes? (colony/words (pane {:chosen ours :left-out 7})) "There were 7 more.")))
