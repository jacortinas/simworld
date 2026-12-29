(ns sim.ui.terms-pane-test
  "The page where one chooses who tells the story, how hard it is, and the rules of the house."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing]]
   [sim.app           :as app]
   [sim.danger        :as danger]
   [sim.defs          :as defs]
   [sim.settings      :as settings]
   [sim.sixty-days    :as sixty-days]
   [sim.terms         :as terms]
   [sim.ui-state      :as ui]
   [sim.ui.colony     :as colony]
   [sim.ui.scene      :as scene]
   [sim.ui.terms-pane :as terms-pane]
   [sim.world         :as world]))

(def ^:private room [1280 800])

(defn- shown
  "The page as it is on `screen` now."
  [screen]
  (first (filter #(= :terms (:id %))
                 (scene/look {:screen screen :room room :tile-size 32 :world @world/world :wall-ms 0 :ui (ui/standing)}))))

(defn- with-settings [f]
  (let [file (java.io.File/createTempFile "sim-settings" ".edn")]
    (try (binding [settings/*path* (str file)]
           (spit file "")
           (settings/load!)
           (colony/with-atoms f))
         (finally (.delete file) (settings/load!)))))

(deftest a-new-game-begins-with-one-click-on-what-was-chosen-last
  (with-settings
    (fn []
      (let [begun (atom 0)]
        (with-redefs [app/enter-worldgen! #(swap! begun inc)]
          (terms-pane/open!)
          (is (= (terms/usual) (:terms @ui/ui-state)))
          (colony/click! (shown :main-menu) "Begin")
          (is (= 1 @begun))
          (terms-pane/open!)
          (doseq [word ["The Drunk" "Mild" "Never fade" "Always" "Begin"]] (colony/click! (shown :main-menu) word))
          (is (= 2 @begun))
          (terms-pane/open!)
          (is (= {:storyteller :drunk :difficulty :mild :house {:skills :never-fade :torches :always}} (:terms @ui/ui-state))))))))

(deftest in-a-game-it-is-a-draft-until-it-is-confirmed
  (with-settings
    (fn []
      (reset! world/world (colony/person (colony/quiet) "Ana" [5 5]))
      (let [before (terms/choice @world/world)]
        (terms-pane/open! @world/world)
        (is (nil? (:do (colony/at (shown :pause-menu) "Change to this"))) "nothing is different yet")
        (colony/click! (shown :pause-menu) "The Grandmother")
        (colony/click! (shown :pause-menu) "Cruel")
        (is (= before (terms/choice @world/world)))
        (colony/click! (shown :pause-menu) "Back")
        (is (= [nil before] [(ui/menu-page) (terms/choice @world/world)]) "and back is back")
        (terms-pane/open! @world/world)
        (is (= before (:terms @ui/ui-state)))
        (doseq [word ["The Grandmother" "Cruel" "Change to this"]] (colony/click! (shown :pause-menu) word))
        (is (= (assoc before :storyteller :grandmother :difficulty :cruel) (terms/choice @world/world)))
        (is (nil? (ui/menu-page)))))))

(deftest all-there-is-to-choose-is-on-it
  (let [words (fn [choice] (colony/words (terms-pane/page room choice nil)))
        fair  (words (terms/usual))]
    (doseq [{:keys [label]} (concat (terms/tellers) (terms/levels) (mapcat :options (terms/rules)))]
      (is (str/includes? fair label)))
    (testing "with its numbers"
      (is (str/includes? fair "Threats 100%"))
      (is (every? #(str/includes? (words (assoc (terms/usual) :difficulty :cruel)) %)
                  ["Threats 220%" "Mercy 40%" "Mood -10" "Harvest 80%" "Mining 80%" "Research 90%"]))
      (is (str/includes? (words (assoc (terms/usual) :difficulty :gentle)) "Mood +10")))
    (testing "and what a rule of the house comes to"
      (let [gran (assoc (terms/usual) :storyteller :grandmother)]
        (is (str/includes? (words gran) "With the Grandmother: nobody forgets"))
        (is (str/includes? (words (assoc-in gran [:house :skills] :fade)) "This goes before the rule of the Grandmother."))
        (is (not (str/includes? (words (assoc-in gran [:house :skills] :never-fade)) "goes before")))))
    (testing "and the dangers of each strip by name, for whoever asks"
      (let [says (for [{:keys [part say]} (colony/all-parts (terms-pane/page room (terms/usual) nil)) :when (and (= :explain part) (fn? say))] (:lines (say)))]
        (is (= 3 (count says)))
        (is (every? #(re-matches #"Day \d+: (Cold snap|Heat wave|Flashstorm)(, \d[.,]\d days)?" %) (apply concat (apply concat says))))))
    (testing "and a storyteller who is only content"
      (defs/add-content! "defs/lighthouse.edn")
      (try (is (str/includes? (words (terms/usual)) "The Lighthouse"))
           (finally (defs/remove-content! "defs/lighthouse.edn"))))))

(deftest sixty-days-are-those-of-the-real-director
  (let [with    (fn [teller level] (sixty-days/with (assoc (terms/usual) :storyteller teller :difficulty level)))
        dangers (fn [events] (filter (comp #{:great :lesser} :sort) events))]
    (doseq [teller [:clerk :drunk :grandmother], events [(with teller :fair)]]
      (is (= (map :day events) (sort (map :day events))))
      (is (every? #(<= 0 (:day %) 60) events))
      (is (every? #(= (:sort %) (danger/grade (:id %))) (dangers events)))
      (is (every? #(<= 0.7 (:days %) 5.0) (filter (comp #{:great} :sort) events)) "a snap is as long as it would be")
      (is (every? #(< 0 (:days %) 0.2) (filter (comp #{:lesser} :sort) events)) "and so is a storm"))
    (is (< (count (dangers (with :grandmother :fair))) (count (dangers (with :clerk :fair))) (count (dangers (with :drunk :fair)))))
    (testing "the difficulty does not change when, but how much"
      (let [[easy hard] (map #(dangers (with :clerk %)) [:gentle :cruel])]
        (is (= (map :day easy) (map :day hard)))
        (is (every? true? (map #(and (< (:hard %1) (:hard %2)) (< (:days %1) (:days %2))) easy hard)))))
    (is (identical? (with :drunk :fair) (with :drunk :fair)) "worked out once")))
