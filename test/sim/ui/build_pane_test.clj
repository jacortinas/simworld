(ns sim.ui.build-pane-test
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing]]
   [sim.defs          :as defs]
   [sim.plug          :as plug]
   [sim.research      :as research]
   [sim.tools         :as tools]
   [sim.ui-state      :as ui]
   [sim.ui.build-pane :as bp]
   [sim.ui.colony     :as colony]
   [sim.world         :as world]))

(defn- pane [w view] (colony/pane (colony/frame [1280 800] w (merge {:open :build} view)) :build))

(deftest every-building-and-every-tool-is-on-the-menu
  (let [buildable (set (filter #(let [t (defs/thing %)] (and (= :building (:kind t)) (:cost t) (not (:found-only? t))))
                               (defs/ids :thing)))
        shown     (mapcat :tools (bp/categories))]
    (is (= buildable (set (keep :builds shown))))
    (is (= (set (map :id (tools/tools))) (set (map :id shown))) "every tool is in a category that is there")
    (is (every? :icon shown))
    (is (every? :about shown) "and says what it does")))

(deftest what-differs-in-its-material-is-one-tile
  (let [structure (:tools (first (bp/categories)))
        wall      (fn [chosen locked?] (first (filter #(= "Wall" (:label %)) (bp/tiles structure chosen locked?))))]
    (is (= [:build/wall :build/wood-wall] (map :id (:all (wall {} (constantly false))))))
    (is (= :build/wood-wall (:id (:tool (wall {} (comp #{:build/wall} :id))))) "the first that can be built stands for it")
    (is (= :build/wood-wall (:id (:tool (wall {"Wall" :build/wood-wall} (constantly false))))) "or the one built last")))

(deftest what-has-to-be-learned-says-so
  (let [w (colony/quiet)]
    (is (= {:build/wall :stonework :build/bed :carpentry :zone-growing :planting}
           (into {} (keep (fn [t] (when-let [n (bp/locked w t)] [(:id t) n]))) (tools/tools))))
    (is (str/includes? (colony/words (pane w {:build-tab :furniture})) "locked"))
    (is (str/includes? (colony/words (pane w {:mode :build/wall})) "To be learned first:  Stonework"))
    (testing "and opens up once it is learned"
      (is (nil? (bp/locked (research/finish w :stonework) (tools/tool :build/wall)))))))

(deftest the-tool-in-hand-is-explained
  (let [w (assoc (colony/busy 2) :research {:done #{:stonework}})
        s (colony/words (pane w {:mode :build/wood-wall}))]
    (is (str/includes? s "5 wood each"))
    (is (str/includes? s "15075 here"))))

(deftest a-click-takes-a-tool-and-a-second-puts-it-away
  (colony/with-atoms
   (fn []
     (reset! world/world (colony/quiet))
     (reset! ui/ui-state (assoc @#'ui/at-first :open :build))
     (colony/click! (pane @world/world {}) "Door")
     (is (= [:build/door :build] [(ui/mode) (ui/open-pane)]))
     (colony/click! (pane @world/world {:mode :build/door}) "Door")
     (is (= [:select :build] [(ui/mode) (ui/open-pane)]))
     (testing "a locked one leads to what opens it"
       (colony/click! (pane @world/world {:mode :build/wall}) "Stonework")
       (is (= [:research :stonework] [(ui/open-pane) (:node @ui/ui-state)]))))))
