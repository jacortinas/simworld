(ns research.pane-test
  "What the player is told of research, and what a click does."
  (:require
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing]]
   [research.pane     :as research-pane]
   [research.research :as research]
   [sim.ui-state      :as ui]
   [sim.ui.colony     :as colony]
   [sim.under-way     :as under-way]
   [sim.world         :as world]))

(defn- pane [w view id] (colony/pane (colony/frame [1280 800] w view) id))
(defn- playing
  "Call (f) with `w` as the world, and nothing touched yet."
  [w f]
  (colony/with-atoms #(do (reset! world/world w) (reset! ui/ui-state @#'ui/at-first) (f))))
(defn- line [w key] (first (filter #(= key (:key %)) (under-way/work w))))

(deftest a-node-tells-what-to-expect
  (let [said (fn [w node] (colony/words (pane w {:open :research :node node} :research)))
        w    (colony/quiet)]
    (is (every? #(str/includes? (said w :stonework) %)
                ["Stonework" "Opens" "Stone wall" "Dig out 20 rock (0 so far): 30% less work" "0 of 12000" "no" "research bench" "Learn this"]))
    (is (= [:ready :done] [(research-pane/status w :stonework) (research-pane/status (research/finish w :stonework) :stonework)]))
    (is (str/includes? (said (research/finish w :stonework) :stonework) "We know this"))
    (testing "an idea in hand, and more points than it leaves to do"
      (let [s (said (-> w (assoc-in [:research :points :stonework] 9000.0) (assoc-in [:research :ideas :stonework] {:by "Mira" :pawn 1})) :stonework)]
        (is (str/includes? s "Mira had an idea: 30% less work."))
        (is (str/includes? s "8400 of 8400"))))
    (playing w (fn []
                 (colony/click! (pane w {:open :research :node :stonework} :research) "Learn this")
                 (is (= :stonework (research/current @world/world)))
                 (colony/click! (pane @world/world {:open :research :node :stonework} :research) "Stop")
                 (is (nil? (research/current @world/world)))))))

(deftest every-node-is-on-a-tab
  (is (= (set (research/nodes)) (set (mapcat :nodes (research-pane/tiers))))))

(deftest research-says-how-far-it-is
  (let [w (-> (colony/quiet) (research/choose :stonework) (assoc-in [:research :points :stonework] 3000.0))]
    (is (= ["25%" 0.25] ((juxt :value :progress) (line w [:node :stonework]))))
    (is (str/includes? (first (:lines (line w [:node :stonework]))) "waits for a"))))

(deftest choosing-research-toggles
  (world/reset-world!)
  (research-pane/toggle! :stonework)
  (is (= :stonework (research/current @world/world)))
  (research-pane/toggle! :carpentry)
  (is (= :carpentry (research/current @world/world)))
  (research-pane/toggle! :carpentry)
  (is (nil? (research/current @world/world))))
