(ns sim.actions-test
  "What can be done with the chosen: which buttons there are, for whom they are, and what they do."
  (:require
   [clojure.set       :as set]
   [clojure.string    :as str]
   [clojure.test      :refer [deftest is testing use-fixtures]]
   [sim.actions       :as actions]
   [sim.command       :as command]
   [sim.defs          :as defs]
   [sim.entity        :as entity]
   [sim.job           :as job]
   [sim.plug          :as plug]
   [sim.simulation    :as simulation]
   [sim.ui-state      :as ui]
   [sim.ui.action-row :as action-row]
   [sim.ui.colony     :as colony]
   [sim.world         :as world]))

(use-fixtures :each colony/with-atoms)

(defn- with-all [w es] (reduce (fn [[w ids] e] [(entity/add-entity w e) (conj ids (:next-entity-id w))]) [w []] es))

(def ^:private crate (assoc (entity/make-built :old-crate [9 5]) :holds {:goods {}}))

(def ^:private things
  (with-all (-> (colony/quiet) (colony/person "Ada Reed" [10 10]) (colony/person "Jo Hale" [12 10]))
    [(entity/make-tree [3 3]) (assoc (entity/make-tree [4 3]) :growth 0.05)
     (entity/make-flora :berry-bush [5 3] 1.0) (entity/make-item :wood [6 6] 20)
     (entity/make-built :wall [8 8]) (entity/make-blueprint :wall [9 8]) crate]))

(def ^:private w (first things))
(def ^:private people (mapv :id (entity/colonists w)))
(def ^:private thing (zipmap [:tree :sapling :bush :wood :wall :plan :crate] (second things)))

(defn- labels [w ids] (mapv #(if (:cannot %) [(:label %)] (:label %)) (remove (comp #{"Draft" "Torch"} :label) (actions/row w ids))))
(defn- act [w id & ids] (actions/act w id (vec ids)))
(defn- e [w k] (entity/entity w (thing k)))

(deftest who-has-which-button
  (is (= [] (labels w [])))
  (is (= [["Stop"] "Look"] (labels w people)) "what cannot be done now is in brackets")
  (is (= ["Chop"] (labels w [(thing :tree)])))
  (is (= [["Chop"]] (labels w [(thing :sapling)])))
  (is (= ["Chop"] (labels w [(thing :sapling) (thing :tree)])) "one who can is enough")
  (is (= ["Harvest"] (labels w [(thing :bush)])))
  (is (= ["Chop" "Harvest"] (labels w [(thing :bush) (thing :tree)])))
  (is (= [] (labels w [(thing :wood)])))
  (is (= ["Take down"] (labels w [(thing :wall)])))
  (is (= ["Cancel"] (labels w [(thing :plan)])))
  (is (= ["Open" "Take down"] (labels w [(thing :crate)]))))

(deftest plants-are-ordered-and-called-off
  (let [ids  [(thing :sapling) (thing :tree) (thing :bush)]
        w'   (apply act w :chop ids)]
    (is (= [nil true nil] (map #(:chop? (e w' %)) [:sapling :tree :bush])) "neither the young nor the bush")
    (is (= (e w' :tree) (e (command/mark-plants w :chop [3 3] [4 3] true) :tree)) "as the tool does it")
    (is (= [["Chop"] "Cancel"] (labels w' [(thing :tree)])))
    (is (= (:entities w) (:entities (apply act w' :cancel ids))))))

(deftest buildings-are-taken-down-or-stay
  (let [w' (act w :take-down (thing :wall) (thing :plan) (thing :crate))]
    (is (= [true nil true] (map #(:deconstruct? (e w' %)) [:wall :plan :crate])))
    (is (:open? (e w' :crate)) "it has to be opened first")
    (is (some? (e w' :plan)) "a plan is given up by Cancel")
    (let [w'' (act w' :cancel (thing :wall) (thing :plan) (thing :crate))]
      (is (= [(e w :wall) nil (e w :crate)] (map #(e w'' %) [:wall :plan :crate])))))
  (testing "what was brought to a plan stays"
    (let [w' (act (entity/update-entity w (thing :plan) assoc :delivered {:stone 3}) :cancel (thing :plan))]
      (is (= [3] (map :count (filter #(= [9 8] (:pos %)) (entity/items w'))))))))

(deftest a-crate-is-opened-or-stays-shut
  (let [w' (act w :open (thing :crate))]
    (is (:open? (e w' :crate)))
    (is (= [["Open"] "Take down" "Cancel"] (labels w' [(thing :crate)])))
    (is (= (e w :crate) (e (act w' :cancel (thing :crate)) :crate)))))

(deftest stop-ends-the-job-and-puts-down-what-is-carried
  (let [[ada jo] people
        w    (-> w (job/assign ada (job/haul (thing :wood) [20 20])))
        w    (nth (iterate simulation/tick w) 200)]
    (is (= (thing :wood) (:carrying (entity/entity w ada))))
    (let [w' (act w :stop ada jo)]
      (is (= [nil nil] ((juxt :job :carrying) (entity/entity w' ada))))
      (is (some? (:pos (e w' :wood))))
      (is (nil? (:job (entity/entity (simulation/tick w') ada))) "they stand a moment")
      (is (some? (:job (entity/entity (nth (iterate simulation/tick w') 200) ada))) "and go on with their life")))
  (testing "somebody who breaks down cannot be stopped"
    (let [w' (entity/update-entity w (first people) assoc :mental-state {:id :sad-wander :age 0} :job (job/go-to [2 2]))]
      (is (str/includes? (:cannot (first (filter #(= :stop (:id %)) (actions/row w' (subvec people 0 1))))) "orders"))
      (is (identical? w' (act w' :stop (first people)))))))

(deftest a-switch-goes-off-only-when-all-are-on
  (try
    (plug/add! :action {:id ::lamp :sign :ok :label "Lamp" :for (constantly true) :on? (fn [_ e] (:lamp e))
                        :do  (fn [w ids] (reduce #(entity/update-entity %1 %2 assoc :lamp true) w ids))
                        :off (fn [w ids] (reduce #(entity/update-entity %1 %2 dissoc :lamp) w ids))})
    (let [[ada jo] people
          lamps  (fn [w] (mapv #(:lamp (entity/entity w %)) people))
          one    (act w ::lamp ada)]
      (is (= [true nil] (lamps one)))
      (is (= [true true] (lamps (act one ::lamp ada jo))) "mixed: all on")
      (is (= [nil nil] (lamps (-> one (act ::lamp ada jo) (act ::lamp ada jo))))))
    (finally (plug/remove! :action ::lamp))))

(deftest keys-do-the-same-as-the-buttons
  (reset! world/world w)
  (ui/start-over! 0 0)
  (ui/choose! [(thing :tree)])
  (is (nil? (action-row/press-key! "H" 32)) "there is no such button")
  (is (action-row/press-key! "C" 32))
  (is (:chop? (e @world/world :tree)))
  (is (action-row/press-key! "C" 32) "it is there, but does nothing now")
  (ui/open-pane! :work)
  (is (nil? (action-row/press-key! "Z" 32)) "none while something else is open")
  (is (:chop? (e @world/world :tree))))

(deftest no-key-means-two-things
  (let [taken #{"W" "A" "S" "D" "N"}
        w     (colony/busy)
        w     (reduce entity/add-entity (assoc w :entities (merge (:entities w))) (map #(assoc (entity/entity (first things) %) :pos [1 1]) (vals thing)))]
    (is (= #{} (set/intersection taken (set (keep :key (plug/entries :action))))) "those of the camera and of what comes next")
    (doseq [[kind es] (group-by :kind (vals (:entities w)))
            :let [there (filter (fn [{:keys [for]}] (some #(for w %) es)) (plug/entries :action))]]
      (is (= [] (for [[k n] (frequencies (keep :key there)) :when (< 1 n)] [kind k]))))))

(deftest what-a-button-explains-leads-somewhere
  (doseq [{:keys [id tip]} (plug/entries :action)
          text (cons tip (map :says (vals (select-keys (defs/all :topic) [:orders :drafted]))))
          [_ link] (re-seq #"\]\(([^)]+)\)" (str text))]
    (is (contains? (defs/all :topic) (keyword link)) (str id " leads to " link))))
