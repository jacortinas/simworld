(ns sim.ui.zone-pane-test
  "The pane of a selected zone: what it says, where its buttons are, and which one a click
   lands on. Drawing and the commands behind the buttons are not tested here."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.entity       :as entity]
   [sim.roof         :as roof]
   [sim.tile         :as tile]
   [sim.ui.zone-pane :as zp]
   [sim.world        :as world]
   [sim.zone         :as zone]))

(defn- field [known?]
  (let [[w id] (zone/paint (cond-> (world/initial-world {:width 8 :height 8})
                             known? (assoc-in [:research :done] #{:planting}))
                           :growing [1 1] [3 2] :props {:crop :rice-plant})]
    [w (zone/zone w id)]))

(deftest a-field-offers-every-crop-the-colony-knows
  (let [[w z]   (field true)
        buttons (:buttons (zp/layout w z [8 34]))]
    (is (= [[:grow :rice-plant] [:grow :potato-plant] [:grow :corn-plant] [:grow :strawberry-plant]
            [:toggle :sow?] [:toggle :cut?] [:delete]]
           (map :id buttons)))
    (is (= [[:grow :rice-plant]] (map :id (filter #(= :strong (:state %)) buttons))) "the chosen one stands out")
    (is (= "Rice plant: 5 days, gives 6" (:label (first buttons))))
    (is (re-find #"\(skill 5\)" (:label (nth buttons 3))) "and what skill the last one takes"))
  (testing "the days are those it takes in the soil of this zone"
    (let [[w z]  (field true)
          label  #(:label (first (:buttons (zp/layout % z [8 34]))))
          gravel (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :gravel)) w (:cells z))]
      (is (= "Rice plant: 8 days, gives 6" (label gravel)))))
  (testing "a stockpile can only be deleted"
    (let [w (zone/add-stockpile (world/initial-world {:width 8 :height 8}) [1 1] [2 2])]
      (is (= [[:delete]] (map :id (:buttons (zp/layout w (first (zone/zones w)) [8 34]))))))))

(deftest it-says-how-the-field-does
  (let [[w z] (field true)
        says  (fn [w z] (map (comp :s :row) (:rows (zp/layout w z [8 34]))))]
    (is (= "0 of 6 cells sown" (first (says w z))))
    (is (= "1 of 6 cells sown, 40% grown"
           (first (says (entity/add-entity w (entity/make-flora :rice-plant [1 1] 0.4)) z))))
    (is (= "Nothing new is being sown" (second (says w (assoc z :sow? false)))))
    (testing "and when there is nobody to sow what was chosen"
      (is (= "Nobody here can sow this" (second (says w z))))
      (let [w (entity/add-entity w (assoc (entity/make-pawn "Ann" [5 5]) :skills {:plants {:level 4 :xp 0}}))]
        (is (= "Sown and harvested without orders" (second (says w z))))
        (is (= "Too dark under a roof: 1 cells" (second (says (roof/set-roof-in w 1 1 :thin) z))))
        (is (= "Too dark under a roof: all of it"
               (second (says (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) w (:cells z)) z))))
        (is (= "Nobody here can sow this" (second (says w (assoc z :crop :strawberry-plant)))))))))

(deftest everything-lies-inside-the-pane-and-nothing-overlaps
  (let [[w z] (field true)
        {[px py pw ph] :pane :keys [rows buttons]} (zp/layout w z [8 34])
        rects (map :rect (concat rows buttons))]
    (is (= [8 34] [px py]))
    (doseq [[x y w h] rects]
      (is (and (<= px x) (<= py y) (<= (+ x w) (+ px pw)) (<= (+ y h) (+ py ph)))))
    (is (apply >= (mapcat (fn [[_ y _ h]] [(+ y h) y]) rects)) "one under the other")))

(deftest a-click-finds-its-button
  (let [[w z] (field true)
        lay   (zp/layout w z [8 34])
        vh    600]
    (doseq [{:keys [id] [x y w h] :rect} (:buttons lay)]
      (is (= id (zp/hit lay vh (+ x (/ w 2)) (- vh (+ y (/ h 2)))))))
    (let [[x y _ h] (:pane lay)]
      (is (= :pane (zp/hit lay vh (+ x 2) (- vh (+ y h -2)))) "the title bar swallows a click"))
    (is (nil? (zp/hit lay vh 700 20)))))
