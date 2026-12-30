(ns fungus.fungus-test
  "Mushrooms on a fungal floor: people sow and harvest them without orders, by torchlight, and light and
   cold only stop them. A field on soil is what it was."
  (:require
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing]]
   [sim.calendar     :as calendar]
   [farming.pane :as field]
   [sim.command      :as command]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [farming.farming :as farming]
   [sim.flora        :as flora]
   [sim.heat         :as heat]
   [sim.inspect      :as inspect]
   [sim.light        :as light]
   [sim.roof         :as roof]
   [sim.save         :as save]
   [sim.simulation   :as simulation]
   [sim.think        :as think]
   [sim.tile         :as tile]
   [sim.tools        :as tools]
   [sim.ui-state     :as ui]
   [sim.ui.systems]
   [farming.pane :as field]
   [sim.under-way    :as under-way]
   [sim.weather      :as weather]
   [sim.world        :as world]
   [sim.zone         :as zone]))

(def ^:private day (long calendar/ticks-per-day))
(defn- cells-of [x0 y0 x1 y1] (for [y (range y0 (inc y1)) x (range x0 (inc x1))] [x y]))
(defn- set-ground [w cells t] (reduce (fn [w [x y]] (update w :grid tile/set-tile x y t)) w cells))
(defn- set-roof [w cells r] (reduce (fn [w [x y]] (update w :roof-grid roof/set-roof x y r)) w cells))

(def ^:private room (cells-of 4 4 8 7))

(def ^:private cellar
  "A dark room dug into a mountain, all of it fungal floor, with a field of mushrooms on 3 by 2 cells."
  (let [all (cells-of 0 0 12 11)]
    (-> (world/initial-world {:width 13 :height 12 :seed 7})
        (assoc :storyteller {:def :nobody})
        (set-ground all :stone) (set-roof all :thick)
        (set-ground room :deep-fungal-floor)
        (assoc-in [:gloom :seen] (set (range (* 13 12))))
        (zone/paint :growing [5 4] [7 5] :props {:crop :cellar-cap})
        first)))

(defn- farmer [at] (assoc (entity/make-pawn "Ann" at)
                          :needs {:food 1.0 :rest 1.0 :recreation 1.0} :skills {:plants {:level 8 :xp 0}}))
(defn- run [w n] (nth (iterate simulation/tick w) n))
(defn- until [w pred cap]
  (loop [w w n 0] (if (or (pred w) (>= n cap)) w (recur (simulation/tick w) (inc n)))))
(defn- growing [w] (filter #(= :cellar-cap (:def %)) (entity/trees w)))
(defn- planted [w growth] (reduce #(entity/add-entity %1 (entity/make-flora :cellar-cap %2 growth)) w (:cells (first (:zones w)))))
(defn- grown-by [w ticks] (let [p #(:growth (first (growing %)))] (- (p (run w ticks)) (p w))))
(defn- playing [w f]
  (let [saved @world/world shown @ui/ui-state]
    (try (reset! world/world w) (ui/select! nil) (f)
         (finally (reset! world/world saved) (reset! ui/ui-state shown)))))

(deftest a-field-in-the-dark-is-worked-without-orders
  (let [w0    (assoc-in (entity/add-entity cellar (farmer [4 6])) [:terms :house :torches] :always)
        lit?  (volatile! false)
        sown  (until w0 (fn [w] (when (seq (filter :carrier (light/lights w))) (vreset! lit? true)) (= 6 (count (growing w)))) 4000)]
    (is (= 6 (count (growing sown))))
    (is @lit? "and whoever sowed it had a torch in their hand, as the house has it here")
    (is (< (:clock sown) (* 6 400)) "nobody was sent away by their own light and came back")
    (testing "harvested when it is ripe, and sown again"
      (let [ripe  (reduce (fn [w {:keys [id]}] (entity/update-entity w id assoc :growth 1.0)) sown (growing sown))
            again (until ripe #(and (= 6 (count (growing %))) (every? (fn [p] (< (:growth p) 0.5)) (growing %))) 6000)]
        (is (every? #(< (:growth %) 0.5) (growing again)))
        (is (<= 25 (reduce + (map :count (filter #(= :mushrooms (:def %)) (entity/items again)))) 36) "about 6 for each cell")))))

(deftest six-days-by-day-and-by-night
  (let [w (planted cellar 0.1)]
    (is (= 6.0 (flora/days-to-grow :cellar-cap :fungal-floor)))
    (doseq [hour [0 12]]
      (is (< 0.95 (* 6 8 (grown-by (assoc w :clock (calendar/tick-of 3 hour)) (quot day 8))) 1.05) (str "at " hour)))))

(deftest light-stops-it-and-does-no-harm
  (let [w     (planted cellar 0.5)
        torch (entity/add-entity w (entity/make-built :torch [8 7]))
        open  (set-roof w room nil)
        plant #(first (growing %))]
    (is (nil? (flora/held-up w (plant w))))
    (is (= :light (flora/held-up torch (first (filter #(= [7 5] (:pos %)) (growing torch))))))
    (is (= :roof (flora/held-up open (plant open))))
    (is (zero? (grown-by (assoc open :clock (calendar/tick-of 3 12)) 2000)))
    (is (= 6 (count (growing (run open 2000)))))
    (is (some #{"  Too light to grow"} (inspect/describe-tile torch [7 5])))
    (is (pos? (:bright (farming/summary torch (first (:zones torch))))))))

(deftest cold-stops-it-and-does-no-harm
  (let [w     (planted cellar 0.5)
        plant (first (growing w))
        snow  (assoc w :active-incidents [{:def :cold-snap :since (- (:clock w) 6000) :until (+ (:clock w) (* 3 day))}])]
    (testing "it goes by the warmth of its cell, and not by the weather"
      (is (nil? (flora/held-up snow plant)))
      (is (pos? (grown-by snow 500))))
    (with-redefs [heat/degrees (fn ^double [_ _] -3.0)]
      (is (= :cold (flora/held-up w plant)))
      (is (= 6 (count (growing (run w 1000)))))
      (is (zero? (grown-by w 1000)))
      (is (= :cold (:held-up (farming/summary w (first (:zones w))))))
      (is (empty? (farming/to-sow cellar (delay #{})))))
    (is (= 6 (count (farming/to-sow cellar (delay #{})))))))

(defn- hut
  "A wooden hut with a field in it on the last night of a hard frost, twelve hours before dawn. With a `fire?`
   there is a campfire in its corner, and a wall between that and the field which leaves a way round."
  [fire?]
  (let [all    (cells-of 10 10 18 16)
        inside (set (cells-of 11 11 17 15))
        clock  (- (* 5 day) (quot day 2))
        wall   (fn [w cell] (entity/add-entity w (entity/make-built (if (= cell [14 16]) :door :wood-wall) cell)))
        w      (-> (world/initial-world {:width 30 :height 28 :seed 4})
                   (assoc :storyteller {:def :nobody} :clock clock
                          :active-incidents [{:def :cold-snap :since (- clock day) :until (+ clock day)}])
                   (set-roof all :thin)
                   (set-ground (cells-of 14 11 17 15) :fungal-floor)
                   (zone/paint :growing [14 11] [17 15] :props {:crop :cellar-cap}) first
                   (planted 0.3))]
    (reduce wall (cond-> w fire? (entity/add-entity (entity/make-built :campfire [11 11])))
            (concat (remove inside all) (when fire? (cells-of 13 11 13 14))))))

(deftest a-hut-in-a-hard-frost
  (let [night (quot day 2) state #(:held-up (farming/summary % (first (:zones %))))]
    (testing "one fire keeps the field growing"
      (let [w (run (hut true) night)]
        (is (< (weather/degrees w) -18.0) "outside")
        (is (every? #(< 0.0 (heat/degrees w (:pos %))) (growing w)))
        (is (nil? (state w)))
        (is (every? #(< 0.32 (:growth %)) (growing w)))))
    (testing "without one it waits, and nothing is lost"
      (let [w (run (hut false) night)]
        (is (every? #(< (heat/degrees w (:pos %)) -10.0) (growing w)))
        (is (= :cold (state w)))
        (is (= 20 (count (growing w))))
        (is (zero? (grown-by w 500)))
        (is (pos? (grown-by (run (assoc w :active-incidents []) (* 2 night)) 500)) "it goes on after the frost")))))

(deftest soil-takes-planting-and-this-does-not
  (let [grass (world/initial-world {:width 12 :height 12})
        both  (-> grass (set-ground (cells-of 6 0 11 11) :fungal-floor) (set-roof (cells-of 6 0 11 11) :thin))
        crops (fn [w] (map (juxt :crop #(count (:cells %))) (:zones w)))
        drag  (fn [w a b] (playing w #(do (command/paint-zone! :growing a b) @world/world)))
        locked (:locked-by (tools/tool :zone-growing))]
    (testing "with nothing learned and no such floor, there is nothing to sow"
      (is (= :planting (locked grass)))
      (is (nil? (farming/first-crop grass)))
      (is (empty? (:zones (drag grass [1 1] [3 3])))))
    (testing "the floor is all it takes, and soil waits as before"
      (is (nil? (locked both)))
      (is (= [[:cellar-cap 12]] (crops (drag both [4 1] [9 3])))))
    (testing "one stroke over both, and each has a crop that grows there"
      (let [able (assoc-in both [:research :done] #{:planting})
            w    (drag able [4 1] [9 3])]
        (is (= [[:potato-plant 6] [:cellar-cap 12]] (crops w)))
        (is (= [[:potato-plant 6] [:cellar-cap 18]] (crops (drag w [8 3] [9 6]))) "a zone grows on its own ground")
        (is (= [[:rice-plant :potato-plant :corn-plant :strawberry-plant] [:cellar-cap]] (map #(farming/choices w %) (:zones w))))
        (playing w (fn []
                     (field/grow! (:id (first (:zones w))) :cellar-cap)
                     (is (= :potato-plant (:crop (first (:zones @world/world)))) "nor is it sown with what would not grow")))))))

(deftest the-player-is-told-of-it
  (let [w  (entity/add-entity (planted cellar 0.5) (farmer [4 6]))
        z  (first (:zones w))
        says #(first (farming/says % (first (:zones %))))]
    (is (= "Ripe in 6 days in the dark." (ffirst (:lines (field/crop-tip w z :cellar-cap)))))
    (is (= "Sown and harvested without orders." (says w)))
    (is (= "2 cells have too much light or no roof. This grows in the dark." (says (set-roof w [[5 4] [6 4]] nil))))
    (is (= "All of it is other ground than this grows on." (says (set-ground w (:cells z) :deep-water))))
    (is (some #(and (= "Cellar cap field" (:label %)) (= "3 days" (:value %))) (under-way/work w)))))

(deftest saved-with-a-field-half-sown
  (let [w (run (entity/add-entity cellar (farmer [4 6])) 350)
        f (java.io.File/createTempFile "field" "")]
    (.delete f) (.mkdirs f)
    (binding [save/*save-dir* (str f)]
      (save/save! w "field")
      (let [l (save/load! "field") bare #(dissoc % :schedule :kinds :item-cells)]
        (is (< 0 (count (growing w)) 6))
        (is (= (bare (run w 1500)) (bare (run l 1500))))))))

(deftest ripe-ones-glow-and-it-stays-dark
  (let [glow  (fn [w] (:field-glow (run w 60)))
        big   (reduce (fn [w cell] (entity/add-entity w (entity/make-flora :cellar-cap cell 0.9)))
                      (set-ground (world/initial-world {:width 40 :height 40}) (cells-of 0 0 39 39) :fungal-floor)
                      (cells-of 0 0 19 9))
        w     (run (planted cellar 0.9) 60)]
    (is (empty? (glow (planted cellar 0.6))) "not before they are ripe")
    (is (= 15 (count (glow big))) "200 of them are 15 lights")
    (is (= 15 (count (set (map :id (glow big))))))
    (is (seq (:field-glow w)))
    (is (some #{(first (:field-glow w))} (light/lights w)) "and it is a light like any other")
    (testing "none of them stops another"
      (is (every? #(< 0.0 (light/standing-glow w %) light/dark-below) (:cells (first (:zones w)))))
      (is (every? nil? (map #(flora/held-up w %) (growing w))))
      (is (pos? (grown-by w 500))))
    (testing "picked, and it is dark there"
      (is (empty? (glow (reduce #(entity/remove-entity %1 (:id %2)) w (growing w))))))))
