(ns farming.pane-test
  "What the player is told of a field, and what a click changes about it."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing]]
   [farming.farming :as farming]
   [farming.pane    :as farm]
   [sim.entity      :as entity]
   [sim.roof        :as roof]
   [sim.tile        :as tile]
   [sim.ui-state    :as ui]
   [sim.ui.colony   :as colony]
   [sim.under-way   :as under-way]
   [sim.world       :as world]
   [sim.zone        :as zone]))

(defn- pane [w view id] (colony/pane (colony/frame [1280 800] w view) id))
(defn- playing
  "Call (f) with `w` as the world, and nothing touched yet."
  [w f]
  (colony/with-atoms #(do (reset! world/world w) (reset! ui/ui-state @#'ui/at-first) (f))))

(defn- field []
  (let [[w id] (zone/paint (assoc-in (colony/quiet) [:research :done] #{:planting}) :growing [1 1] [3 2] :props {:crop :rice-plant})]
    [w (zone/zone w id)]))

(deftest a-field-offers-every-crop-the-colony-knows
  (let [[w z] (field)
        zone  (pane w {:selected-zone (:id z)} :zone)]
    (doseq [s ["Rice" "Potato" "Corn" "Strawberry" "Sow it" "Cut other plants" "0 of 6 cells sown"]]
      (is (some? (some #{s} (keep :s (colony/all-parts zone)))) s))
    (is (= "Ripe in 5 days in this soil." (ffirst (:lines (farm/crop-tip w z :rice-plant)))))
    (is (= "It takes Plants 5 to sow." (first (last (:lines (farm/crop-tip w z :strawberry-plant))))))
    (testing "the days are those it takes in the soil of this zone"
      (let [gravel (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :gravel)) w (:cells z))]
        (is (= "Ripe in 8 days in this soil." (ffirst (:lines (farm/crop-tip gravel z :rice-plant)))))))
    (playing w (fn []
                 (colony/click! zone "Corn")
                 (is (= :corn-plant (:crop (zone/zone @world/world (:id z)))))
                 (colony/click! zone "Sow it")
                 (is (false? (:sow? (zone/zone @world/world (:id z)))))
                 (colony/click! zone "Delete")
                 (is (empty? (zone/zones @world/world)))))))

(deftest a-field-says-how-it-does
  (let [[w z] (field)
        says  (fn [w z] (first (farming/says w z)))
        able  (entity/add-entity w (assoc (entity/make-pawn "Ann" [5 5]) :skills {:plants {:level 4 :xp 0}}))]
    (is (= "Nothing new is being sown." (says w (assoc z :sow? false))))
    (is (str/starts-with? (says w z) "Nobody here can sow this."))
    (is (= "Sown and harvested without orders." (says able z)))
    (is (= "1 cell lies under a roof, where this does not grow." (says (roof/set-roof-in able 1 1 :thin) z)))
    (is (str/starts-with? (says (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) able (:cells z)) z) "All of it"))
    (is (str/starts-with? (says able (assoc z :crop :strawberry-plant)) "Nobody here"))))

(defn- line [w key] (first (filter #(= key (:key %)) (under-way/work w))))

(deftest a-field-says-when-it-is-ripe
  (let [[w id] (zone/paint (colony/quiet) :growing [3 3] [5 5] :props {:crop :rice-plant})]
    (is (nil? (line w [:field id])) "not before it is sown")
    (let [l (line (entity/add-entity w (entity/make-flora :rice-plant [3 3] 0.0)) [:field id])]
      (is (= "Rice field" (:label l)))
      (is (re-find #"^\d+ days$" (:value l))))))
