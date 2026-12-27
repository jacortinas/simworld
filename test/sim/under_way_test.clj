(ns sim.under-way-test
  (:require
   [clojure.string :as str]
   [clojure.test  :refer [deftest is]]
   [sim.entity    :as entity]
   [sim.research  :as research]
   [sim.ui.colony :as colony]
   [sim.under-way :as under-way]
   [sim.zone      :as zone]))

(defn- line [w key] (first (filter #(= key (:key %)) (under-way/work w))))

(deftest nothing-is-under-way-at-first
  (is (= [] (under-way/work (colony/quiet)))))

(deftest sites-of-one-kind-are-one-line
  (let [w (reduce (fn [w x] (entity/add-entity w (entity/make-blueprint :wood-wall [x 3]))) (colony/quiet) [3 4 5])]
    (is (= ["3 left" 0.0] ((juxt :value :progress) (line w [:site :wood-wall]))))
    (is (str/includes? (first (:lines (line w [:site :wood-wall]))) "15 wood"))
    (is (= [:entity (:id (first (entity/blueprints w)))] (:go (line w [:site :wood-wall]))))))

(deftest research-says-how-far-it-is
  (let [w (-> (colony/quiet) (research/choose :stonework) (assoc-in [:research :points :stonework] 3000.0))]
    (is (= ["25%" 0.25] ((juxt :value :progress) (line w [:node :stonework]))))
    (is (str/includes? (first (:lines (line w [:node :stonework]))) "waits for a"))))

(deftest a-field-says-when-it-is-ripe
  (let [[w id] (zone/paint (colony/quiet) :growing [3 3] [5 5] :props {:crop :rice-plant})]
    (is (nil? (line w [:field id])) "not before it is sown")
    (let [l (line (entity/add-entity w (entity/make-flora :rice-plant [3 3] 0.0)) [:field id])]
      (is (= "Rice field" (:label l)))
      (is (re-find #"^\d+ days$" (:value l))))))
