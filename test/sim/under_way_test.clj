(ns sim.under-way-test
  (:require
   [clojure.string :as str]
   [clojure.test  :refer [deftest is]]
   [sim.entity    :as entity]
   [sim.ui.colony :as colony]
   [sim.under-way :as under-way]))

(defn- line [w key] (first (filter #(= key (:key %)) (under-way/work w))))

(deftest nothing-is-under-way-at-first
  (is (= [] (under-way/work (colony/quiet)))))

(deftest sites-of-one-kind-are-one-line
  (let [w (reduce (fn [w x] (entity/add-entity w (entity/make-blueprint :wood-wall [x 3]))) (colony/quiet) [3 4 5])]
    (is (= ["3 left" 0.0] ((juxt :value :progress) (line w [:site :wood-wall]))))
    (is (str/includes? (first (:lines (line w [:site :wood-wall]))) "15 wood"))
    (is (= [:entity (:id (first (entity/blueprints w)))] (:go (line w [:site :wood-wall]))))))
