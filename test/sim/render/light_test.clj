(ns sim.render.light-test
  "Which entities emit light, and which of them the glow pass keeps for a frame.
   Pure: no GL, no window."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.world  :as world]
   [sim.render.light :as light]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- w-with [& entities]
  (reduce entity/add-entity (world/initial-world {:width 40 :height 40 :seed 1}) entities))

(def ^:private all-bounds [0 0 39 39])

(deftest only-built-emitters-glow
  (testing "a built campfire yields one light with its def's radius/color/intensity"
    (let [w  (w-with (entity/make-built :campfire [5 5]))
          ls (light/lights w all-bounds)]
      (is (= 1 (count ls)))
      (let [l (first ls)]
        (is (= [5 5] (:pos l)))
        (is (= 10.0 (:radius l)))
        (is (= [1.0 0.58 0.26] (:color l)))
        (is (= 0.55 (:intensity l))))))
  (testing "a wall emits nothing (no :light key)"
    (is (empty? (light/lights (w-with (entity/make-building [5 5])) all-bounds))))
  (testing "an UNBUILT campfire is a plan, not a fire"
    (is (empty? (light/lights (w-with (entity/make-blueprint :campfire [5 5]))
                              all-bounds)))))

(deftest culling-keeps-lights-whose-radius-spills-on-screen
  (let [w (w-with (entity/make-built :campfire [2 2])       ; 4 cells outside, radius 10
                  (entity/make-built :campfire [35 35]))]   ; far beyond radius+bounds
    (let [ls (light/lights w [6 6 20 20])]
      (is (= [[2 2]] (mapv :pos ls))
          "a fire just off the edge still spills light onto the screen; one far
           beyond its radius is dropped"))))

(deftest output-is-id-ascending
  (let [w  (w-with (entity/make-built :campfire [9 9])
                   (entity/make-built :campfire [1 1])
                   (entity/make-built :campfire [5 5]))
        ls (light/lights w all-bounds)]
    (is (= (sort (map :id ls)) (map :id ls)) "deterministic draw order")))

(deftest light-def-validates
  (testing "the shipped campfire :light passes the thing-entry spec"
    (is (some? (:light (defs/thing :campfire)))))
  (testing "a malformed light is rejected at load"
    (is (thrown? clojure.lang.ExceptionInfo
                 (defs/load-sources!
                   {:thing [{:bad-fire {:kind :building :ticker-type :long
                                        :light {:radius 0 :color [1.0 0.7 0.4]}}}]}))
        "radius 0 is not a light")
    (is (thrown? clojure.lang.ExceptionInfo
                 (defs/load-sources!
                   {:thing [{:bad-fire {:kind :building :ticker-type :long
                                        :light {:radius 4 :color [1.0 0.7 0.4 0.2]}}}]}))
        "a 4-element color is not an [r g b]")))
