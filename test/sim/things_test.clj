(ns sim.things-test
  "What the def of a building may say though nothing of the core's says it yet: what ground it stands :on. Tried
   on a pit to lay somebody in, that there is only here."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.command     :as command]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.tile        :as tile]
   [sim.world       :as world]))

(def ^:private pit
  {:kind :building :label "Pit" :ticker-type :never :size [1 2] :from-start? true :on #{:grass :dirt} :work-to-build 100})

(use-fixtures :once
  (fn [run]
    (let [content (defs/content)]
      (defs/load-sources! (update-vals (assoc-in content [:thing :pretend/pit] pit) vector))
      (try (run)
           (finally (defs/load!))))))

(defn- meadow [& entities]
  (reduce entity/add-entity (assoc (world/initial-world {:width 20 :height 20}) :storyteller {:def :nobody}) entities))

;; --- the ground ---------------------------------------------------------------------------

(deftest it-can-only-be-built-on-its-ground
  (let [w    (meadow)
        on   (fn [terrain] (update w :grid tile/set-tile 5 6 terrain))
        can? (fn [w] (command/can-place? w :pretend/pit [5 5]))]
    (is (= [true true false false] (map (comp can? on) [:grass :dirt :gravel :rough-stone])) "every cell of it")
    (is (command/can-place? (on :rough-stone) :wood-wall [5 6]) "what names no ground stands on any")))
