(ns sim.things-test
  "What the def of a building may say though nothing of the core's says it yet: what ground it stands :on, and
   that the player is asked first before it is taken down. Tried on a pit to lay somebody in, that there is only here."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.actions     :as actions]
   [sim.command     :as command]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.tile        :as tile]
   [sim.ui-state    :as ui]
   [sim.ui.colony   :as colony]
   [sim.ui.measure  :as measure]
   [sim.ui.scene    :as scene]
   [sim.world       :as world]))

(def ^:private pit
  {:kind :building :label "Pit" :ticker-type :never :size [1 2] :from-start? true :on #{:grass :dirt} :work-to-build 100
   :ask-first {:when :holds-body :says "{holds-body} lies in it. If it is taken down, they lie on the ground again."}})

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

;; --- the question before it is taken down -------------------------------------------------------

(defmacro ^:private playing [w & body]
  `(colony/with-atoms (fn [] (reset! world/world ~w) (ui/ask! nil) ~@body)))

(defn- question [] (colony/pane (colony/frame [1280 800] @world/world {:asking (ui/asking)}) :question))

(def ^:private cemetery
  (delay (meadow (assoc (entity/make-built :pretend/pit [3 3]) :holds-body "Ana Bow")
                 (entity/make-built :pretend/pit [5 3])
                 (assoc (entity/make-built :pretend/pit [7 3]) :holds-body "Bo Cole"))))

(deftest a-pit-with-somebody-in-it-is-not-taken-down-just-so
  (let [marked #(mapv (comp boolean :deconstruct?) (entity/buildings @world/world))]
    (doseq [[how order!] {"with the tool"   #(command/deconstruct-span! [3 4] [9 4])
                          "with the button" #(do (ui/choose! (map :id (entity/buildings @world/world))) (command/act! :take-down))}]
      (testing how
        (playing @cemetery
          (order!)
          (is (= [false true false] (marked)) "the empty one goes at once")
          (doseq [said ["Take down?" "Ana Bow lies in it." "Bo Cole lies in it."]]
            (is (str/includes? (colony/words (question)) said)))
          (colony/click! (question) "Leave them")
          (is (nil? (ui/asking)))
          (is (= [false true false] (marked)) "they stay")
          (order!)
          (colony/click! (question) "Take down")
          (is (= [true true true] (marked)))
          (is (nil? (question)) "and it is not asked again"))))
    (testing "what is only planned is given up without a word"
      (playing (meadow (assoc (entity/make-blueprint :pretend/pit [3 3]) :holds-body "Ana Bow"))
        (command/deconstruct-building! 3 3)
        (is (empty? (entity/buildings @world/world)))
        (is (nil? (ui/asking)))))
    (testing "nor is there a question about a wall"
      (is (= {} (actions/questions (meadow (entity/make-built :wood-wall [3 3])) :take-down [1]))))))

(deftest the-question-has-room
  (let [w (reduce entity/add-entity (colony/busy)
                  (for [i (range 9)] (assoc (entity/make-built :pretend/pit [(+ 2 (* 2 i)) 25]) :holds-body (str "Bartholomew Featherstonehaugh the " (inc i) "th"))))]
    (doseq [[room percent] measure/rooms, n [1 2 9]
            :let [ids (take n (map :id (filter :holds-body (entity/buildings w))))]]
      (is (= [] (measure/at-real-pixels
                 percent
                 #(filterv (fn [fault] (str/starts-with? fault ":question"))
                           (measure/faults room (scene/look (colony/frame room w {:asking {:action :take-down :ids ids}})) {}))))
          (str n " " room " " percent)))))
