(ns sim.things-test
  "What the def of a building may say though nothing of the core's says it yet: what ground it stands :on, that
   the player is asked first before it is taken down, which pane it :opens, and that it burns its fuel :in-use?
   only. Tried on two things that there are only here: a pit to lay somebody in, and an oven."
  (:require
   [clojure.string  :as str]
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [research.bench :as bench]
   [sim.actions     :as actions]
   [sim.command     :as command]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [fuel.fuel        :as fuel]
   [sim.heat        :as heat]
   [sim.inspect     :as inspect]
   [sim.job         :as job]
   [sim.light       :as light]
   [sim.maps        :as maps]
   [sim.plug        :as plug]
   [sim.simulation  :as simulation]
   [sim.tile        :as tile]
   [sim.ui-state    :as ui]
   [sim.ui.colony   :as colony]
   [sim.ui.kit      :as kit]
   [sim.ui.layout   :as layout]
   [sim.ui.measure  :as measure]
   [sim.ui.scene    :as scene]
   [sim.world       :as world]))

(def ^:private pit
  {:kind :building :label "Pit" :ticker-type :never :size [1 2] :from-start? true :on #{:grass :dirt} :work-to-build 100
   :ask-first {:when :lies :says "{name} lies in it. If it is taken down, they lie on the ground again."}})

(def ^:private oven
  {:kind :building :label "Oven" :ticker-type :never :size [2 1] :bench-for :research :opens :pretend/oven :graphic :campfire
   :light {:radius 3 :color [1.0 0.8 0.5]} :heat {:degrees 8 :until 28}
   :fuel {:material :wood :holds 20 :per-day 160 :in-use? true :graphic :campfire-out}})

(defn- oven-pane [{:keys [room world] view :ui :as frame}]
  (when (= :pretend/oven (layout/showing frame))
    (let [[x y w :as rect] (layout/bottom-left room :pretend/oven)]
      (kit/pane :pretend/oven rect
                [(kit/text [(+ x 12) (+ y 12) (- w 24) 24] (str "Bills of " (:id (entity/entity world (ui/the-one view)))))]))))

(use-fixtures :once
  (fn [run]
    (let [content (defs/content)]
      (defs/load-sources! (update-vals (update content :thing assoc :pretend/pit pit :pretend/oven oven) vector))
      (plug/add! :pane {:id :pretend/oven :order 90 :w 600 :pane oven-pane})
      (try (run)
           (finally (plug/remove! :pane :pretend/oven)
                    (defs/load!))))))

(defn- meadow [& entities]
  (reduce entity/add-entity (assoc (world/initial-world {:width 20 :height 20}) :storyteller {:def :nobody}) entities))

(defn- the [w def-id] (first (filter #(= def-id (:def %)) (entity/buildings w))))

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
  (delay (meadow (assoc (entity/make-built :pretend/pit [3 3]) :lies {:name "Ana Bow"})
                 (entity/make-built :pretend/pit [5 3])
                 (assoc (entity/make-built :pretend/pit [7 3]) :lies {:name "Bo Cole"}))))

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
      (playing (meadow (assoc (entity/make-blueprint :pretend/pit [3 3]) :lies {:name "Ana Bow"}))
        (command/deconstruct-building! 3 3)
        (is (empty? (entity/buildings @world/world)))
        (is (nil? (ui/asking)))))
    (testing "nor is there a question about a wall"
      (is (= {} (actions/questions (meadow (entity/make-built :wood-wall [3 3])) :take-down [1]))))))

(deftest the-question-has-room
  (let [w (reduce entity/add-entity (colony/busy)
                  (for [i (range 9)] (assoc (entity/make-built :pretend/pit [(+ 2 (* 2 i)) 25]) :lies {:name (str "Bartholomew Featherstonehaugh the " (inc i) "th")})))]
    (doseq [[room percent] measure/rooms, n [1 2 9]
            :let [ids (take n (map :id (filter :lies (entity/buildings w))))]]
      (is (= [] (measure/at-real-pixels
                 percent
                 #(filterv (fn [fault] (str/starts-with? fault ":question"))
                           (measure/faults room (scene/look (colony/frame room w {:asking {:action :take-down :ids ids}})) {}))))
          (str n " " room " " percent)))))

;; --- its pane -----------------------------------------------------------------------------------

(deftest a-building-that-is-chosen-opens-its-pane
  (let [w    (reduce entity/add-entity (colony/busy) [(entity/make-built :pretend/oven [10 25]) (entity/make-blueprint :pretend/oven [14 25])
                                                     (entity/make-built :pretend/oven [18 25])])
        [oven plan other] (map :id (filter #(= :pretend/oven (:def %)) (entity/buildings w)))
        open (fn [view] (some-> (colony/pane (colony/frame [1280 800] w view) :pretend/oven) colony/words))]
    (is (= (str "Bills of " oven) (open {:chosen [oven]})))
    (is (= 600 (nth (:rect (colony/pane (colony/frame [1280 800] w {:chosen [oven]}) :pretend/oven)) 2)) "as wide as it says")
    (is (= [nil nil nil] (map open [{:chosen [plan]} {:chosen [oven other]} {:chosen [oven] :open :work}])) "none for a plan, for several, or under another")
    (testing "there is room for it, and for the buttons beside it"
      (doseq [[room percent] measure/rooms]
        (is (= [] (measure/at-real-pixels percent #(vec (take 5 (measure/faults room (scene/look (colony/frame room w {:chosen [oven]})) {:may-cut? (constantly true)})))))
            (str room " " percent))))))

;; --- fuel that burns in use only ------------------------------------------------------------------

(defn- cook [w pos]
  (entity/spawn w (assoc (entity/make-pawn "Ana" pos) :needs {:food 1.0 :rest 1.0 :recreation 1.0})))

(defn- at-it
  "`w` with somebody at work at the oven, and their id."
  [w]
  (let [w       (assoc-in w [:research :current] :planting)
        [w p]   (cook w [10 9])
        bench   (:id (the w :pretend/oven))]
    [(job/assign w (:id p) (bench/study bench [10 9])) (:id p)]))

(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- units [w] (fuel/units-left w (the w :pretend/oven)))

(deftest an-oven-burns-while-somebody-works-at-it
  (let [cold    (meadow (entity/make-built :pretend/oven [10 10]))
        idle    (ticks cold 1000)
        [w ana] (at-it idle)
        lit     (ticks w 1000)
        left    (ticks (job/interrupt lit ana {:idle-until 1000000}) 1000)
        gives   (fn [w] [(boolean (light/light-of (the w :pretend/oven))) (count (filter #(= [10 10] (:at %)) (heat/sources w))) (:graphic (the w :pretend/oven))])]
    (is (= 20.0 (units idle)) "nobody uses it, so it uses nothing")
    (is (= [false 0 :campfire-out] (gives idle)))
    (is (= [true 1 :campfire] (gives lit)))
    (is (= [false 0 :campfire-out] (gives (ticks (assoc-in w [:entities ana :pos] [1 1]) 20))) "not while they are on their way")
    (is (= cold (fuel/burn-system cold (entity/buildings cold))) "nor does the band for fires that burn day and night light it")
    (is (< 14.5 (units lit) 14.9) "160 a day are 5.3 in 1000 ticks")
    (is (= [false 0 :campfire-out] (gives left)))
    (is (< 14.5 (units left) 14.9) "what is in it stays there")
    (is (some #(str/includes? % "Fuel for") (inspect/describe-tile left [11 10])) "and the note says so, on each of its cells")
    (testing "a map on which nobody is left does not burn it"
      (let [then (assoc lit :clock (+ (long (:clock lit)) 5000))
            back ((:run (plug/entry :catch-up :fires)) then 5000)]
        (is (< 14.5 (units back) 14.9))))))

(deftest an-oven-that-is-empty-is-fed-and-does-not-burn-before-that
  (let [empty-one (assoc (entity/make-built :pretend/oven [10 10]) :out? true :burns-for 0)
        [w _]     (at-it (meadow empty-one))
        o         (the (ticks w 50) :pretend/oven)]
    (is (= [true 0] [(:out? o) (fuel/ticks-left w o)]) "work does not light it")
    (let [[w _] (cook (meadow empty-one (entity/make-item :wood [3 3] 60)) [5 5])
          w     (ticks w 1500)]
      (is (= 20.0 (units w)))
      (is (:out? (the w :pretend/oven)) "it is full, and cold"))
    (testing "in a frost it is not fed before the fires that keep people warm"
      (is (empty? (fuel/fires (meadow empty-one)))))))
