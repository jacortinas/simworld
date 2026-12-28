(ns sim.formation-test
  "Several people sent off together: nobody gets the cell of another, and everybody can get to theirs."
  (:require
   [clojure.test   :refer [deftest is testing use-fixtures]]
   [sim.command    :as command]
   [sim.entity     :as entity]
   [sim.formation  :as formation]
   [sim.gloom      :as gloom]
   [sim.job        :as job]
   [sim.pathgrid   :as pathgrid]
   [sim.regions    :as regions]
   [sim.roof       :as roof]
   [sim.render.layers.line-up :as line-up]
   [sim.simulation :as simulation]
   [sim.systems]
   [sim.tile       :as tile]
   [sim.ui-state   :as ui]
   [sim.ui.colony  :as colony]
   [sim.world      :as world]))

(use-fixtures :each colony/with-atoms)

(def ^:private ids "Far above those that things get from the counter." (mapv #(+ 5000000 %) (range 40)))
(def ^:private n-of "The number in this file of whoever has an id." (zipmap ids (range)))
(defn- by-n [places] (update-keys places n-of))

(defn- field
  "Bare ground with people on these cells, numbered from 1."
  [& cells]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 40 :seed 3}) :storyteller {:def :nobody})
          (map-indexed (fn [i c] (assoc (entity/make-pawn (str "P" i) c) :id (ids (inc i)))) cells)))

(defn- walls [w cells] (reduce #(entity/add-entity %1 (entity/make-built :wall %2)) w cells))

(defn- house
  "The walls round the free cells from [x y], `side` in each direction."
  [[x y] side]
  (for [cy (range (dec y) (+ y side 1)) cx (range (dec x) (+ x side 1))
        :when (or (< cx x) (< cy y) (= cx (+ x side)) (= cy (+ y side)))]
    [cx cy]))

(defn- fire [w & cells] (reduce #(assoc-in %1 [:fires %2] 1.0) w cells))
(defn- people [w] (vec (entity/colonists w)))

(defn- sound? [w sent places & [asked]]
  (and (or (empty? places) (apply distinct? (vals places)))
       (every? (fn [[id cell]]
                 (and (or (and (= cell asked) (gloom/hidden? w cell))
                          (and (pathgrid/standable? w cell) (not (gloom/hidden? w cell))))
                      (regions/goes-to? w (:pos (entity/entity w id)) cell)))
               places)
       (every? (set (map :id sent)) (keys places))))

(deftest they-gather-in-rings
  (let [w (apply field (for [i (range 9)] [(+ 2 i) 2]))]
    (is (= (set (for [x (range 19 22) y (range 19 22)] [x y])) (set (vals (formation/gather w (people w) [20 20]))))))
  (testing "one of them goes to the very cell"
    (let [w (field [2 2])]
      (is (= {1 [20 20]} (by-n (formation/gather w (people w) [20 20])))))))

(deftest the-nearest-pair-comes-first
  (let [w (field [10 10] [20 10] [30 10])]
    (is (= {1 [10 20] 2 [20 20] 3 [30 20]} (by-n (formation/spread w (people w) [[30 20] [10 20] [20 20]]))))
    (is (= (formation/spread w (people w) [[30 20] [10 20] [20 20]])
           (formation/spread w (rseq (people w)) [[30 20] [10 20] [20 20]])) "in whatever order they come")))

(deftest ways-do-not-cross
  (testing "a row that moves aside stays the row it was"
    (let [w (field [5 5] [6 5] [7 5])]
      (is (= {1 [10 20] 2 [14 20] 3 [18 20]} (by-n (formation/spread w (people w) (formation/line [10.5 20.5] [18.5 20.5] 3))))))))

(deftest where-nobody-can-stop-the-next-cell-is-taken
  (let [w     (-> (field [2 2]) (walls [[20 20]]) (entity/add-entity (entity/make-built :campfire [10 10])))
        there (fn [w cell] (get (formation/gather w [(entity/entity w (ids 1))] cell) (ids 1)))
        near? (fn [a b] (<= (apply max (map #(Math/abs (long (- %1 %2))) a b)) 1))]
    (doseq [cell [[20 20] [10 10]]]
      (is (not= cell (there w cell)))
      (is (near? cell (there w cell))))
    (is (not= [30 30] (there (fire w [30 30]) [30 30])) "nor into a fire")
    (testing "somebody drafted stands there, or is on the way there"
      (let [w (entity/add-entity w (assoc (entity/make-pawn "Guard" [30 30]) :id (ids 9) :drafted {:since 0}))]
        (is (not= [30 30] (there w [30 30])))
        (is (= [30 30] (there (job/assign w (ids 9) (job/go-to [35 35]) job/forced-by-player) [30 30])))
        (is (not= [35 35] (there (job/assign w (ids 9) (job/go-to [35 35]) job/forced-by-player) [35 35])))
        (is (= [30 30] (get (formation/gather w [(entity/entity w (ids 9))] [30 30]) (ids 9))) "but may stay there themselves")))))

(deftest near-is-not-reachable
  (testing "nobody is sent to the other side of a wall"
    (let [w (walls (apply field (for [i (range 6)] [(+ 21 (mod i 2)) (+ 21 (quot i 2))])) (house [20 20] 4))]
      (is (sound? w (people w) (formation/gather w (people w) [20 20])))
      (is (every? (fn [[x y]] (and (<= 20 x 23) (<= 20 y 23))) (vals (formation/gather w (people w) [20 20]))))))
  (testing "in too small a room some get no place"
    (let [w (walls (apply field [20 20] [21 20] [20 21] [21 21] (repeat 3 [20 20])) (house [20 20] 2))]
      (is (= 7 (count (people w))))
      (is (= 4 (count (formation/gather w (people w) [20 20]))))))
  (testing "from two sides of a wall: each only where they can get to"
    (let [w (walls (field [2 2] [20 20]) (house [20 20] 2))]
      (is (sound? w (people w) (formation/spread w (people w) [[20 21] [21 21]])))))
  (testing "nowhere near anything they can get to"
    (let [w (walls (field [2 2]) (for [y (range 20 40) x (range 20 40)] [x y]))]
      (is (= {} (formation/gather w (people w) [35 35]))))))

(deftest the-dark-keeps-its-shape
  ;; rock from column 20 on, and a tunnel in it along row 10
  (let [w (field [2 8] [2 10] [2 12])
        w (reduce (fn [w [x y]] (-> (cond-> w (not= y 10) (update :grid tile/set-tile x y :stone))
                                    (update :roof-grid roof/set-roof x y :thick)))
                  w (for [x (range 20 40) y (range 40)] [x y]))]
    (is (gloom/hidden? w [30 10]))
    (is (not (gloom/hidden? w [21 10])))
    (testing "of those who are sent in, one goes in and the others stop where one can still see"
      (let [places (vals (formation/gather w (people w) [26 10]))]
        (is (= 3 (count places)))
        (is (= [[26 10]] (filter #(gloom/hidden? w %) places)))))
    (testing "a line shows nothing of it"
      (is (not-any? #(gloom/hidden? w %) (vals (formation/spread w (people w) (formation/line [18.5 10.5] [34.5 10.5] 3))))))))

(deftest any-crowd-any-map
  (let [r (java.util.Random. 7) n #(.nextInt r (int %))]
    (dotimes [_ 60]
      (let [w      (-> (apply field (repeatedly (inc (n 25)) #(vector (n 40) (n 40))))
                       (update-in [:grid :tiles] (fn [ts] (mapv #(if (zero? (n 5)) ([:deep-water :stone] (n 2)) %) ts)))
                       (as-> w (apply fire w (repeatedly 10 #(vector (n 40) (n 40))))))
            sent   (people w)
            point  #(vector (* 40 (.nextDouble r)) (* 40 (.nextDouble r)))]
        (when-let [free (some #(when (pathgrid/standable? w (:pos %)) (:pos %)) sent)]
          (is (some #{free} (vals (formation/gather w sent free))) "where one stands already, one can be sent"))
        (let [cell [(n 40) (n 40)]] (is (sound? w sent (formation/gather w sent cell) cell)))
        (is (sound? w sent (formation/spread w sent (formation/line (point) (point) (count sent)))))))))

(deftest a-long-order-is-worked-out-once
  (reset! world/world (field [5 5] [6 5]))
  (let [tries (atom 0) on? (atom true) begun (promise)
        clock (future (while @on? (world/in-turn! #(do (Thread/sleep 1) (update % :clock inc))) (deliver begun true)))]
    @begun
    (try
      (dotimes [_ 5]
        (reset! tries 0)
        (world/in-turn! #(do (swap! tries inc) (Thread/sleep 20) %))
        (is (= 1 @tries) "though the clock ticks on beside it"))
      (finally (reset! on? false) @clock))))

(deftest only-ours-can-be-told
  (let [w  (-> (field [5 5]) (entity/add-entity (entity/make-built :campfire [9 9]))
               (entity/add-entity (assoc (entity/make-pawn "Guest" [12 12]) :faction :kilners)))
        us (map :id (entity/colonists w))]
    (is (= (set us) (set (keys (command/lined-up w (keys (:entities w)) [15.5 15.5] [20.5 15.5])))))))

(deftest a-line-is-even
  (is (= [[2 3] [6 3] [10 3]] (formation/line [2.5 3.5] [10.5 3.5] 3)))
  (is (= [[10 3]] (formation/line [2.5 3.5] [10.5 3.5] 1)) "one alone goes where the button is let go"))

;; --- as orders ------------------------------------------------------------------

(defn- targets [] (into {} (keep (fn [p] (some->> (:target (:job p)) (vector (n-of (:id p)))))) (entity/colonists @world/world)))

(deftest what-is-shown-is-what-is-done
  (reset! world/world (field [5 5] [6 5] [7 5] [8 5]))
  (ui/start-over! 0 0)
  (ui/choose! (map ids [3 1 2]))
  (ui/set-line! {:from [10.5 20.5] :to [18.5 20.5]})
  (let [shown (into {} (map (fn [[p cell]] [(n-of (:id p)) cell])) (line-up/planned @world/world))]
    (is (= {1 [10 20] 2 [14 20] 3 [18 20]} shown))
    (ui/set-line! nil)
    (is (nil? (line-up/planned @world/world)))
    (command/line-up! [10.5 20.5] [18.5 20.5])
    (is (= shown (targets)))
    (testing "and there they arrive"
      (let [w (nth (iterate simulation/tick (reduce #(entity/update-entity %1 %2 assoc :drafted {:since 0}) @world/world (map ids [1 2 3]))) 600)]
        (is (= shown (into {} (keep (fn [p] (when (:drafted p) [(n-of (:id p)) (:pos p)]))) (entity/colonists w))))))))

(deftest one-opens-it-and-the-others-stand-by
  (reset! world/world (-> (field [12 10] [20 10] [14 10])
                          (entity/add-entity (assoc (entity/make-built :old-crate [10 10]) :holds [{:material :wood :count 5}]))))
  (ui/start-over! 0 0)
  (ui/choose! (map ids [2 1 3]))
  (command/right-click! 10 10)
  (let [jobs (into {} (map (juxt (comp n-of :id) :job)) (entity/colonists @world/world))]
    (is (= {1 :open 2 :go-to 3 :go-to} (update-vals jobs :type)))
    (is (apply distinct? (map #(or (:target %) (:stand %)) (vals jobs))))))

(deftest who-cannot-is-left-out-and-a-word-says-why
  (reset! world/world (entity/update-entity (field [5 5] [6 5]) (ids 2) assoc :mental-state {:id :sad-wander :age 0}))
  (ui/start-over! 0 0)
  (ui/choose! (map ids [1 2]))
  (command/right-click! 20 20)
  (is (= {1 [20 20]} (targets)))
  (is (nil? (ui/word)))
  (ui/choose! [(ids 2)])
  (command/right-click! 21 20)
  (is (= {:says "In no state to take orders." :at [21.5 20.5]} (select-keys (ui/word) [:says :at])))
  (ui/choose! [(ids 1)])
  (command/right-click! 99 99)
  (is (= "Nobody can get there." (:says (ui/word)))))
