(ns sim.party-test
  "What every party can do, whatever it is here for: come in, know who is left of it, see to
   its hurt, and get off the map with those who cannot walk."
  (:require
   [clojure.test    :refer [deftest is testing use-fixtures]]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.job         :as job]
   [sim.party       :as party]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.roof        :as roof]
   [sim.simulation  :as simulation]
   [sim.think       :as think]
   [sim.tile        :as tile]
   [sim.world       :as world]))

(use-fixtures :each (fn [t] (defs/load!) (t)))

(defn- field [] (assoc (world/initial-world {:width 30 :height 30}) :storyteller {:def :nobody}))

(defn- rock
  "`w` with rock on `cells`."
  [w cells]
  (reduce (fn [w [x y]] (update w :grid tile/set-tile x y :stone)) w cells))

(defn- party-in
  "[world party] with three strangers of a mind to do nothing at all, come in at `at`."
  [w at]
  (let [[w ids] (party/come-in w 5 {:faction :kilners :n 3 :at at :also {:mind :nothing}})]
    [w {:faction :kilners :members ids}]))

(defn- people [w party] (vec (party/members w party)))

(defn- hurt
  "Pawn `id` with both legs broken, and a cut that bleeds."
  [w id]
  (entity/update-entity w id assoc :health [{:def :crush :part :left-leg :severity 24.0 :age 0 :tended? false}
                                            {:def :crush :part :right-leg :severity 24.0 :age 0 :tended? false}]))

(defn- run-until [w limit pred]
  (first (filter pred (take limit (iterate simulation/tick w)))))

(deftest they-come-in-side-by-side-in-the-clothes-of-their-people
  (let [[w party] (party-in (field) [0 12])
        ps        (people w party)]
    (is (= 3 (count ps) (count (set (map :pos ps)))))
    (is (every? #(<= (party/distance [0 12] (:pos %)) 2.0) ps))
    (is (every? #(= :kilners (entity/faction %)) ps))
    (is (every? #(= :nothing (:mind %)) ps))
    (is (= [(:dress (defs/entry :faction :kilners))]
           (distinct (map #(select-keys (:look %) (keys (:dress (defs/entry :faction :kilners)))) ps))))
    (is (< 1 (count (distinct (map :look ps)))) "but each with a face of their own")
    (is (empty? (entity/colonists w)))))

(deftest nobody-comes-in-through-a-cave-or-where-the-colony-cannot-be-got-to
  (let [w     (-> (entity/add-entity (field) (entity/make-pawn "Ana" [15 15]))
                  (rock (for [y (range 30)] [4 y]))                              ; the west is cut off
                  (update :roof-grid roof/set-roof 29 3 :thick))
        cells (set (party/ways-in w))]
    (is (contains? cells [29 4]))
    (is (not (contains? cells [29 3])) "a roof over it")
    (is (not-any? (fn [[x _]] (<= x 4)) cells))))

(deftest the-way-out-is-the-nearest-that-one-can-walk-to
  (let [w (field)]
    (is (= [0 14] (party/way-out w [3 14])))
    (is (not= 0 (first (party/way-out (rock w (for [y (range 30)] [1 y])) [3 14]))))
    (is (nil? (party/way-out (rock w (for [x (range 10 15) y (range 10 15) :when (or (#{10 14} x) (#{10 14} y))] [x y]))
                             [12 12])))))

(deftest they-walk-off-the-map-and-nobody-has-died
  (let [[w party] (party-in (field) [0 12])
        id        (first (:members party))
        w'        (run-until (job/assign w id (party/depart [0 4] nil)) 1000 #(nil? (entity/entity % id)))]
    (is (some? w'))
    (is (not (contains? (get-in w' [:kinds :pawn]) id)) "gone from every index")
    (is (empty? (entity/items w')) "no body")
    (is (not-any? #(= :health/died (:type %)) (:log w')))
    (is (= 2 (count (people w' party))))))

(deftest whoever-cannot-walk-is-bandaged-and-carried-off
  (let [[w party]    (party-in (field) [0 12])
        [a b c]      (:members party)
        w            (hurt w c)
        p            #(entity/entity %1 %2)
        [aid]        [(party/give-bandage w (p w a) (think/context w) party)]]
    (is (health/downed? (p w c)))
    (is (= [:tend c] [(:type aid) (:patient-id aid)]))
    (testing "but only by one of them"
      (let [w (job/assign w a aid)]
        (is (nil? (party/give-bandage w (p w b) (think/context w) party)))))
    (let [w    (run-until (job/assign w a aid) 3000 #(not (health/needs-tending? (p % c))))
          w    (entity/update-entity w a assoc :job nil)
          away (party/give-depart w (p w a) (think/context w) (assoc party :out [29 12]))
          _    (is (= [c [29 12]] [(:friend-id away) (:target away)]))
          _    (is (= [c] (reservation/reserved-targets away)))
          w    (job/assign w a away)
          _    (is (nil? (:friend-id (party/give-depart w (p w b) (think/context w) party)))
                   "the other one has their hands free")
          half (run-until w 3000 #(< 10 (first (:pos (p % a)))))]
      (is (= a (:carried-by (p half c))))
      (is (>= 1.5 (party/distance (:pos (p half a)) (:pos (p half c)))) "in their arms")
      (is (= [b] (map :id (people (run-until half 3000 #(nil? (p % a))) party))) "both gone at once"))))

(deftest a-friend-is-put-down-when-there-is-no-way-on
  (let [[w party] (party-in (field) [0 12])
        [a _ c]   (:members party)
        w         (run-until (job/assign (hurt w c) a (party/depart [29 12] c)) 1000 #(:carried-by (entity/entity % c)))
        w         (run-until w 1000 #(< 5 (first (:pos (entity/entity % a)))))
        w         (rock w (for [y (range 30)] [20 y]))
        w         (run-until w 3000 #(nil? (:job (entity/entity % a))))]
    (is (some? w))
    (is (nil? (:carried-by (entity/entity w c))))
    (is (nil? (:carrying (entity/entity w a))))
    (is (= (:pos (entity/entity w a)) (:pos (entity/entity w c))))))

(deftest whoever-is-hurt-sees-to-themselves-first
  (let [[w party] (party-in (field) [0 12])
        [a b]     (:members party)
        w         (-> (hurt w b)
                      (entity/update-entity a assoc :health [{:def :cut :part :torso :severity 6.0 :age 0 :tended? false}]))
        aid       (party/give-bandage w (entity/entity w a) (think/context w) party)]
    (is (= a (:patient-id aid)))
    (is (not (health/needs-tending? (entity/entity (run-until (job/assign w a aid) 2000 #(nil? (:job (entity/entity % a)))) a))))))

(deftest a-new-plan-wakes-them-up
  (let [[w party] (party-in (field) [0 12])
        [a b c]   (:members party)
        w         (-> (hurt w c)
                      (entity/update-entity a assoc :job (job/sleep nil))
                      (entity/update-entity b assoc :idle-until 99999)
                      (entity/update-entity c assoc :job (job/be-downed nil))
                      (party/call-off party))]
    (is (nil? (:job (entity/entity w a))))
    (is (nil? (:idle-until (entity/entity w b))))
    (is (= :downed (:type (:job (entity/entity w c)))) "but not whoever is down")
    (is (= [a b] (map :id (party/able w party))))
    (is (party/gathered? w party [0 12] 3))
    (is (not (party/gathered? w party [20 12] 3)))
    (is (regions/reachable? w [0 12] [20 12]))))
