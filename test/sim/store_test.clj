(ns sim.store-test
  "The columnar seam must be a faithful view of the AoS :entities map: a column
   read equals gathering the field by hand, and a bulk column write equals N
   per-entity writes. These are the oracles that let the backing change later
   without changing behavior."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.store  :as store]
   [sim.world  :as world]
   [sim.entity :as entity]))

(defn- world-with-pawns
  "A fresh world with three pawns. Ids are consecutive in creation order, and
   entity/pawns returns them ascending, so creation order == sorted order
   regardless of the process-global counter's absolute value."
  []
  (-> (world/initial-world {})
      (entity/add-entity (entity/make-pawn "a" [0 0]))
      (entity/add-entity (entity/make-pawn "b" [1 1]))
      (entity/add-entity (entity/make-pawn "c" [2 2]))))

(deftest column-gathers-field-over-kind
  (let [w   (world-with-pawns)
        col (store/column w :pawn :needs)
        ids (map :id (entity/pawns w))]
    (is (= (set ids) (set (keys col)))
        "one column cell per pawn")
    (doseq [p (entity/pawns w)]
      (is (= (:needs p) (get col (:id p)))
          "column value equals the entity's field value"))))

(deftest reduce-column-iterates-ascending-by-id
  (let [w    (world-with-pawns)
        seen (store/reduce-column w :pawn :needs (fn [acc id _] (conj acc id)) [])]
    (is (= (sort seen) seen)
        "ids visited in ascending order (the parallel-reconcile precondition)")
    (is (= (map :id (entity/pawns w)) seen)
        "visits exactly the pawn ids, in :kinds order")))

(deftest reduce-column-skips-entities-without-the-field
  (testing "an entity missing the field is not a column cell"
    (let [w      (world-with-pawns)
          target (:id (first (entity/pawns w)))
          w2     (entity/update-entity w target dissoc :needs)
          ids    (store/reduce-column w2 :pawn :needs (fn [acc id _] (conj acc id)) [])]
      (is (not (contains? (set ids) target)))
      (is (= 2 (count ids)) "the other two pawns remain column cells"))))

(deftest assoc-column-equals-n-update-entity
  (let [w       (world-with-pawns)
        ids     (map :id (entity/pawns w))
        newvs   (zipmap ids (repeat {:food 0.5 :rest 0.5 :recreation 0.5}))
        via-col (store/assoc-column w :needs newvs)
        via-upd (reduce (fn [acc [id v]] (entity/update-entity acc id assoc :needs v))
                        w newvs)]
    (is (= (:entities via-col) (:entities via-upd))
        "bulk column write equals N per-entity assoc writes")))

(deftest assoc-column-skips-absent-ids
  (let [w  (world-with-pawns)
        w2 (store/assoc-column w :needs {99999 {:food 0.1}})]
    (is (= (:entities w) (:entities w2))
        "writing an id absent from :entities is a no-op")))
