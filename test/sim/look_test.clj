(ns sim.look-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.health   :as health]
   [sim.look     :as look]
   [sim.pawngen  :as pawngen]
   [sim.world    :as world]))

(def ^:private people
  (for [i (range 400)] {:name (str "P" i) :gender (if (even? i) :male :female) :age (+ 18 (rem i 60))}))

(deftest a-look-names-one-real-part-per-layer
  (doseq [p people :let [l (look/roll p)]]
    (is (= (set (keys look/layers)) (set (keys l))))
    (doseq [[k id] l :let [e (defs/look id)]]
      (is (contains? #{(look/layers k) :grey} (:layer e)) (str k " " id))
      (is (or (nil? (:gender e)) (= (:gender p) (:gender e))) (str id " on " p)))))

(deftest looks-are-stable-and-varied
  (is (= (map look/roll people) (map look/roll people)))
  (is (< 395 (count (distinct (map look/roll people)))) "400 people, practically no twins"))

(deftest clothes-stand-apart-from-skin-and-hats-from-hair
  (doseq [p people :let [rgb (comp :rgb defs/look (look/roll p))]
          [k other] {:coat-color :skin, :shirt-color :skin, :hat-color :hair-color}]
    (is (< 4000 (reduce + (map #(let [d (- %1 %2)] (* d d)) (rgb k) (rgb other)))) (str k " " p))))

(deftest age-greys-the-hair
  (let [grey? #(= :grey (:layer (defs/look (:hair-color (look/roll %)))))
        aged  (fn [a] (count (filter grey? (map #(assoc % :age a) people))))]
    (is (zero? (aged 30)))
    (is (< 100 (aged 60) 300))
    (is (= 400 (aged 80)))))

(deftest pawns-store-their-look-and-keep-it-in-death
  (let [[p _] (pawngen/pawn 42 [3 4])]
    (is (= (:look p) (look/roll p)))
    (is (= {:hair :hair/bob} (look/of {:look {:hair :hair/bob} :name "X"})) "a stored look wins")
    (is (= (look/roll {:name "Old Save"}) (look/of {:name "Old Save"})) "an old pawn still has one")
    (let [w      (entity/add-entity (world/initial-world {:width 8 :height 8 :seed 1}) p)
          corpse (->> (health/kill w (first (entity/pawns w))) entity/items (filter #(= :corpse (:def %))) first)]
      (is (= (:look p) (:look corpse))))))
