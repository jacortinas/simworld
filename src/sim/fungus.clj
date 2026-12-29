(ns sim.fungus
  "The field in the dark: a crop that wants a fungal floor (sim.groundwork) and no light. It is sown,
   grows and is harvested by the rules of all crops (sim.farming, sim.flora), which ask the content
   what it needs. What is here is its glow.

   Crops with a :glow shine once they are ripe. There may be hundreds of them, and a screen has room for
   128 lights, so those in a square of 4 by 4 cells shine as one. Which they are is looked up every two
   seconds and kept in (:field-glow world), for the lights are asked for many times a tick."
  (:require
   [sim.defs     :as defs]
   [sim.entity   :as entity]
   [sim.flora    :as flora]
   [sim.plug     :as plug]
   [sim.schedule :as schedule]))

(set! *warn-on-reflection* true)

(defs/add-content! "defs/fungus.edn")

(def ^:const ^:private together "Cells on a side of the squares whose crops shine as one light." 4)
(def ^:const ^:private every-so-many 60)   ; ticks
(def ^:const ^:private first-id "Far from the ids of all other lights that are no entity's." -1000000000)

(defn- one-light
  "The light of `plants`, all that shine in the square [bx by]. It stands on the one nearest to the
   middle, and reaches a little further the more there are, by steps."
  [[by bx] plants]
  (let [side  (long together)
        off   (fn [[x y]] (+ (abs (- (rem (long x) side) 1.5)) (abs (- (rem (long y) side) 1.5))))
        glow  (:glow (defs/thing (:def (first plants))))
        share (/ (Math/ceil (/ (count plants) 4.0)) side)]
    (assoc glow
           :id     (- (long first-id) (long bx) (* 4096 (long by)))
           :pos    (first (sort-by (juxt off identity) (map :pos plants)))
           :radius (* (double (:radius glow)) (+ 0.6 (* 0.4 share))))))

(defn gathered
  "The lights of all ripe crops in `world` that glow, by squares."
  [world]
  (->> (entity/trees world)
       (filter #(and (:glow (defs/thing (:def %))) (flora/ripe? %)))
       (group-by (fn [{[x y] :pos}] [(quot (long y) (long together)) (quot (long x) (long together))]))
       (sort-by key)
       (mapv (fn [[square plants]] (one-light square plants)))))

(defn- glow-system
  "Normal-band system: look which crops shine by now."
  [world _due]
  (if-not (schedule/due? (:clock world 0) every-so-many 0)
    world
    (let [now (gathered world)]
      (if (= now (:field-glow world)) world (assoc world :field-glow now)))))

(plug/add! :state       {:id :field-glow :fresh (constantly [])})
(plug/add! :tick/normal {:id :field-glow :order 166 :run glow-system})
(plug/add! :light       {:id :field-glow :lights :field-glow})
