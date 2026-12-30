(ns sim.cargo
  "What is in a cargo pod, a crate, or anything else that holds goods. Pure and seeded."
  (:require
   [sim.defs :as defs]
   [sim.rng  :as rng]))

(set! *warn-on-reflection* true)

(defn roll
  "One kind of goods from the content `spec`: [item-def [units-in-a-stack ...] seed'].
     :contents    item-def -> the worth of one unit in silver
     :budget      [least most] silver that is spent on it
     :stack       [fewest most] units in a stack, never more than its :stack-limit
     :max-stacks  how many stacks at most"
  [seed {:keys [contents budget stack max-stacks]}]
  (let [[[id worth] s0] (rng/pick seed (sort contents))
        [r s1]          (rng/next-double s0)
        [least most]    budget
        [few many]      stack
        worth           (double worth)
        limit           (long (:stack-limit (defs/thing id) 75))]
    (loop [silver (+ (double least) (* (double r) (- (double most) (double least))))
           sizes  []
           s      (long s1)]
      (if (or (< silver worth) (= (count sizes) (long max-stacks)))
        [id sizes s]
        (let [[k s'] (rng/next-int s (inc (- (long many) (long few))))
              n      (min (+ (long few) (long k)) limit (long (/ silver worth)))]
          (recur (- silver (* n worth)) (conj sizes n) (long s')))))))

(defn rolls
  "[[item-def units] ...] for something that holds more than one kind of goods, and seed'. `spec` is as for `roll`, and
   how often to draw from it, :rolls."
  [seed {:keys [rolls] :as spec}]
  (loop [goods [], seed seed, n (long rolls)]
    (if (zero? n)
      [goods seed]
      (let [[item sizes seed] (roll seed spec)]
        (recur (into goods (map #(vector item %)) sizes) seed (dec n))))))
