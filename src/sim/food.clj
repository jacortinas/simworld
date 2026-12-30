(ns sim.food
  "What can be eaten, how much of it makes a meal, and who is how hungry. PURE.

   Food is whatever has :nutrition in its def: that, and never a name, is asked here. How it gets
   into somebody is in sim.eating."
  (:require
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.health      :as health]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.rest        :as rest]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Food
;; ---------------------------------------------------------------------------

(defn nutrition
  "How much of a full stomach one unit of `food` fills, 0..1."
  ^double [food]
  (double (:nutrition (defs/thing (:def food)) 1.0)))

(defn food?
  "Can one eat `item`?"
  [item]
  (some? (:nutrition (defs/thing (:def item)))))

(defn edible?
  "Is `item` food on the ground that `pawn` can reach, and that nobody else is after?
   `claims` is `reservation/claims`."
  [world claims pawn item]
  (and (food? item)
       (:pos item)
       (reservation/reservable? claims (:id item) (:id pawn))
       (regions/goes-to? world (:pos pawn) (:pos item))))

;; ---------------------------------------------------------------------------
;; Hunger
;; ---------------------------------------------------------------------------

(defn level
  "How full `pawn` is, 0..1."
  ^double [pawn]
  (double (get-in pawn [:needs :food] 1.0)))

(defn hungry?
  "Is `pawn` hungry enough to go and eat, below the :seek-below of the need (needs.edn)?"
  [pawn]
  (< (level pawn) (double (:seek-below (defs/need :food) 0.0))))

(defn very-hungry?
  "Is `pawn` so hungry that they take what they would else leave, :raw? food for one (needs.edn)?"
  [pawn]
  (< (level pawn) (double (:raw-below (defs/need :food) 0.0))))

(def ^:const ^:private most-at-once 20)      ; units of food in one meal, however small

(defn helping
  "How many units of `food` make a meal for `eater`: what fills them up, at least one."
  [eater food]
  (-> (Math/round (/ (- 1.0 (level eater)) (nutrition food)))
      (max 1)
      (min (long most-at-once))))

(def ^:const wake-to-eat-below
  "A sleeper whose :food falls under this gets up to eat, if there is food they can have.
   The wounded in a bed wait to be fed, and get up only once it is gone."
  0.12)

(def ^:const too-tired-to-wake
  "Not even hunger wakes a sleeper with no more rest than this."
  0.14)

(defn gets-up-for-it?
  "Is `pawn`, lying down, hungry enough to get up, and is there food for them to get up for?
   Not in an emergency, as when they bleed to death: then they wait for the doctor."
  [world pawn rest-level]
  (and (not (health/emergency? pawn))
       (if (rest/bedridden? pawn)
         (<= (level pawn) 0.0)
         (< (level pawn) (double wake-to-eat-below)))
       (> (double rest-level) (double too-tired-to-wake))
       (let [claims (reservation/claims world)]
         (some #(edible? world claims pawn %) (entity/items world)))))
