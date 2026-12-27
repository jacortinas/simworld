(ns sim.elements
  "Warmth, wet, flame, and whatever comes to be one: what things do to each other goes through
   these, and never from thing to thing. Three rules (from Breath of the Wild):
     1. elements change things
     2. elements change each other
     3. things never change things: they give off an element
   So a torch, a bolt of lightning, a spell and a leaking pipe need to know nothing of walls,
   grass and people, nor those of them, and nobody writes down what fire does to wood once for
   each kind of fire.

   There are two ways for a thing to give off an element:
     - LASTING, as a campfire gives warmth: an entry at the point :heat or :wet, or only that
       key in the def of a building.
     - AT ONCE: `pour`, or its op in sim.tick-delta. {:warmth -500 :wet 300 :flame 0.6} takes
       500 degrees off, wets, and sets alight; less than 0 of :flame beats a fire down. What is
       there reacts to it in the same tick.

   How a thing takes them is content: :reacts, in its own def or in that of what it is made of.
     :catches    how easily it burns, 1 = wood. What has none does not burn
     :lights-at  the degrees around it from which it lights by itself, if not the usual
   Whatever says nothing does not react. A new way to react is a new key, and one place that
   reads it."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.plug   :as plug]
   [sim.tile   :as tile]))

(set! *warn-on-reflection* true)

(defn reacts
  "How entity `e` takes the elements, a map. What its own def says goes before its material."
  [e]
  (or (:reacts (defs/thing (:def e)))
      (:reacts (defs/material (:material e)))))

(defn given-by-buildings
  "What the finished buildings give of the element that stands under `k` in their defs, for the
   point of that name. One that has gone out gives nothing."
  [world k]
  (for [{:keys [pos def out?] :as b} (entity/buildings world)
        :let  [given (when-not out? (k (defs/thing def)))]
        :when (and given pos (entity/built? b))]
    (assoc given :at pos)))

(defn pour
  "The world after so much of each element, `amounts` {element amount}, has come down on every one
   of `cells`, as far as they are on the map."
  [world cells amounts]
  (let [{:keys [width height]} (:grid world)
        cells  (filterv (fn [[x y]] (tile/in-bounds? width height x y)) cells)
        landed (reduce (fn [w {:keys [id pour]}]
                         (if-let [amount (get amounts id)] (pour w cells amount) w))
                       world
                       (plug/entries :element))]
    (reduce (fn [w {:keys [react]}] (react w cells amounts))
            landed
            (plug/entries :reaction))))

(defn round
  "The cells of the map whose middle is within `radius` cells of the middle of [x y]."
  [world [x y] radius]
  (let [{:keys [width height]} (:grid world)
        r (long (Math/floor (double radius)))]
    (for [dy (range (- r) (inc r)), dx (range (- r) (inc r))
          :let  [cx (+ (long x) (long dx)) cy (+ (long y) (long dy))]
          :when (and (<= (+ (* dx dx) (* dy dy)) (* (double radius) (double radius)))
                     (tile/in-bounds? width height cx cy))]
      [cx cy])))
