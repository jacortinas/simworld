(ns sim.render.layers.torch
  "The torch in the hand of whoever has one lit (sim.torches), on the side they face. The light
   it gives is no business of this file: it comes from the point :light."
  (:require
   [sim.defs           :as defs]
   [sim.entity         :as entity]
   [sim.plug           :as plug]
   [sim.render.cull    :as cull]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.render.sprites :as sprites]
   [sim.torches        :as torches]))

(set! *warn-on-reflection* true)

(def ^:private hand
  "How far the hand is from the middle of the cell and from its lower edge, in cells, by where
   somebody faces: always their right one."
  {:south [-0.27 0.22] :north [0.27 0.26] :east [0.20 0.22] :west [-0.20 0.22]})

(defn- draw [{:keys [batch world tile-size bounds now-ms]}]
  (let [ts     (double tile-size)
        height (:height (:grid world))
        g      (defs/graphic :torch-in-hand)
        [w _]  (:draw-size g)]
    (doseq [p (entity/pawns world)
            :when (and (torches/holds-torch? p) (cull/in-bounds? bounds (:pos p)))
            :let  [[px py] (interp/draw-pos p tile-size height)
                   [dx dy] (hand (graphic/facing-for (:move p)))]]
      (sprites/draw-graphic! batch :torch-in-hand
                             [(+ (double px) (* ts (- (+ 0.5 (double dx)) (/ (double w) 2.0))))
                              (+ (double py) (* ts (double dy)))]
                             tile-size {:now-ms (+ (long now-ms) (* 137 (long (:id p))))}))))

(plug/add! :layer {:id :torches :at :air :order 5 :draw draw})
