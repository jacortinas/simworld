(ns sim.render.layers.torch
  "The torch in the hand of whoever has one lit (sim.torches), on the side they face. The light
   it gives is no business of this file: it comes from the point :light."
  (:require
   [sim.defs           :as defs]
   [sim.derived        :as derived]
   [sim.plug           :as plug]
   [sim.render.cull    :as cull]
   [sim.render.ahead   :as ahead]
   [sim.render.crowd   :as crowd]
   [sim.render.sprites :as sprites]
   [sim.torches        :as torches])
  (:import
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(def ^:private hand
  "How far the hand is from the middle of the cell and from its lower edge, in cells, by where
   somebody faces: always their right one."
  {:south [-0.27 0.22] :north [0.27 0.26] :east [0.20 0.22] :west [-0.20 0.22]})

(defonce ^:private kept (atom nil))

(defn- bearers
  "Whoever has a torch in their hand, each as sim.render.crowd has them."
  [world]
  (derived/of-world kept world
                    (fn [_ world] (filterv (fn [^Person p] (torches/holds-torch? (.-e p))) (crowd/all (crowd/of world))))))

(ahead/look-at! :torches bearers)

(defn- draw [{:keys [batch world tile-size bounds now-ms]}]
  (let [ts     (double tile-size)
        height (:height (:grid world))
        g      (defs/graphic :torch-in-hand)
        [w _]  (:draw-size g)]
    (doseq [^Person p (bearers world)
            :when (cull/in-bounds? bounds (:pos (.-e p)))
            :let  [[px py] (crowd/corner p tile-size height)
                   [dx dy] (hand (.-facing p))]]
      (sprites/draw-graphic! batch :torch-in-hand
                             [(+ (double px) (* ts (- (+ 0.5 (double dx)) (/ (double w) 2.0))))
                              (+ (double py) (* ts (double dy)))]
                             tile-size {:now-ms (+ (long now-ms) (* 137 (.-id p)))}))))

(plug/add! :layer {:id :torches :at :air :order 5 :draw draw})
