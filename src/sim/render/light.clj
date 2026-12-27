(ns sim.render.light
  "Which of the lights on the map (sim.light) are to be drawn, PURE. How they are
   drawn is sim.render.lighting."
  (:require
   [sim.derived      :as derived]
   [sim.light        :as sim-light]
   [sim.render.ahead :as ahead]))

(set! *warn-on-reflection* true)

(defonce ^:private kept (atom nil))

(defn- all
  "Every light of `world`, in the order of their ids."
  [world]
  (derived/of-world kept world (fn [_ world] (vec (sort-by :id (sim-light/lights world))))))

(ahead/look-at! :lights all)

(defn lights
  "The lights that can be seen within `bounds` (the cull rect), ascending by id.

   Culling is per light, against the bounds grown by that light's OWN radius: a
   fire just off the left edge still spills onto the screen, and dropping it would
   pop a pool of light in and out as the camera pans."
  [world bounds]
  (into []
        (filter (let [[x0 y0 x1 y1] bounds
                     x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)]
                 (fn [{:keys [pos radius]}]
                   (let [r (long (Math/ceil (double radius))) x (long (nth pos 0)) y (long (nth pos 1))]
                     (and (<= (- x0 r) x) (<= x (+ x1 r)) (<= (- y0 r) y) (<= y (+ y1 r)))))))
        (all world)))
