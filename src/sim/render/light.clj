(ns sim.render.light
  "Which of the lights on the map (sim.light) are to be drawn, PURE. How they are
   drawn is sim.render.lighting."
  (:require
   [sim.light       :as sim-light]
   [sim.render.cull :as cull]
   [sim.render.zsort :as zsort]))

(set! *warn-on-reflection* true)

(defn lights
  "The lights that can be seen within `bounds` (the cull rect), ascending by id.

   Culling is per light, against the bounds grown by that light's OWN radius: a
   fire just off the left edge still spills onto the screen, and dropping it would
   pop a pool of light in and out as the camera pans."
  [world bounds]
  (->> (sim-light/lights world)
       (filter (fn [{:keys [pos radius]}]
                 (cull/in-bounds? (zsort/expand-bounds bounds (long (Math/ceil (double radius)))) pos)))
       (sort-by :id)
       vec))
