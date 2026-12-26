(ns sim.render.light
  "Which lights are on the map, as a PURE query over built entities and the
   :light thing-def key.

   Light here is RENDER ONLY: a campfire paints a warm pool on the ground and
   nothing in the sim knows about it. A light as a SIM value (a per-cell 'Lit
   88%' that work speed or mood reads) is a separate, later thing; keeping the
   two apart is what lets the glow ship as one additive quad per fire instead of
   a lighting grid nobody has a use for yet.

   The def key is kind-agnostic on purpose: today only built buildings are
   scanned, but a lantern ITEM or a glowing pawn would need only a wider query
   here, not a new content shape.

   Pure, headless-tested; sim.render.layers.glow is the dumb blitter over it."
  (:require
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.render.cull :as cull]
   [sim.render.zsort :as zsort]))

(set! *warn-on-reflection* true)

(defn light-of
  "The :light content for entity `e`, or nil. A BLUEPRINT never glows: an unbuilt
   fire is a plan, not a fire. Nor does a casket once it has been opened."
  [e]
  (when (and (entity/built? e) (not (:opened? e)))
    (:light (defs/thing (:def e)))))

(defn lights
  "Emitters visible for `bounds` (the cull rect), as
   [{:pos [x y] :radius :color :intensity} ...] ascending by id.

   Culling is per-light, against the bounds grown by that light's OWN radius: a
   fire just off the left edge still spills onto the screen, and dropping it would
   pop a pool of light in and out as the camera pans."
  [world bounds]
  (vec
   (for [b     (entity/buildings world)
         :let  [l (light-of b)]
         :when (and l (:pos b)
                    (cull/in-bounds? (zsort/expand-bounds bounds (long (:radius l)))
                                     (:pos b)))]
     {:id        (:id b)
      :pos       (:pos b)
      :radius    (double (:radius l))
      :color     (:color l)
      :intensity (double (:intensity l 1.0))})))
