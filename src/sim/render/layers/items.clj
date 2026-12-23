(ns sim.render.layers.items
  "Items layer: ground items drawn through their :graphic at their tile anchor.
   Carried items (:pos nil) are filtered out.

   Items stay a FLAT layer below the depth-sorted bodies: an item lies on the
   floor and has no silhouette to occlude with, so sorting it against pawns would
   only let a colonist's feet vanish behind a berry. A thing-def that really is an
   object (a barrel, a sculpture) opts into the sort with :standing? true, and the
   standing pass then draws it through draw-one here."
  (:require
   [sim.entity :as entity]
   [sim.render.cull :as cull]
   [sim.render.interp :as interp]
   [sim.render.people :as people]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn draw-one
  "Blit one item at its interpolated anchor, showing one, a few or a pile by its
   stack size. A corpse is the colonist who died, lying down. Also the standing
   pass's fallback draw for any entity kind without a dedicated body draw."
  [^SpriteBatch batch item tile-size height]
  (if (= :corpse (:def item))
    (people/draw-lying! batch item tile-size height)
    (sprites/draw-graphic! batch (:graphic item)
                           (interp/draw-pos item tile-size height) tile-size
                           {:count (:count item 1)})))

(defn draw
  "Every ground item inside the visible tile rect `bounds` (sim.render.cull) that
   is NOT in the depth sort. A :standing? item is skipped
   here and drawn by the standing pass, so it can never be blitted twice."
  [world ^SpriteBatch batch tile-size bounds]
  (let [height (long (:height (:grid world)))
        ts     (long tile-size)]
    (doseq [item (entity/items world)]
      (when (and (:pos item)
                 (cull/in-bounds? bounds (:pos item))
                 (not (:standing? item)))
        (draw-one batch item ts height)))))
