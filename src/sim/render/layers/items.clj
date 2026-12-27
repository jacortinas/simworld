(ns sim.render.layers.items
  "One item, drawn through its :graphic at its tile anchor. Goods that lie flat are drawn by
   whole blocks (sim.render.layers.goods); one by one come those that stand among the bodies
   (:standing? true in their def: a barrel, a sculpture), and what lies in a bush."
  (:require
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
    (people/draw-dead! batch item tile-size height)
    (sprites/draw-graphic! batch (:graphic item)
                           (interp/draw-pos item tile-size height) tile-size
                           {:count (:count item 1)})))
