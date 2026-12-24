(ns sim.render.layers.buildings
  "Building bodies: a BUILT structure drawn through its :graphic across every
   footprint cell. Buildings are one case of the depth-sorted standing pass
   (sim.render.layers.standing), not a layer below pawns: layering was only ever
   correct while wall art was exactly one tile, and the first taller structure
   would have drawn over a colonist standing in front of it. Screen depth decides
   instead, uniformly, for every body.

   A DOOR (a :portal? building) retracts as it opens: it is drawn clipped to its
   closed fraction (1 - open-fraction), so the slab narrows over the door's
   open-ticks and the floor shows through behind it. The retract axis and the
   sprite facing follow the door's orientation (sim.door/orientation, read from
   the flanking walls): a horizontal-wall door is face-on and slides along X, a
   vertical-wall door is a strip sliding along Y. Walls join their neighbours
   (sim.render.walls).

   Watchpoint: a multi-cell building draws all of its footprint cells at ONE sort
   position (its anchor). Correct while structures are one tile tall; if tall
   multi-cell art ever ships, the fix is to emit one sort item per footprint cell."
  (:require
   [sim.defs           :as defs]
   [sim.door           :as door]
   [sim.entity         :as entity]
   [sim.render.graphic :as graphic]
   [sim.render.sprites :as sprites]
   [sim.render.walls   :as walls])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(defn- tile-anchor
  "Bottom-left world-pixel anchor [px py] for a tile at (tx, ty) using the
   (height-1-y) Y-flip all world layers share."
  [tx ty height tile-size]
  (let [ts (long tile-size)]
    [(* (long tx) ts)
     (* (- (long height) 1 (long ty)) ts)]))

(defn variant
  "The :seed that picks which variant of its art building `b` shows."
  [b]
  (let [[x y] (:pos b)] (graphic/cell-seed x y)))

(defn draw-one
  "Blit built building `b`: a door as its retracting closed slab, anything else
   as its art, once per cell or once in all (graphic/cells-to-draw). `world` is needed only for the
   door's orientation (it reads the flanking walls)."
  [world ^SpriteBatch batch b tile-size height now-ms]
  (let [ts (long tile-size)]
    (if (:portal? b)
      ;; door: each footprint cell draws the closed slab (1 - open-fraction),
      ;; retracting along the door's orientation axis with its facing; the
      ;; whole gate opens in unison (one :open). Fully open -> nothing.
      (let [[facing axis] (if (= :vertical (door/orientation world b))
                            [:east :y]      ; vertical: strip, slides on Y
                            [:south :x])     ; horizontal: face-on, slides on X
            keep          (- 1.0 (door/open-fraction b))]
        (doseq [[cx cy] (entity/footprint b)]
          (let [[px py] (tile-anchor cx cy height ts)]
            (sprites/draw-graphic-clipped! batch (:graphic b) px py ts
                                           keep axis facing))))
      (doseq [[cx cy] (graphic/cells-to-draw (defs/graphic (:graphic b)) (:pos b) (:size b [1 1]))]
        (sprites/draw-graphic! batch (:graphic b) (tile-anchor cx cy height ts) ts
                               {:now-ms now-ms
                                :opened? (:opened? b)
                                :seed   (variant b)
                                :links  (when (walls/joins? (:graphic b)) (walls/links world cx cy))})))))
