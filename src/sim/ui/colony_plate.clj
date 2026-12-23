(ns sim.ui.colony-plate
  "Top-center colony name plate: a small chip sitting immediately LEFT of the
   colonist bar's first chip, naming the settlement (world :colony-name, seeded
   by worldgen's name-pass). RimWorld's colony gizmo, minus the faction emblem;
   `draw-emblem!` is the reserved seam the way draw-face! is on a colonist chip:
   when emblem art exists it draws a sprite, and nothing else here changes.

   Pure-core / GL-edge split as everywhere: plate-rect is headless-tested
   geometry over colonist-bar/chip-rects (also pure), draw is the dumb edge.
   Draws no chrome variant of its own: one panel/draw! chip, matching the
   colonist bar's height so the top rail reads as one row."
  (:require
   [sim.ui.colonist-bar :as colonist-bar]
   [sim.ui.layout       :as layout]
   [sim.ui.panel        :as panel]
   [sim.world           :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const plate-h colonist-bar/chip-h)

(defn plate-rect
  "Pure: [x y w h] for a plate holding text of pixel width `tw`, on the top edge
   of a `vw` x `vh` viewport with `pawn-count` colonists in the bar. Sits left
   of the bar's first chip (empty colony: centered in the top band); nil when
   the top band has no room for it, in which case the plate is simply not drawn
   (the name is cosmetic, the corners are not)."
  [vw vh tw pawn-count]
  (let [w   (+ (long tw) (* 2 (long panel/ipad)))
        y   (- (long vh) (long layout/pad) (long plate-h))
        x   (if (pos? (long pawn-count))
              (let [{:keys [rect]} (first (colonist-bar/chip-rects
                                             vw vh (range (min (long pawn-count)
                                                               (colonist-bar/capacity vw vh)))))
                    [cx _ _ _] rect]
                (- (long cx) (long layout/gap) w))
              (layout/center-x vw w))]
    (when (>= (long x) (long (:left layout/reserved-top)))
      [x y w plate-h])))

(defn draw
  "Draw the colony plate for `world`. `font` is the small font. No-op when the
   top band cannot fit it (plate-rect -> nil)."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (let [nm    (str (:colony-name world "Colony"))
        vw    (.getWidth Gdx/graphics)
        vh    (.getHeight Gdx/graphics)
        n     (count (colonist-bar/colonists world))
        tw    (panel/text-width font nm)]
    (when-let [[x y w h] (plate-rect vw vh tw n)]
      (panel/draw! batch pixel [x y w h])
      (.setColor font panel/label)
      (let [cap (.getCapHeight font)]
        (.draw font batch nm
               (float (+ (double x) panel/ipad))
               (float (+ (double y) (/ (+ (double h) cap) 2.0))))))))
