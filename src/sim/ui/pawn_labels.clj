(ns sim.ui.pawn-labels
  "World-anchored colonist name labels: each living colonist's name floating
   under their sprite, RimWorld-style.

   Drawn in the UI pass, NOT the world pass, on purpose: a BitmapFont
   rasterized for screen pixels turns to mush under the world camera's zoom.
   Instead the label's world anchor (the drawn sprite's bottom-center, via
   interp/draw-pos so a gliding pawn's label glides too) is PROJECTED to
   screen coords by the pure world->screen, and the text draws crisp and
   constant-size under the UI cam at every zoom, exactly like the reference.
   Consequence: the labels layer runs first in the UI block, so every panel
   draws over it.

   Labels vanish past max-label-zoom: zoomed that far out the colony is dots,
   and a screenful of names would be pure noise. A hard cutoff, not a fade:
   fading would need a color for every label and frame, and earns that only if the
   pop ever reads badly in play.

   Pure core (world->screen, label-anchor, visible-at-zoom?) headless-tested;
   draw is the dumb GL edge."
  (:require
   [sim.entity        :as entity]
   [sim.gloom         :as gloom]
   [sim.health        :as health]
   [sim.render.crowd  :as crowd]
   [sim.render.interp :as interp]
   [sim.ui-state      :as ui]
   [sim.text          :as text]
   [sim.ui.panel      :as panel]
   [sim.ui.size       :as size])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

(def ^:const max-label-zoom
  "Camera zoom (OrthographicCamera semantics: bigger = further out) beyond
   which labels are not drawn."
  3.0)

(defn visible-at-zoom?
  "Should labels draw at camera `zoom`?"
  [zoom]
  (<= (double zoom) (double max-label-zoom)))

(defn world->screen
  "Pure: project world-pixel (wx,wy) through camera {:x :y :zoom} onto a
   `vw` x `vh` viewport. Returns UI-cam [sx sy] (origin bottom-left, Y-up,
   the space the UI batch draws in). The inverse of what the world camera
   does each frame, kept in plain math so it is testable without GL."
  [{:keys [x y zoom]} vw vh wx wy]
  (let [z (double zoom)]
    [(+ (/ (- (double wx) (double x)) z) (/ (double vw) 2.0))
     (+ (/ (- (double wy) (double y)) z) (/ (double vh) 2.0))]))

(defn label-anchor
  "Pure: the world-pixel point a pawn's label hangs from: the DRAWN sprite's
   bottom-center. interp/draw-pos, not :pos, so the label follows the glide."
  [pawn tile-size grid-height]
  (let [[px py] (interp/draw-pos pawn tile-size grid-height)]
    [(+ (double px) (/ (double tile-size) 2.0)) (double py)]))

(defn draw
  "Draw a name label under every living, on-map colonist. No-op when zoomed out past max-label-zoom. Somebody being carried has none: it
   would sit right on top of their carrier's."
  [^SpriteBatch batch world tile-size]
  (let [cam (ui/camera)]
    (when (visible-at-zoom? (:zoom cam))
      (let [[vw vh] (size/window)
            gh     (:height (:grid world))
            hides? (gloom/hides? world)
            people (crowd/all (crowd/of world))
            right  (+ (double vw) 60.0) top (+ (double vh) 20.0)]
        (dotimes [i (alength people)]
          (let [^Person one (aget people i)
                p       (.-e one)
                [px py] (crowd/corner one tile-size gh)
                [sx sy] (world->screen cam vw vh (+ (double px) (/ (double tile-size) 2.0)) py)]
            ;; cull with a margin so a label straddling the edge still draws
            (when (and (< -60.0 (double sx) right) (< -20.0 (double sy) top)
                       (not (:carried-by p)) (not (health/dead? p)) (not (hides? p)))
              (let [[sx sy] (size/over-map [sx sy])
                    nm (str (:name p "colonist"))
                    tw (text/width nm 14 false)]
                (panel/text-over-map! batch nm (- (double sx) (/ (double tw) 2.0)) (- (double sy) 3.0) 14 false
                                      (panel/color (if (entity/ours? p) :ink :stranger)))))))))))
