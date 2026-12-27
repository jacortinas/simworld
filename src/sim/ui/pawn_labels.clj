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
   an alpha ramp needs a per-label Color allocation per frame (or batch alpha
   plumbing through shadow-text!) and earns it only if the pop ever reads
   badly in play.

   Pure core (world->screen, label-anchor, visible-at-zoom?) headless-tested;
   draw is the dumb GL edge."
  (:require
   [sim.entity        :as entity]
   [sim.gloom         :as gloom]
   [sim.health        :as health]
   [sim.letters       :as letters]
   [sim.render.interp :as interp]
   [sim.ui-state      :as ui]
   [sim.ui.size  :as size]
   [sim.ui.old-panel      :as panel])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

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
  "Draw a name label under every living, on-map colonist. `font` is the small
   font. No-op when zoomed out past max-label-zoom. Somebody being carried has none: it
   would sit right on top of their carrier's."
  [^SpriteBatch batch ^BitmapFont font world tile-size]
  (let [cam (ui/camera)]
    (when (visible-at-zoom? (:zoom cam))
      (let [[vw vh] (size/window)
            gh (:height (:grid world))]
        (doseq [p (concat (entity/pawns world) (letters/waiting world))
                :when (and (:pos p) (not (:carried-by p)) (not (health/dead? p))
                           (not (gloom/out-of-sight? world p)))]
          (let [[wx wy] (label-anchor p tile-size gh)
                [sx sy] (world->screen cam vw vh wx wy)]
            ;; cull with a margin so a label straddling the edge still draws
            (when (and (< -60.0 (double sx) (+ (double vw) 60.0))
                       (< -20.0 (double sy) (+ (double vh) 20.0)))
              (let [[sx sy] (size/over-map [sx sy])
                    nm (str (:name p "colonist"))
                    tw (panel/text-width font nm)]
                (panel/shadow-text! batch font (if (entity/ours? p) panel/label panel/stranger) nm
                                    (- (double sx) (/ (double tw) 2.0))
                                    (- (double sy) 3.0))))))))))
