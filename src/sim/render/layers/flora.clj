(ns sim.render.layers.flora
  "Flora bodies: one tree/plant drawn through its :graphic at its tile anchor.

   Flora is no longer a LAYER of its own. It is one case of the depth-sorted
   standing pass (sim.render.layers.standing), which is what lets a taller-than-
   one-tile plant occlude a pawn behind it and be occluded by one in front. What
   remains here is the per-entity blit, kept in its own namespace so the standing
   pass reads as a dispatch table rather than a pile of inlined draw code."
  (:require
   [sim.defs           :as defs]
   [sim.flora          :as flora]
   [sim.render.graphic :as graphic]
   [sim.render.interp  :as interp]
   [sim.render.sprites :as sprites]
   [sim.render.zsort   :as zsort])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch TextureRegion)
   (java.util HashMap)))

(set! *warn-on-reflection* true)

(defonce ^:private ^HashMap kept (HashMap.))      ; id -> [tree art texture corners]
(def ^:const ^:private most-kept 20000)

(defn- worked-out
  "[tree art texture corners] of `t`. Oversized art (a 1x2 sunflower) grows upward from the anchor,
   handled entirely by the graphic def's :draw-size in sim.render.graphic/draw-rect. Its cell picks
   the individual, its mirroring and a little size, see zsort/size."
  [t art tile-size height]
  (let [[x y]  (:pos t)
        seed   (graphic/cell-seed x y)
        gr     (defs/graphic (:graphic t))
        ^TextureRegion region (when gr (sprites/graphic-region gr {:seed seed :stage (flora/stage t)}))
        [x y w h :as rect] (when region (graphic/draw-rect gr (interp/draw-pos t tile-size height) tile-size (zsort/size t)))
        out    (float-array 20)]
    (when region
      (sprites/write-quad! out 0 region
                           (if (odd? (quot seed 1024)) [(+ (double x) (double w)) y (- (double w)) h] rect)
                           Color/WHITE_FLOAT_BITS))
    (object-array [t art (some-> region .getTexture) out])))

(defn draw-one
  "Blit flora entity `t` at its anchor. A plant stands still, and is another object only now and
   then, so the corners of its picture are kept for as long as it is the same."
  [^SpriteBatch batch t tile-size height]
  (let [art (sprites/made)
        ^objects was (.get kept (:id t))
        ^objects now (if (and was (identical? t (aget was 0)) (identical? art (aget was 1)))
                       was
                       (let [now (worked-out t art tile-size height)]
                         (when (< (long most-kept) (.size kept)) (.clear kept))
                         (.put kept (:id t) now)
                         now))]
    (when-let [texture (aget now 2)]
      (.draw batch ^Texture texture ^floats (aget now 3) (int 0) (int 20)))))
