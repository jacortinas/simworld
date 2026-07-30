(ns sim.ui.resource-readout
  "Top-left resource readout: one FRAMELESS line per item type the colony
   holds, under collapsible category headers (RimWorld's top-left readout).

   The dumb GL interpreter over sim.readout, the alert-stack split: content and
   the row model are pure and headless-tested there; this file only places,
   draws and hit-tests. It owns the :resources slot of the top-left column
   (under the Work button, see sim.ui.layout/columns).

   Deliberately NO panel chrome: the readout floats over the world as shadowed
   text (panel/shadow-text!), the reference look. An item row is a 16px item
   sprite plus the tally; a category header folds/unfolds on click (view state
   in sim.ui-state, like the open build-menu category). A row's icon comes from
   the def's :graphic through panel/icon-region, whose nil fallback prepends
   the label instead, so a graphic-less item still reads."
  (:require
   [sim.readout   :as readout]
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel]
   [sim.world     :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private row-w 130)
(def ^:const ^:private row-h 18)
(def ^:const ^:private icon-px 16)

(defn row-rects
  "Pure: [{:index i :rect [x y w h]} ...] for `n` readout rows, stacking
   DOWNWARD from the :resources slot of the top-left column of a `vw` x `vh`
   viewport. UI-cam coords (Y-up); index 0 is the topmost row."
  [vw vh n]
  (let [[x y0] (layout/slot :top-left :resources vw vh row-w row-h)
        step   (+ (long row-h) 2)]
    (mapv (fn [i] {:index i
                   :rect  [x (- (double y0) (* (long i) step)) row-w row-h]})
          (range n))))

(defn hit-index
  "Pure hit-test: the index of the row under screen click (sx,sy), or nil.
   Screen coords are libGDX touch coords (Y-DOWN), so each Y-up rect is
   flipped against `vh` first."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [index rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                index)))
          rects)))

(defn- model
  "The frame's draw rows: tallies grouped/flattened against the current
   collapsed set."
  [world]
  (readout/rows-model (readout/counts world) (ui/readout-collapsed)))

(defn- draw-row!
  [^SpriteBatch batch ^BitmapFont font {:keys [type label graphic count]} [x y _w h] now-ms]
  (let [cap (.getCapHeight font)
        ty  (+ (double y) (/ (+ (double h) cap) 2.0))]
    (if (= type :category)
      (panel/shadow-text! batch font panel/header label (double x) ty)
      (if-let [region (panel/icon-region graphic now-ms)]
        (do (.setColor batch Color/WHITE)
            (.draw batch region
                   (float x) (float (+ (double y) 1.0))
                   (float icon-px) (float icon-px))
            (panel/shadow-text! batch font panel/text (str count)
                                (+ (double x) icon-px 4.0) ty))
        (panel/shadow-text! batch font panel/text (str label " " count)
                            (double x) ty)))))

(defn draw
  "Draw the resource readout for `world`. No-op for a colony that owns nothing
   (readout/counts -> [], nothing is drawn at all). `font` is the small font."
  [^SpriteBatch batch ^BitmapFont font world now-ms]
  (let [rows (model world)]
    (when (seq rows)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (row-rects vw vh (count rows))]
        (doseq [{:keys [index rect]} rects]
          (draw-row! batch font (nth rows index) rect now-ms))
        ;; pointer affordance only where a click does something: the headers
        (screens/hover-cursor!
         (into [] (comp (filter #(= :category (:type (nth rows (:index %)))))
                        (map :rect))
               rects))))))

(defn click!
  "Offer screen click (sx,sy) to the readout. A category-header hit folds or
   unfolds that category; a hit on any row consumes the click (so a click on
   the readout can never fall through and become a world command). Returns
   true if consumed."
  [sx sy]
  (let [rows (model @world/world)]
    (when (seq rows)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (row-rects vw vh (count rows))]
        (when-let [i (hit-index rects vh sx sy)]
          (let [{:keys [type category]} (nth rows i)]
            (when (= :category type)
              (ui/toggle-readout-category! category))
            true))))))
