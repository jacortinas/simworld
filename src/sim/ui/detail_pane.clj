(ns sim.ui.detail-pane
  "Selection detail pane (RimWorld's inspect pane): when a PAWN is selected, a
   bottom-left panel shows tabs (Bio / Needs / Health / Gear / Social) and the
   active tab's body. The content is pure (sim.detail rows); this file is the dumb
   GL view + click handling, the Work-tab pattern (pure geometry + untested draw/
   click!). Unlike the hover inspect panel it CONSUMES clicks (tab switches) and
   reads the SELECTION, not the hover.

   Geometry is position-independent: the pane is anchored bottom-left at constants
   and grows upward with the row count, so `layout` is a pure function of (rows,
   active tab) -- no viewport needed (only the click Y-flip needs vh)."
  (:require
   [sim.world     :as world]
   [sim.entity    :as entity]
   [sim.ui-state  :as ui]
   [sim.detail    :as detail]
   [sim.screens   :as screens]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 260)
(def ^:const ^:private row-h 18)
(def ^:const ^:private tab-h 22)
(def ^:const ^:private ipad panel/ipad)   ; inner padding, from the panel theme

(defn selected-pawn
  "The selected entity if it is a pawn, else nil (the pane is pawn-only in MVP)."
  [world]
  (let [e (entity/entity world (ui/selected))]
    (when (= :pawn (:kind e)) e)))

(defn layout
  "Pure geometry for the pane given the active tab's `rows` and `active-id`. Returns
   {:pane [x y w h] :tabs [{:id :label :active? :rect}] :rows [{:row :rect}]} in
   UI-cam space (Y-up, origin bottom-left). The pane sits in the bottom-left
   column's :detail slot (above the build menu's category row) and grows UPWARD
   with the row count; tabs sit along its top edge. Position-independent of the
   viewport, so no vw/vh is needed (only the click Y-flip needs vh)."
  [rows active-id]
  (let [n      (count rows)
        pane-h (+ tab-h (* row-h n) (* 2 ipad))
        x      (long layout/pad)
        y      (+ (long layout/pad) (layout/column-offset :bottom-left :detail))
        top    (+ y pane-h)
        ntabs  (count detail/tabs)
        tab-w  (long (quot (long pane-w) ntabs))]
    {:pane [x y pane-w pane-h]
     :tabs (map-indexed
            (fn [i t]
              {:id (:id t) :label (:label t) :active? (= (:id t) active-id)
               :rect [(+ x (* i tab-w)) (- top tab-h) tab-w tab-h]})
            detail/tabs)
     :rows (map-indexed
            (fn [i r]
              {:row r :rect [(+ x ipad)
                             (- top tab-h (* (inc i) row-h))
                             (- pane-w (* 2 ipad)) row-h]})
            rows)}))

(defn- rect-hit?
  "Is screen click (sx,sy) (Y-down) inside UI-cam rect [x y w h] (Y-up)? Flips the
   rect against `vh`, the same trick as sim.ui.work-tab/hit-cell."
  [vh [x y w h] sx sy]
  (let [vh (double vh) top (- vh (+ (double y) (double h)))]
    (and (<= (double x) (double sx) (+ (double x) (double w)))
         (<= top (double sy) (+ top (double h))))))

(defn hit-tab
  "Pure: the tab id under screen click (sx,sy) for the given rows/active tab, or nil."
  [vh rows active-id sx sy]
  (some (fn [{:keys [id rect]}] (when (rect-hit? vh rect sx sy) id))
        (:tabs (layout rows active-id))))

;; --- GL drawing (untested edge) -------------------------------------------

(defn draw
  "Draw the detail pane when a pawn is selected; no-op otherwise. Rows go
   through sim.ui.panel's shared interpreter, the same one the hover panel and
   the environment cluster use."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when-let [pawn (selected-pawn world)]
    (let [active (ui/detail-tab)
          rows   (detail/rows world pawn active)
          lay    (layout rows active)]
      (panel/draw! batch pixel (:pane lay))
      (doseq [{:keys [label active? rect]} (:tabs lay)]
        (panel/button! batch font pixel rect label (if active? :strong :idle)))
      (doseq [{:keys [row rect]} (:rows lay)]
        (panel/draw-row! batch font pixel row rect))
      (screens/hover-cursor! (mapv :rect (:tabs lay))))))

(defn click!
  "Offer screen click (sx,sy) to the pane. A tab hit switches the active tab; any
   other click WITHIN the pane is swallowed (so it can't become a world command
   behind the panel). Returns true if consumed, nil/false to fall through. No-op
   (falls through) when no pawn is selected."
  [sx sy]
  (let [world @world/world]
    (when-let [pawn (selected-pawn world)]
      (let [vh     (.getHeight Gdx/graphics)
            active (ui/detail-tab)
            rows   (detail/rows world pawn active)]
        (if-let [id (hit-tab vh rows active sx sy)]
          (do (ui/set-detail-tab! id) true)
          (when (rect-hit? vh (:pane (layout rows active)) sx sy) true))))))
