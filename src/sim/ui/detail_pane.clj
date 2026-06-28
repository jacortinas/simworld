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
   [sim.ui.layout :as layout])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 260)
(def ^:const ^:private row-h 18)
(def ^:const ^:private tab-h 22)
(def ^:const ^:private ipad 6)       ; inner padding
(def ^:const ^:private bar-hud 30)   ; HUD status-bar height (mirrors sim.ui.hud)
(def ^:const ^:private gap 6)        ; gap above the HUD bar

(def ^:private pane-fill   (Color. 0.10 0.10 0.13 0.94))
(def ^:private border      (Color. 0.45 0.55 0.65 1.0))
(def ^:private tab-active  (Color. 0.20 0.34 0.46 1.0))
(def ^:private tab-idle    (Color. 0.16 0.16 0.20 1.0))
(def ^:private label-color (Color. 0.95 0.97 1.0 1.0))
(def ^:private header-col  (Color. 0.70 0.82 0.95 1.0))
(def ^:private text-col    (Color. 0.90 0.93 0.98 1.0))
(def ^:private note-col    (Color. 0.62 0.66 0.74 1.0))
(def ^:private bar-track   (Color. 0.20 0.20 0.24 1.0))
(def ^:private bar-ok      (Color. 0.30 0.62 0.38 1.0))
(def ^:private bar-warn    (Color. 0.72 0.62 0.26 1.0))
(def ^:private bar-bad     (Color. 0.70 0.30 0.28 1.0))

(defn selected-pawn
  "The selected entity if it is a pawn, else nil (the pane is pawn-only in MVP)."
  [world]
  (let [e (entity/entity world (ui/selected))]
    (when (= :pawn (:kind e)) e)))

(defn layout
  "Pure geometry for the pane given the active tab's `rows` and `active-id`. Returns
   {:pane [x y w h] :tabs [{:id :label :active? :rect}] :rows [{:row :rect}]} in
   UI-cam space (Y-up, origin bottom-left). The pane sits bottom-left just above the
   HUD bar and grows UPWARD with the row count; tabs sit along its top edge."
  [rows active-id]
  (let [n      (count rows)
        pane-h (+ tab-h (* row-h n) (* 2 ipad))
        x      (long layout/pad)
        y      (+ bar-hud gap)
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

;; --- GL row drawing (untested edge) ---------------------------------------

(defn- bar-color ^Color [frac]
  (cond (< (double frac) 0.25) bar-bad
        (< (double frac) 0.50) bar-warn
        :else                  bar-ok))

(defn- draw-text-row
  [^SpriteBatch batch ^BitmapFont font ^Color color [x y _w h] ^String s]
  (let [cap (.getCapHeight font)
        ty  (float (+ (double y) (/ (+ (double h) cap) 2.0)))]
    (.setColor font color)
    (.draw font batch s (float (+ (double x) 2.0)) ty)))

(defn- draw-bar-row
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel [x y w h] ^String label frac]
  (let [x (double x) y (double y) w (double w) h (double h)
        th (- h 4.0)]
    (.setColor batch bar-track)
    (.draw batch pixel (float x) (float (+ y 2.0)) (float w) (float th))
    (.setColor batch (bar-color frac))
    (.draw batch pixel (float x) (float (+ y 2.0)) (float (* w (double frac))) (float th))
    (.setColor batch Color/WHITE)
    (.setColor font label-color)
    (let [cap (.getCapHeight font)]
      (.draw font batch label (float (+ x 4.0)) (float (+ y (/ (+ h cap) 2.0)))))))

(defn- draw-row
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel {:keys [type s label frac]} rect]
  (case type
    :header (draw-text-row batch font header-col rect s)
    :text   (draw-text-row batch font text-col   rect s)
    :note   (draw-text-row batch font note-col   rect s)
    :bar    (draw-bar-row  batch font pixel rect label frac)))

(defn draw
  "Draw the detail pane when a pawn is selected; no-op otherwise."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when-let [pawn (selected-pawn world)]
    (let [active (ui/detail-tab)
          rows   (detail/rows world pawn active)
          lay    (layout rows active)
          [px py pw ph] (:pane lay)]
      (.setColor batch pane-fill)
      (.draw batch pixel (float px) (float py) (float pw) (float ph))
      (.setColor batch Color/WHITE)
      (doseq [{:keys [label active? rect]} (:tabs lay)]
        (screens/draw-button! batch font pixel border (if active? tab-active tab-idle)
                              label-color rect label))
      (doseq [{:keys [row rect]} (:rows lay)]
        (draw-row batch font pixel row rect))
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
