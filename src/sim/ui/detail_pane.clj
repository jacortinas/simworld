(ns sim.ui.detail-pane
  "Selection detail pane (RimWorld's inspect pane): when a PAWN is selected, a
   bottom-left panel shows tabs (Bio / Needs / Health / Gear / Social) and the
   active tab's body. The content is pure (sim.detail rows); this file is the dumb
   GL view + click handling, the Work-tab pattern (pure geometry + untested draw/
   click!). Unlike the hover inspect panel it CONSUMES clicks (tab switches) and
   reads the SELECTION, not the hover.

   The pane is one size and in one place whatever it shows, so the tabs stay under the
   cursor while you click through them. `layout` is pure; no viewport needed (only the
   click Y-flip needs vh)."
  (:require
   [sim.world     :as world]
   [sim.entity    :as entity]
   [sim.ui-state  :as ui]
   [sim.detail    :as detail]
   [sim.screens   :as screens]
   [sim.ui.build-menu :as build-menu]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private pane-w 260)
(def ^:const ^:private row-h 18)
(def ^:const ^:private tab-h 22)
(def ^:const max-rows
  "Rows the pane has room for, on every tab: as many as the longest Bio (four lines of
   identity, three traits, ten skills and two headings)."
  19)
(def ^:const ^:private ipad panel/ipad)   ; inner padding, from the panel theme

(defn selected-pawn
  "The selected entity if it is a pawn, else nil (the pane is pawn-only in MVP)."
  [world]
  (let [e (entity/entity world (ui/selected))]
    (when (= :pawn (:kind e)) e)))

(defn fit
  "Pure: `rows` cut to `max-rows`, the last line then saying how many are not shown.
   Injuries and thoughts have no limit of their own."
  [rows]
  (let [n (count rows) kept (dec max-rows)]
    (if (<= n max-rows)
      rows
      (concat (take kept rows) [{:type :note :s (str "+" (- n kept) " more")}]))))

(defn layout
  "Pure geometry for the pane given the `tabs` of whoever is selected (sim.detail/tabs), the
   active one's `rows` and its `active-id`. Returns
   {:pane [x y w h] :tabs [{:id :label :active? :rect}] :rows [{:row :rect}]} in
   UI-cam space (Y-up, origin bottom-left). The pane sits at the bottom left, beside the
   build menu while that is open (`menu?`); tabs sit along its top edge and rows fill it
   from there down. Only :rows depends on `rows`."
  ([tabs rows active-id] (layout tabs rows active-id false))
  ([tabs rows active-id menu?]
   (let [pane-h (+ tab-h (* row-h max-rows) (* 2 ipad))
         [x y]  (build-menu/pane-corner menu?)
         x      (long x)
         y      (long y)
         top    (+ y pane-h)
         ntabs  (count tabs)
         tab-w  (long (quot (long pane-w) ntabs))]
     {:pane [x y pane-w pane-h]
      :tabs (map-indexed
             (fn [i t]
               {:id (:id t) :label (:label t) :active? (= (:id t) active-id)
                :rect [(+ x (* i tab-w)) (- top tab-h) tab-w tab-h]})
             tabs)
      :rows (map-indexed
             (fn [i r]
               {:row r :rect [(+ x ipad)
                              (- top tab-h (* (inc i) row-h))
                              (- pane-w (* 2 ipad)) row-h]})
             (fit rows))})))

(defn- rect-hit?
  "Is screen click (sx,sy) (Y-down) inside UI-cam rect [x y w h] (Y-up)? Flips the
   rect against `vh`, the same trick as sim.ui.work-tab/hit-cell."
  [vh [x y w h] sx sy]
  (let [vh (double vh) top (- vh (+ (double y) (double h)))]
    (and (<= (double x) (double sx) (+ (double x) (double w)))
         (<= top (double sy) (+ top (double h))))))

(defn hit-tab
  "Pure: which of `tabs` is under screen click (sx,sy), its id or nil. They are in the same
   place whichever is open, so it need not be told that."
  ([tabs vh sx sy] (hit-tab tabs vh sx sy false))
  ([tabs vh sx sy menu?]
   (some (fn [{:keys [id rect]}] (when (rect-hit? vh rect sx sy) id))
         (:tabs (layout tabs [] nil menu?)))))

;; --- GL drawing (untested edge) -------------------------------------------

(defn draw
  "Draw the detail pane when a pawn is selected; no-op otherwise. Rows go
   through sim.ui.panel's shared interpreter, the same one the hover panel and
   the environment cluster use."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when-let [pawn (selected-pawn world)]
    (let [active (:id (detail/tab world pawn (ui/detail-tab)))
          rows   (detail/rows world pawn active)
          lay    (layout (detail/tabs world pawn) rows active (ui/architect-open?))]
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
  (when-let [pawn (selected-pawn @world/world)]
    (let [vh    (.getHeight Gdx/graphics)
          tabs  (detail/tabs @world/world pawn)
          menu? (ui/architect-open?)]
      (if-let [id (hit-tab tabs vh sx sy menu?)]
        (do (ui/set-detail-tab! id) true)
        (when (rect-hit? vh (:pane (layout tabs [] nil menu?)) sx sy) true)))))
