(ns sim.ui.main-tabs
  "The bottom main-tab bar: RimWorld's command frame. A row of top-level tab
   buttons sitting ON the full-width HUD bar; each tab OPENS a pane that
   already exists as its own widget (the Architect strip, the Work grid, the
   Research tab, the pause menu). Wave 4 of the UI campaign.

   Tabs are plugged in at the point :main-tab: {:id :label :icon :open? :on-click}, where
   :open? is a predicate (for the highlighted state) and :on-click the verb. The pane a tab
   opens is a :layer. Icons
   go through panel/icon-button!'s resolve-or-text-fallback, so the :icon ids
   named here may not have art yet (the architect-bar convention).

   Pure core (tab-rects / row-width) headless-tested; draw/click! are the GL
   edge. The row is LEFT-ANCHORED on the bar (no viewport dims needed), and
   sim.ui.hud starts its status text past row-width, the same handshake it
   used to have with the build menu's category row."
  (:require
   [sim.app       :as app]
   [sim.plug      :as plug]
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private tab-w 92)
(def ^:const ^:private tab-h 22)

(plug/add-all! :main-tab
  [{:id :architect :label "Architect" :icon :icon/tab-architect
    :open? ui/architect-open? :on-click ui/toggle-architect!}
   {:id :work :label "Work" :icon :icon/tab-work
    :open? ui/work-tab-open? :on-click ui/toggle-work-tab!}
   {:id :research :label "Research" :icon :icon/tab-research
    :open? ui/research-tab-open? :on-click ui/toggle-research-tab!}
   {:id :menu :label "Menu" :icon :icon/tab-menu :order 10000    ; the last, always
    :open? (constantly false) :on-click #(app/enter-pause-menu!)}])

(defn tab-rects
  "Pure: ordered [{:id :rect [x y w h]} ...] for the tab row, left-anchored on
   the HUD bar and vertically centered in it. UI-cam coords (Y-up); needs no
   viewport dims (the bar is bottom-left anchored)."
  []
  (let [y (quot (- (long layout/hud-bar-h) tab-h) 2)]
    (vec
     (map-indexed
      (fn [i {:keys [id]}]
        {:id id
         :rect [(+ (long layout/pad) (* (long i) (+ tab-w (long layout/gap)))) y tab-w tab-h]})
      (plug/entries :main-tab)))))

(defn row-width
  "Pure: pixel width from the screen's left edge through the last tab. The HUD
   status text starts past this."
  ^long []
  (+ (long layout/pad) (* (count (plug/entries :main-tab)) (+ tab-w (long layout/gap)))))

(defn draw
  "Draw the main-tab row on the HUD bar. A tab whose pane is open gets the
   open fill; icons resolve when their art exists, text until then."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel now-ms]
  (let [rects (tab-rects)]
    (doseq [{:keys [id rect]} rects]
      (let [{:keys [label icon open?]} (plug/entry :main-tab id)]
        (panel/icon-button! batch font pixel rect label icon
                            (if (open?) :open nil) now-ms)))
    (screens/hover-cursor! (mapv :rect rects))))

(defn click!
  "Offer screen click (sx,sy) to the tab row. A hit fires the tab's verb and
   consumes the click. Returns true if consumed."
  [sx sy]
  (let [vh    (.getHeight Gdx/graphics)
        rects (mapv (fn [{:keys [id rect]}] {:index id :rect rect}) (tab-rects))]
    (when-let [id (panel/hit-index rects vh sx sy)]
      ((:on-click (plug/entry :main-tab id)))
      true)))
