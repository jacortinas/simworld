(ns sim.ui.build-menu
  "Bottom-left build menu (RimWorld's Architect): a row of category buttons, and
   an open category shows a column of buildables above it. Selecting a buildable
   just ARMS its tool by setting ui-state/:mode, the same thing the old per-key
   build modes did, so the menu is a SELECTOR over the sim.tools registry, not a
   new placement mechanism. The armed item is DERIVED (the one whose :mode equals
   the live mode), so the only menu state is which category is open (ui-state).

   Same pure-core / untested-draw split as sim.ui.time-controls: the *-rects and
   hit fns are pure geometry/hit-test (headless-tested); draw/click! read live Gdx
   dims + ui-state and dispatch to sim.ui-state."
  (:require
   [sim.defs      :as defs]
   [sim.farming   :as farming]
   [sim.research  :as research]
   [sim.ui-state  :as ui]
   [sim.world     :as world]
   [sim.screens   :as screens]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

;; Build-menu content: ordered categories, each an ordered list of items. An item
;; ARMS a ui-state :mode (an existing sim.tools/by-mode key), so adding a buildable
;; is one entry here, no new dispatch. A building's :id is its thing-def, which is how
;; a locked one is recognized; anything else that waits for research has a :locked-by of
;; its own, world -> node or nil. Orders/Deconstruct uses the :deconstruct mode.
;;
;; :icon names a sim.defs :graphic id under the :icon/* namespace. Icons load
;; through the EXISTING graphics pipeline (a graphics.edn entry with an :image,
;; picked up by sprites/graphic-image-paths -> load-images!), so shipping art is
;; a data edit with no code change. Until an id resolves, the button falls back
;; to its text label, which is why this list can name icons that do not exist yet.
(def categories
  [{:id :structure :label "Structure"
    :items [{:id :wall :label "Stone Wall" :mode :build :icon :icon/wall}
            {:id :wood-wall :label "Wood Wall" :mode :build-wood-wall :icon :icon/wood-wall}
            {:id :door :label "Door" :mode :build-door :icon :icon/door}
            {:id :campfire :label "Campfire" :mode :build-campfire :icon :icon/campfire}]}
   {:id :furniture :label "Furniture"
    :items [{:id :research-bench :label "Research Bench" :mode :build-research-bench :icon :icon/research-bench}
            {:id :bed :label "Bed" :mode :build-bed :icon :icon/bed}]}
   {:id :zone :label "Zone"
    :items [{:id :stockpile :label "Stockpile" :mode :zone-stockpile :icon :icon/stockpile}
            {:id :growing-zone :label "Growing" :mode :zone-growing :icon :icon/grow-zone
             :locked-by farming/locked-by}
            {:id :roof-area :label "Roof Area" :mode :roof-area :icon :icon/roof-area}
            {:id :no-roof-area :label "No Roof" :mode :no-roof-area :icon :icon/no-roof}]}
   {:id :orders :label "Orders"
    :items [{:id :chop :label "Chop" :mode :chop :icon :icon/chop}
            {:id :harvest :label "Harvest" :mode :harvest :icon :icon/harvest}
            {:id :mine :label "Mine" :mode :mine :icon :icon/mine}
            {:id :open :label "Open" :mode :open :icon :icon/open}
            {:id :deconstruct :label "Deconstruct" :mode :deconstruct :icon :icon/deconstruct}]}])

(def ^:const ^:private cw 92)    ; button width
(def ^:const ^:private bh 22)    ; button height
(def ^:const ^:private gap 4)    ; gap between category buttons
(def ^:const ^:private igap 2)   ; gap between stacked item buttons

(def ^:const ^:private row-y
  "The category row's y: just ABOVE the HUD bar, because the bar strip itself
   now belongs to the main-tab row (sim.ui.main-tabs) and the strip only shows
   while the Architect tab is open (RimWorld's architect flyout)."
  (+ layout/hud-bar-h layout/gap))

(defn category-row-width
  "Total pixel width of the bottom-left category row (from the screen's left edge
   through the last button). Pure."
  []
  (+ layout/pad (* (count categories) (+ cw gap))))

(defn pane-corner
  "Pure: the bottom-left corner [x y] of the pane that shows the selection: over the menu
   while that is closed, to the right of it and above its row while it is `open?`."
  [open?]
  (if open?
    [(category-row-width) (+ (long row-y) (long bh) (long gap))]
    [layout/pad (+ (long layout/pad) (layout/column-offset :bottom-left :detail))]))

(defn- category-index
  "Index of category `cat-id` in `categories`, or nil."
  [cat-id]
  (first (keep-indexed (fn [i c] (when (= cat-id (:id c)) i)) categories)))

(defn category-row-rects
  "Pure: the bottom-left row of category buttons, left to right, sitting just
   above the HUD bar. UI-cam coords (Y-up); bottom-left anchored, so it needs
   no viewport dims."
  []
  (map-indexed (fn [i c]
                 {:kind :category :id (:id c) :label (:label c) :tooltip (:label c)
                  :rect [(+ layout/pad (* i (+ cw gap))) row-y cw bh]})
               categories))

(defn item-column-rects
  "Pure: buildable buttons for the OPEN category `cat-id`, stacked UPWARD above
   that category's button. [] when nothing is open."
  [cat-id]
  (if-let [i (category-index cat-id)]
    (let [x (+ layout/pad (* i (+ cw gap)))]
      (map-indexed (fn [j item]
                     {:kind :item :id (:id item) :label (:label item) :mode (:mode item)
                      :icon (:icon item) :tooltip (:label item) :locked-by (:locked-by item)
                      :rect [x (+ row-y bh gap (* j (+ bh igap))) cw bh]})
                   (:items (nth categories i))))
    []))

(defn all-rects
  "Row + open-category column: the full clickable surface for open category `cat-id`."
  [cat-id]
  (concat (category-row-rects) (item-column-rects cat-id)))

(defn hit
  "Pure hit-test: the rect-spec under screen click (sx,sy) for open category
   `cat-id`, or nil. Screen coords are libGDX touch coords (Y-down from the top),
   so each Y-up rect is flipped against `vh` before testing."
  [cat-id vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [rect] :as spec}]
            (let [[x y w h] rect
                  x (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                spec)))
          (all-rects cat-id))))

(defn- locking-node
  "The research node that menu item `spec` waits for, or nil."
  [world {:keys [id locked-by]}]
  (if locked-by (locked-by world) (research/locked-by world id)))

(defn with-locks
  "Pure: `specs` with :locked on every item the colony does not know how to use yet, and a
   tooltip that says what to research."
  [world specs]
  (map (fn [{:keys [kind label] :as spec}]
         (if-let [node (and (= :item kind) (locking-node world spec))]
           (assoc spec
                  :locked  node
                  :tooltip (str label ": research " (:label (defs/research node)) " first"))
           spec))
       specs))

(defn button-state
  "Highlight rule as a sim.ui.panel button state: the OPEN category reads
   :open (expanded), a locked item reads :disabled, the ARMED item (its :mode ==
   the live mode) reads :active (live), everything else is neutral. Pure, so the highlight logic is
   testable without GL."
  [spec open mode]
  (cond
    (and (= :category (:kind spec)) (= (:id spec) open))   :open
    (:locked spec)                                         :disabled
    (and (= :item (:kind spec)) (= (:mode spec) mode))     :active
    :else                                                  :idle))

(defn draw
  "Draw the bottom-left build menu: the category row, plus the open category's
   buildable column above it. Highlights the open category and the armed item,
   draws each buildable's ICON when its graphic resolves (text label otherwise),
   and shows a tooltip for whatever the cursor is over.

   `now-ms` is the world's time (icons go through the same animated
   graphic path as world sprites); `small-font` renders the tooltip."
  [^SpriteBatch batch ^BitmapFont font ^BitmapFont small-font ^Texture pixel world now-ms]
  (when (ui/architect-open?)
    (let [open  (ui/build-menu-open)
          mode  (ui/mode)
          rects (with-locks world (all-rects open))]
      (doseq [{:keys [rect label icon] :as spec} rects]
        (panel/icon-button! batch font pixel rect label icon
                            (button-state spec open mode) now-ms))
      ;; Tooltip for the hovered button. Hover position comes straight from
      ;; Gdx.input (like screens/hover-cursor!), so there is no input plumbing and
      ;; no ui-state key for something this transient.
      (let [vw (.getWidth Gdx/graphics)
            vh (.getHeight Gdx/graphics)
            mx (.getX Gdx/input)
            my (- vh (.getY Gdx/input))]
        (when-let [{:keys [tooltip]} (panel/tooltip-at rects mx my)]
          (panel/tooltip! batch (or small-font font) pixel tooltip mx my vw vh)))
      (screens/hover-cursor! (mapv :rect (remove :locked rects))))))

(defn click!
  "Offer screen click (sx,sy) to the menu. Returns true if it landed on a button
   (consuming it). A category toggles open/closed; an item ARMS its tool (sets
   :mode) and leaves the category open, so you can place several or switch items. A
   locked item does nothing."
  [sx sy]
  (when (ui/architect-open?)
    (let [vh (.getHeight Gdx/graphics)]
      (if-let [spec (hit (ui/build-menu-open) vh sx sy)]
        (do (case (:kind spec)
              :category (ui/toggle-build-menu-category! (:id spec))
              :item     (when-not (locking-node @world/world spec)
                          (ui/set-mode! (:mode spec))))
            true)
        false))))
