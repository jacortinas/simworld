(ns sim.ui.work-tab
  "Work-priorities tab (RimWorld's Work tab): a top-left toggle button opens a grid
   of pawns (rows) x work types (columns); each cell shows that pawn's priority for
   that work type (1 highest .. 4 lowest, '-' = off). Clicking a cell cycles it.

   The grid reads the live work types (sim.think/work-types) and per-pawn
   priorities (sim.think/pawn-priorities); a cell click routes through sim.command
   (the world bridge). Same pure-core (button-rect / panel-layout / hit-cell) vs
   untested-GL (draw / click!) split as the build menu."
  (:require
   [sim.world     :as world]
   [sim.command   :as command]
   [sim.entity    :as entity]
   [sim.think     :as think]
   [sim.ui-state  :as ui]
   [sim.screens   :as screens]
   [sim.ui.colonist-bar :as colonist-bar]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private bh 22)
(def ^:const ^:private name-w 96)
(def ^:const ^:private cell-w 64)    ; "Research" is the longest heading
(def ^:const ^:private gap 2)

;; The toggle button moved into the bottom main-tab bar (sim.ui.main-tabs,
;; Wave 4): this ns is now the PANE only. The grid hangs from the top-left.

(defn- col-x ^long [j] (+ layout/pad name-w gap (* (long j) (+ cell-w gap))))

(defn- row-y
  "Bottom-left y of grid row `r` (r=0 is the header row), stacked DOWNWARD from just
   under the colonist bar's first row, so the portraits stay in view."
  ^long [vh r]
  (- (long vh) layout/pad colonist-bar/chip-h layout/gap panel/ipad
     (* (inc (long r)) bh) (* (long r) gap)))

(defn panel-layout
  "Pure geometry for the open Work tab. `pawns` is a seq of {:id :name :priorities}.
   Returns {:headers [{:label :rect}] :names [{:pawn-id :label :rect}]
            :cells [{:pawn-id :wt-id :priority :rect}]}."
  [vh pawns]
  (let [wts (think/work-types)]
    {:headers (map-indexed (fn [j wt] {:label (:label wt) :rect [(col-x j) (row-y vh 0) cell-w bh]}) wts)
     :names   (map-indexed (fn [k p] {:pawn-id (:id p) :label (:name p)
                                      :rect [layout/pad (row-y vh (inc k)) name-w bh]}) pawns)
     :cells   (vec (for [k (range (count pawns)) j (range (count wts))
                         :let [p (nth pawns k) wt (nth wts j)]]
                     {:pawn-id  (:id p) :wt-id (:id wt)
                      :priority (get (:priorities p) (:id wt))
                      :rect     [(col-x j) (row-y vh (inc k)) cell-w bh]}))}))

(defn panel-rect
  "Pure: the panel background behind the open grid, a `panel/ipad`-expanded union
   of every header/name/cell rect. Derived rather than hardcoded, so the backing
   panel can never drift out of sync with the grid it sits behind. nil when there
   is nothing to draw (no pawns AND no work types)."
  [vh pawns]
  (let [{:keys [headers names cells]} (panel-layout vh pawns)
        rects (map :rect (concat headers names cells))]
    (when (seq rects)
      (let [xs  (map (fn [[x _ _ _]] (long x)) rects)
            ys  (map (fn [[_ y _ _]] (long y)) rects)
            rs  (map (fn [[x _ w _]] (+ (long x) (long w))) rects)
            ts  (map (fn [[_ y _ h]] (+ (long y) (long h))) rects)
            p   (long panel/ipad)
            x0  (- (long (apply min xs)) p)
            y0  (- (long (apply min ys)) p)]
        [x0 y0
         (+ (- (long (apply max rs)) x0) p)
         (+ (- (long (apply max ts)) y0) p)]))))

(defn hit-cell
  "Pure: the {:pawn-id :wt-id} priority cell under screen click (sx,sy), or nil.
   Screen coords are Y-down; each Y-up rect is flipped against `vh`."
  [vh pawns sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [pawn-id wt-id rect]}]
            (let [[x y w h] rect
                  top (- vh (+ (double y) (double h)))]
              (when (and (<= (double x) sx (+ (double x) (double w)))
                         (<= top sy (+ top (double h))))
                {:pawn-id pawn-id :wt-id wt-id})))
          (:cells (panel-layout vh pawns)))))

(defn- pawn-list
  "World pawns as {:id :name :priorities} (priorities merged over defaults), id-
   sorted so draw and click agree on row order."
  [world]
  (mapv (fn [p] {:id (:id p) :name (:name p) :priorities (think/pawn-priorities p)})
        (entity/colonists world)))

(defn draw
  "Draw the Work grid panel when open (the toggle lives in the main-tab bar)."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when (ui/work-tab-open?)
    (let [vh    (.getHeight Gdx/graphics)
          pawns (pawn-list world)
          {:keys [headers names cells]} (panel-layout vh pawns)]
      (when-let [pr (panel-rect vh pawns)]
        (panel/draw! batch pixel pr))
      (doseq [{:keys [label rect]} headers]
        (panel/button! batch font pixel rect label :strong))
      (doseq [{:keys [label rect]} names]
        (panel/button! batch font pixel rect label :idle))
      (doseq [{:keys [priority rect]} cells]
        (let [p   (long (or priority 0))
              lbl (if (pos? p) (str p) "-")]
          (panel/button! batch font pixel rect lbl (if (pos? p) :active :disabled)))))))

(defn click!
  "Offer screen click (sx,sy) to the open Work grid: a cell cycles that pawn's
   priority for that work type (via sim.command). Returns true if consumed.
   Reads the live world for the pawn rows (like sim.command)."
  [sx sy]
  (when (ui/work-tab-open?)
    (let [vh (.getHeight Gdx/graphics)]
      (when-let [{:keys [pawn-id wt-id]} (hit-cell vh (pawn-list @world/world) sx sy)]
        (command/cycle-work-priority! pawn-id wt-id)
        true))))
