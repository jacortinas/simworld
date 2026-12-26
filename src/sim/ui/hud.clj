(ns sim.ui.hud
  "Bottom HUD bar: a one-line status readout fixed to the bottom of the viewport.

   Drawn under the UI camera (screen pixels, Y-up, origin bottom-left), so
   'bottom of the viewport' is just small Y, resize-stable without needing the
   live height. Hit-testing in click! runs against libGDX touchDown coords
   (Y-DOWN from the top), so it reads the live framebuffer height to flip the
   bottom-anchored bar.

   Time controls (pause + speed) live in their own top-right cluster now
   (sim.ui.time-controls), per the sim.ui.layout information hierarchy. The
   bottom bar is pure status: it still EATS clicks (so a tap on the status text
   never leaks through as a world command) but has no button of its own."
  (:require
   [sim.clock         :as clock]
   [sim.entity        :as entity]
   [sim.ui-state      :as ui]
   [sim.ui.build-menu :as build-menu]
   [sim.ui.main-tabs  :as main-tabs]
   [sim.ui.layout     :as layout]
   [sim.ui.panel      :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

;; The bar height is the shared sim.ui.layout constant: the bottom-right widget
;; column stacks above this bar, so both sides must agree on one number.
(def ^:const ^:private bar-h layout/hud-bar-h)

(defn make-pixel-texture
  "A 1x1 white texture, tint + stretch it through the SpriteBatch to draw solid
   rects, no second renderer. MUST be created on the GL thread (gdx create); the
   caller owns and disposes it."
  ^Texture []
  (let [pm (Pixmap. 1 1 Pixmap$Format/RGBA8888)]
    (.setColor pm Color/WHITE)
    (.fill pm)
    (let [t (Texture. pm)] (.dispose pm) t)))

(defn click!
  "Screen click (sx,sy) in libGDX touchDown coords (Y-DOWN from top). Returns
   true if the click landed on the bottom bar (consuming it, so it can't leak
   as a world command), false otherwise. The bar has no interactive widgets, it
   just absorbs taps that hit it."
  [_sx sy]
  (let [h  (.getHeight Gdx/graphics)
        sy (long sy)]
    (>= sy (- h bar-h))))

(defn- status-text ^String [world]
  (str (cond (not (clock/running?*)) "STOPPED"
             (clock/paused?*)        "PAUSED"
             :else                   (str "RUNNING " (long (clock/speed*)) "x"))
       "    tick "  (:clock world 0)
       ;; Counts read the derived :kinds index instead of an O(all-entities) scan
       ;; per frame: pawn count is an O(1) sorted-set count; grounded items iterate
       ;; only the item kind (the :pos filter excludes carried items).
       "    pawns " (count (get-in world [:kinds :pawn]))
       "    items " (count (filter :pos (entity/items world)))
       "    log "   (count (:log world))
       "    sel "   (or (ui/selected) "-")
       "    zoom "  (format "%.2f" (double (:zoom (ui/camera))))))

(defn draw
  "Render the bottom bar: full-width background plus the status line on one
   baseline. Reads live viewport dims from Gdx so it stays pinned to the bottom
   across resizes."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  ;; All draw coords precomputed as floats: Clojure widens (+ float float) to
  ;; double, which would force reflective Batch/Font.draw calls every frame.
  (let [vw       (float (.getWidth Gdx/graphics))
        cap      (.getCapHeight font)
        bar-ty   (float (/ (+ bar-h cap) 2.0))           ; center line in [0,bar-h]
        ;; Start the status text PAST the main-tab row, which owns the left end
        ;; of this bar strip (the architect row now sits ABOVE the bar).
        status-x (float (+ (main-tabs/row-width) 12))]
    ;; Full-width bar background, pinned to the bottom. This is the ONE panel
    ;; drawn without a border: it is a screen edge, not a floating panel, and a
    ;; hairline along the top of the viewport edge would read as an artifact.
    (panel/draw! batch pixel [0 0 vw bar-h] {:border? false})
    (.setColor font panel/text)
    (.draw font batch (status-text world) status-x bar-ty)
    ;; Placement-mode banner just above the bar, so the stateful zoning mode is
    ;; visible (the only feedback besides the live drag preview). ASCII only.
    ;; Starts PAST the architect strip, which now occupies the above-bar band
    ;; on the left while the Architect tab is open (zoning is armed from it).
    (when-let [zone ({:zone-stockpile "STOCKPILE" :zone-growing "GROWING ZONE"} (ui/mode))]
      (.setColor font panel/label)
      (.draw font batch (str zone "  -  drag to place, Shift to erase, right-click or Esc to stop")
             (float (+ (build-menu/category-row-width) 12)) (float (+ bar-h 18))))))
