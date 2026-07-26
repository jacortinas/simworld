(ns sim.ui.inspect-panel
  "Bottom-right hover inspect pane: the concept lines for the tile under the
   cursor, right-aligned on a translucent panel, at the top of the bottom-right
   widget column (above the environment cluster, which is above the time
   controls, which sit on the HUD bar).

   A dumb view, like the HUD: it reads (ui/hover), asks sim.inspect for the
   lines, and draws them. All logic is in sim.inspect (headless-tested); this
   file only does GL. Consumes NO clicks. Drawn under the fixed UI camera, in
   the same block as hud/draw.

   Chrome and colors come from sim.ui.panel (the one panel vocabulary); the
   position comes from sim.ui.layout's bottom-right column, so this widget no
   longer keeps its own copy of the HUD bar height. Right-alignment uses a
   GlyphLayout to measure each line's pixel width."
  (:require
   [sim.ui-state  :as ui]
   [sim.inspect   :as inspect]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont GlyphLayout)))

(set! *warn-on-reflection* true)

(defn draw
  "Render the hover panel. No-op when nothing is hovered or the hovered tile is
   off-map (describe-tile -> nil). `world` supplies terrain/entities; the panel
   always reflects the HOVERED tile, never the selection."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (when-let [hov (ui/hover)]
    (when-let [lines (inspect/describe-tile world hov)]
      (let [vw       (.getWidth Gdx/graphics)
            vh       (.getHeight Gdx/graphics)
            cap      (.getCapHeight font)
            line-h   (+ cap panel/ipad)
            glyphs   (GlyphLayout.)
            ;; widest line drives the panel width
            widths   (mapv (fn [s] (.setText glyphs font ^String s) (.width glyphs)) lines)
            text-w   (double (reduce max 0.0 widths))
            [pw ph]  (panel/outer-rect [(long text-w) (long (* line-h (count lines)))] false)
            [px py]  (layout/slot :bottom-right :inspect vw vh pw ph)
            [cx cy cw ch] (panel/content-rect [px py pw ph] false)
            text-r   (float (+ (double cx) (double cw)))]
        (panel/draw! batch pixel [px py pw ph])
        ;; lines top-to-bottom, right-aligned within the content box
        (.setColor font panel/text)
        (dotimes [i (count lines)]
          (let [s  ^String (nth lines i)
                w  (double (nth widths i))
                ;; top line at the top of the content box; libGDX text y is the
                ;; baseline (top of the glyphs), so offset down by cap.
                ty (float (- (+ (double cy) (double ch)) (* i line-h)))
                tx (float (- text-r w))]
            (.draw font batch s tx ty)))))))
