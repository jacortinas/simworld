(ns sim.ui.inspect-panel
  "Bottom-right hover inspect readout: the concept lines for the tile under
   the cursor, right-aligned at the top of the bottom-right widget column
   (above the environment cluster, which is above the time controls).

   FRAMELESS since the Wave 1 restyle: shadowed text floating directly over
   the world (panel/shadow-text!), no panel body, no border, the reference
   look. The main line draws in the body color and the indented \"  \"
   sub-lines in the dim note color, so the concept hierarchy sim.inspect
   encodes as indentation also reads as tone.

   A dumb view, like the HUD: it reads (ui/hover), asks sim.inspect for the
   lines, and draws them. All logic is in sim.inspect (headless-tested); this
   file only does GL. Consumes NO clicks. Drawn under the fixed UI camera, in
   the same block as hud/draw."
  (:require
   [clojure.string :as str]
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
  "Render the hover readout. No-op when nothing is hovered or the hovered tile
   is off-map (describe-tile -> nil). `world` supplies terrain/entities; the
   readout always reflects what is HOVERED, never the selection."
  [^SpriteBatch batch ^BitmapFont font ^Texture _pixel world tile-size]
  (when-let [hov (ui/hover)]
    (when-let [lines (inspect/describe-tile world hov (ui/hover-point) (ui/click-slack tile-size))]
      (let [vw       (.getWidth Gdx/graphics)
            vh       (.getHeight Gdx/graphics)
            cap      (.getCapHeight font)
            line-h   (+ cap panel/ipad)
            glyphs   (GlyphLayout.)
            ;; widest line drives the block width (for the column slot)
            widths   (mapv (fn [s] (.setText glyphs font ^String s) (.width glyphs)) lines)
            text-w   (double (reduce max 0.0 widths))
            bh       (long (* line-h (count lines)))
            [px py]  (layout/slot :bottom-right :inspect vw vh (long text-w) bh)
            text-r   (+ (double px) text-w)]
        ;; lines top-to-bottom, right-aligned, shadowed over the raw world
        (dotimes [i (count lines)]
          (let [s     ^String (nth lines i)
                w     (double (nth widths i))
                ;; right-aligned text erases indentation, so the sub-line
                ;; hierarchy reads as TONE instead: dim note color
                color (if (str/starts-with? s "  ") panel/note panel/text)
                ty    (- (+ (double py) (double bh)) (* i line-h))]
            (panel/shadow-text! batch font color s (- text-r w) ty)))))))
