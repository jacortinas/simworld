(ns sim.render.art-sheet
  "The forge's VERIFICATION lever: render every registered sprite onto one labeled
   contact sheet, at 1x and 4x, over both a neutral dark strip and a grass strip.

   Why this exists at all: judging art by reading one PNG per sprite per iteration
   is the dominant cost of art work in an agent loop. One sheet answers the only
   two questions that matter in a batch (does the silhouette read at 1x, and does
   it read on the background it will actually sit on) in a single image.

   The two strips are not decoration. A sprite judged on a dark checkerboard and
   then dropped onto grass is the classic way forged art turns out to be
   low-contrast mush in situ; the grass strip is the honest test, the dark strip
   shows what the outline is doing.

   Java2D like sim.render.snapshot and sim.render.pixel-art, so it runs headless
   with no GL context. This is an IO edge: the layout arithmetic is trivial and
   the output is judged by eye, so it is deliberately untested."
  (:require
   [sim.render.pixel-art :as pa])
  (:import
   (java.awt Color Font RenderingHints)
   (java.awt.image BufferedImage)
   (java.io File)
   (javax.imageio ImageIO)))

(set! *warn-on-reflection* true)

(def ^:private ^:const sheet-w 1000)
(def ^:private ^:const pad 14)
(def ^:private ^:const label-h 16)
(def ^:private ^:const zoom 4)

;; The grass strip's color is sampled from terrain.edn's :grass :color
;; [0.36 0.62 0.30], so "reads on grass" here means the same green the game paints
;; under the clutter decals.
(def ^:private dark-bg  (Color. 32 36 44))
(def ^:private grass-bg (Color. 92 158 77))

(defn- scaled
  "The sprite's image at `mult` times its authored scale."
  ^BufferedImage [{:keys [rows palette scale]} ^long mult]
  (pa/rows->image rows palette (* (long (or scale 1)) mult)))

(defn- entries
  "Registry entries resolved and sorted by name, with their 1x and zoomed images."
  []
  (->> pa/sprites
       (sort-by key)
       (mapv (fn [[k entry]]
               (let [r (pa/resolve-sprite entry)]
                 {:name  (name k)
                  :one   (scaled r 1)
                  :big   (scaled r zoom)})))))

(defn- cell-size
  "[w h] a sprite's cell occupies: the 1x and zoomed images side by side under a
   label, with a floor wide enough for the label text."
  [{:keys [^BufferedImage one ^BufferedImage big]}]
  [(max 132 (+ (.getWidth one) 8 (.getWidth big)))
   (+ label-h 4 (max (.getHeight one) (.getHeight big)))])

(defn- layout
  "Flow the cells into rows no wider than `sheet-w`. Returns [placements height]
   where a placement is the entry plus its [x y] within the panel."
  [es]
  (loop [[e & more] es, x (long pad), y (long pad), row-h 0, out []]
    (if-not e
      [out (+ y row-h pad)]
      (let [[cw ch] (cell-size e)
            wrap?   (> (+ x (long cw) pad) sheet-w)
            x'      (long (if wrap? pad x))
            y'      (long (if wrap? (+ y row-h pad) y))
            row-h'  (long (if wrap? ch (max (long row-h) (long ch))))]
        (recur more (long (+ x' (long cw) pad)) y' row-h'
               (conj out (assoc e :x x' :y y')))))))

(defn- draw-panel
  [^java.awt.Graphics2D g placements y0 h ^Color bg ^String title]
  (.setColor g bg)
  (.fillRect g 0 (int y0) (int sheet-w) (int h))
  (.setColor g (Color. 255 255 255 150))
  (.setFont g (Font. "SansSerif" Font/BOLD 12))
  (.drawString g title (int pad) (int (+ y0 14)))
  (.setFont g (Font. "SansSerif" Font/PLAIN 11))
  (doseq [{:keys [^String name ^BufferedImage one ^BufferedImage big x y]} placements]
    (let [x  (int x)
          y  (int (+ y0 y 18))                     ; 18 leaves room for the panel title
          by (+ y label-h 4)]
      (.setColor g (Color. 255 255 255 190))
      (.drawString g name x (+ y label-h -3))
      (.drawImage g one x (+ by (- (.getHeight big) (.getHeight one))) nil)
      (.drawImage g big (+ x (.getWidth one) 8) by nil))))

(defn art-sheet!
  "Write the contact sheet to `path` and return it. Every registry sprite appears
   twice: once over the neutral dark strip, once over grass, each shown at 1x
   (left, baseline-aligned) and at 4x (right).

   Read this ONE image to judge a batch. Iterate at the grid or generator-argument
   level, then re-run; per-sprite Reads are for final polish only."
  ([] (art-sheet! ".context/snaps/forge-sheet.png"))
  ([path]
   (let [es             (entries)
         [places p-h]   (layout es)
         panel-h        (+ p-h 22)
         img            (BufferedImage. sheet-w (* 2 panel-h) BufferedImage/TYPE_INT_RGB)
         g              (.createGraphics img)]
     (.setRenderingHint g RenderingHints/KEY_INTERPOLATION
                        RenderingHints/VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
     (.setRenderingHint g RenderingHints/KEY_ANTIALIASING
                        RenderingHints/VALUE_ANTIALIAS_ON)
     (draw-panel g places 0 panel-h dark-bg "neutral dark")
     (draw-panel g places panel-h panel-h grass-bg "on grass")
     (.dispose g)
     (let [f (File. ^String path)]
       (when-let [p (.getParentFile f)] (.mkdirs p))
       (ImageIO/write img "png" f)
       (.getAbsolutePath f)))))
