(ns sim.ui.old-panel
  "THE one way to draw a UI panel, and the single palette every widget shares.

   Before this ns, five widgets each defined a near-identical private palette:
   three different 'the same' dark fills, three different border colors, and the
   same label white copied five times. A restyle meant editing five files and
   getting four of them subtly wrong. Now a restyle is one file, and the
   grep-able rule that keeps it that way is: NO (Color. ...) definitions in
   src/sim/ui/ outside this file.

   Split, as everywhere else:
     theme + pure geometry   headless-tested (constructing a libGDX Color needs
                             no GL context, so the palette can live beside the
                             geometry without hurting headless tests; the pure
                             fns still must never CALL a Gdx method)
     draw! / button! / ...   the untested GL edge

   Chrome grammar:
     - a PANEL is a translucent body with a 1px hairline border (four thin
       quads through the shared 1px pixel texture), optionally a title strip.
     - a BUTTON keeps sim.screens/draw-button!'s 2px-inset look, because the
       main menu / pause menu / worldgen screens use that fn too and are out of
       Phase C scope. panel/button! only picks the colors.
     - a ROW is sim.detail's vocabulary (:text/:header/:note/:bar), so the
       detail pane, the hover inspect panel and the environment cluster all feed
       ONE dumb interpreter instead of each hand-rolling text placement."
  (:require
   [sim.defs           :as defs]
   [sim.screens        :as screens]
   [sim.render.sprites :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont GlyphLayout TextureRegion)))

(set! *warn-on-reflection* true)

;; --- theme: the single palette --------------------------------------------

(def fill        (Color. 0.10 0.10 0.13 0.93))  ; panel body
(def fill-raised (Color. 0.16 0.16 0.20 1.00))  ; button / cell, neutral
(def fill-active (Color. 0.20 0.42 0.30 1.00))  ; "this is live"
(def fill-open   (Color. 0.32 0.29 0.18 1.00))  ; "this is expanded"
(def fill-sunken (Color. 0.18 0.16 0.16 0.95))  ; disabled / off
(def fill-strong (Color. 0.20 0.34 0.46 1.00))  ; selected tab, open panel
(def border      (Color. 0.45 0.55 0.65 1.00))
(def title-fill  (Color. 0.14 0.16 0.21 1.00))

(def label  (Color. 0.95 0.97 1.00 1.00))       ; button + title text
(def text   (Color. 0.90 0.93 0.98 1.00))       ; body text
(def header (Color. 0.70 0.82 0.95 1.00))       ; section heading
(def note   (Color. 0.62 0.66 0.74 1.00))       ; dim secondary line
(def stranger (Color. 0.52 0.80 0.88 1.00))     ; somebody who is not of the colony

(def bar-track (Color. 0.20 0.20 0.24 1.00))
(def bar-ok    (Color. 0.30 0.62 0.38 1.00))
(def bar-warn  (Color. 0.72 0.62 0.26 1.00))
(def bar-bad   (Color. 0.70 0.30 0.28 1.00))

(def sev-critical (Color. 0.78 0.26 0.24 1.00))
(def sev-warn     (Color. 0.80 0.66 0.26 1.00))
(def sev-note     (Color. 0.42 0.56 0.72 1.00))

;; The same three hues at panel-body alpha. Pre-built rather than blended per
;; frame: a Color allocation per alert per frame would be pure garbage, and
;; keeping them here preserves the one-palette rule.
(def sev-critical-wash (Color. 0.30 0.12 0.13 0.93))
(def sev-warn-wash     (Color. 0.28 0.23 0.12 0.93))
(def sev-note-wash     (Color. 0.14 0.18 0.24 0.93))

(defn severity-color
  "Accent Color for an alert severity keyword; an unknown severity degrades to
   the calmest one rather than throwing."
  ^Color [severity]
  (case severity
    :critical sev-critical
    :warn     sev-warn
    sev-note))

;; Letter envelope accents (sim.letters): good news gets gold; threat and
;; neutral reuse the severity hues so the right edge reads as ONE language.
(def env-good      (Color. 0.83 0.66 0.24 1.00))
(def env-good-wash (Color. 0.28 0.23 0.10 0.93))

(defn envelope-color
  "Accent Color for a letter envelope kind (:good/:neutral/:threat); an
   unknown kind degrades to the calm neutral blue."
  ^Color [env]
  (case env
    :threat sev-critical
    :good   env-good
    sev-note))

(defn envelope-wash
  "Panel-body Color for a letter envelope kind, the severity-wash analogue."
  ^Color [env]
  (case env
    :threat sev-critical-wash
    :good   env-good-wash
    sev-note-wash))

;; Mood-band chip fills for the colonist bar (sim.mental/mood-band). Muted, not
;; saturated: a row of chips is glanced at, not stared into.
(def mood-happy-fill (Color. 0.16 0.26 0.18 1.00))

(defn mood-fill
  "Chip Color for a sim.mental/mood-band bucket. An unknown band reads neutral."
  ^Color [band]
  (case band
    :breaking sev-critical-wash
    :low      sev-warn-wash
    :happy    mood-happy-fill
    fill-raised))

(defn severity-wash
  "Panel-body Color for an alert severity: the accent hue at body alpha, so a
   stack of alerts reads as tinted panels rather than shouting blocks."
  ^Color [severity]
  (case severity
    :critical sev-critical-wash
    :warn     sev-warn-wash
    sev-note-wash))

(def icon-dim (Color. 0.80 0.80 0.86 0.70))      ; the icon on a disabled button

(def text-shadow (Color. 0.0 0.0 0.0 0.85))

;; --- pure geometry ---------------------------------------------------------

(def ^:const ipad 6)        ; inner padding, panel px
(def ^:const border-px 1)
(def ^:const title-h 20)

(defn content-rect
  "Pure: the inner [x y w h] of panel `rect`, inset by the border + padding and,
   when `title?`, by the title strip along the top."
  [[x y w h] title?]
  (let [in (+ (long border-px) (long ipad))
        th (if title? (long title-h) 0)]
    [(+ (long x) in)
     (+ (long y) in)
     (- (long w) (* 2 in))
     (- (long h) (* 2 in) th)]))

(defn outer-rect
  "Pure: the outer [w h] a panel needs to hold a `cw` x `ch` content block, with
   a title strip when `title?`. The inverse of content-rect's insets, so a
   widget sizes itself from its measured text instead of guessing."
  [[cw ch] title?]
  (let [in (+ (long border-px) (long ipad))]
    [(+ (long cw) (* 2 in))
     (+ (long ch) (* 2 in) (if title? (long title-h) 0))]))

(defn row-rects
  "Pure: `n` stacked rects of height `row-h` inside content rect `rect`, listed
   TOP-DOWN (index 0 is the topmost). Every consumer lists downward, so this
   kills three separate hand-rolled (- top (* (inc i) row-h)) expressions."
  [[x y w h] row-h n]
  (let [top (+ (long y) (long h))]
    (mapv (fn [i] [(long x) (- top (* (inc (long i)) (long row-h))) (long w) (long row-h)])
          (range n))))

(defn fits?
  "Pure: does rect [x y w h] lie entirely inside a `vw` x `vh` viewport? The
   clamp check a widget uses before drawing something cursor-positioned."
  [[x y w h] vw vh]
  (and (>= (long x) 0) (>= (long y) 0)
       (<= (+ (long x) (long w)) (long vw))
       (<= (+ (long y) (long h)) (long vh))))

(defn hit-index
  "Pure hit-test shared by the stacked-pill widgets (alerts, letters, the
   resource readout): the :index of the first {:index :rect} in `rects` whose
   rect contains screen click (sx,sy), or nil. Screen coords are libGDX touch
   coords (Y-DOWN), so each Y-up rect is flipped against `vh` first."
  [rects vh sx sy]
  (let [vh (double vh) sx (double sx) sy (double sy)]
    (some (fn [{:keys [index rect]}]
            (let [[x y w h] rect
                  x   (double x) y (double y) w (double w) h (double h)
                  top (- vh (+ y h))]
              (when (and (<= x sx (+ x w)) (<= top sy (+ top h)))
                index)))
          rects)))

(defn tooltip-at
  "Pure: the first spec in `rects` (each {:rect [x y w h] ...}) whose rect
   contains UI-cam cursor (mx,my) AND carries a :tooltip, else nil. Hover
   position comes from Gdx.input in the caller's draw fn, exactly like
   screens/hover-cursor!, so tooltips need no input plumbing and no ui-state."
  [rects mx my]
  (some (fn [{:keys [rect tooltip] :as spec}]
          (when (and tooltip (screens/inside? rect mx my)) spec))
        rects))

(defn tooltip-rect
  "Pure: placement for a `tw` x `th` tooltip at cursor (mx,my), offset up-right
   of the cursor and CLAMPED so it stays fully on a `vw` x `vh` viewport (a
   tooltip on the right edge flips to the cursor's left instead of running off)."
  [tw th mx my vw vh]
  (let [tw (long tw) th (long th)
        x  (+ (long mx) 14)
        y  (+ (long my) 10)
        x  (if (> (+ x tw) (long vw)) (- (long mx) tw 6) x)
        y  (if (> (+ y th) (long vh)) (- (long my) th 6) y)]
    [(max 0 x) (max 0 y) tw th]))

;; --- GL chrome (untested edge) --------------------------------------------

(defn text-width
  "Pixel width of `s` in `font`. A measurement, not geometry: it needs a real
   font object, so it lives on the GL side of the split even though it draws
   nothing."
  ^double [^BitmapFont font ^String s]
  (.width (GlyphLayout. font s)))

(defn- fill-rect!
  [^SpriteBatch batch ^Texture pixel ^Color color [x y w h]]
  (.setColor batch color)
  (.draw batch pixel (float x) (float y) (float w) (float h)))

(defn- stroke-rect!
  "1px hairline border as four thin quads. A real stroke, not the 2px-inset
   trick screens/draw-button! uses: panels get a crisp outline."
  [^SpriteBatch batch ^Texture pixel ^Color color [x y w h]]
  (let [x (double x) y (double y) w (double w) h (double h)
        t (double border-px)]
    (.setColor batch color)
    (.draw batch pixel (float x) (float y) (float w) (float t))                ; bottom
    (.draw batch pixel (float x) (float (+ y h (- t))) (float w) (float t))     ; top
    (.draw batch pixel (float x) (float y) (float t) (float h))                ; left
    (.draw batch pixel (float (+ x w (- t))) (float y) (float t) (float h))))   ; right

(defn draw!
  "Draw panel chrome for `rect`. opts:
     :fill     body Color            (default the theme fill)
     :border?  hairline border       (default true; pass false for a screen-edge
                                      bar like the HUD, which is not a floating
                                      panel)
     :title    string                (draws a title strip along the top)
     :font     ^BitmapFont for the title
   Leaves the batch tint reset to WHITE so the next sprite draw is untinted."
  ([batch pixel rect] (draw! batch pixel rect nil))
  ([^SpriteBatch batch ^Texture pixel [x y w h] opts]
   (let [rect    [x y w h]
         fc      (or (:fill opts) fill)
         title   (:title opts)
         ^BitmapFont font (:font opts)]
     (fill-rect! batch pixel fc rect)
     (when (get opts :border? true)
       (stroke-rect! batch pixel border rect))
     (when (and title font)
       (let [ty (- (+ (double y) (double h)) (double title-h))]
         (fill-rect! batch pixel title-fill [x ty w title-h])
         (.setColor batch Color/WHITE)
         (.setColor font label)
         (let [cap (.getCapHeight font)]
           (.draw font batch ^String title
                  (float (+ (double x) ipad))
                  (float (+ ty (/ (+ (double title-h) cap) 2.0)))))))
     (.setColor batch Color/WHITE))))

(defn state-fill
  "Theme fill for a button `state`: :active (live), :open (expanded),
   :strong (selected), :disabled (off), anything else neutral."
  ^Color [state]
  (case state
    :active   fill-active
    :open     fill-open
    :strong   fill-strong
    :disabled fill-sunken
    fill-raised))

(defn button!
  "Draw a themed button: the shared inset-button grammar with this ns's colors.
   `state` is the state-fill keyword. Delegates to sim.screens/draw-button! so
   the out-of-scope menu screens keep working off the same primitive."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel rect ^String text state]
  (screens/draw-button! batch font pixel border (state-fill state) label rect text))

(defn icon-region
  "The TextureRegion for UI icon `graphic-id`, or nil when the graphic (or its
   art) does not resolve. nil is the caller's cue to fall back to a text label,
   which is what lets icon art arrive one piece at a time without the UI ever
   breaking. An item shows as a full pile, which reads best small."
  ^TextureRegion [graphic-id now-ms]
  (when graphic-id
    (some-> (defs/graphic graphic-id) (sprites/graphic-region {:now-ms now-ms :count 99}))))

(defn icon!
  "Blit `region` centered in `rect`, inset so it does not touch the border, tinted
   `color`. Leaves the batch white."
  [^SpriteBatch batch ^TextureRegion region [x y w h] ^Color color]
  (let [s  (- (min (double w) (double h)) 6.0)
        ix (+ (double x) (/ (- (double w) s) 2.0))
        iy (+ (double y) (/ (- (double h) s) 2.0))]
    (.setColor batch color)
    (.draw batch region (float ix) (float iy) (float s) (float s))
    (.setColor batch Color/WHITE)))

(defn icon-button!
  "Themed button showing `graphic-id`'s art when it resolves and `text`
   otherwise. The text fallback is the SHIPPING behavior, not a stopgap: the
   architect bar works with no icon art at all and improves as icons land."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel rect ^String text graphic-id state now-ms]
  (if-let [region (icon-region graphic-id now-ms)]
    (do (screens/draw-button! batch font pixel border (state-fill state) label rect "")
        (icon! batch region rect (if (= :disabled state) icon-dim Color/WHITE)))
    (button! batch font pixel rect text state)))

(defn tooltip!
  "Draw `text` as a small tooltip near UI-cam cursor (mx,my), clamped onto the
   `vw` x `vh` viewport. Generic chrome (every widget eventually wants one), and
   the reason tooltips waited for the font work: at the old default BitmapFont
   size a tooltip was unreadable."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel ^String text mx my vw vh]
  (let [tw   (long (+ (text-width font text) (* 2 ipad)))
        th   (long (+ (.getCapHeight font) (* 2 ipad)))
        rect (tooltip-rect tw th mx my vw vh)
        [x y _ h] rect]
    (draw! batch pixel rect)
    (.setColor font label)
    (.draw font batch text
           (float (+ (double x) ipad))
           (float (- (+ (double y) (double h)) ipad)))))

(defn shadow-text!
  "Draw `s` twice: a dark 1px drop shadow, then the text in `color`. The
   FRAMELESS-text primitive for widgets that float directly over the world
   (resource readout, tile inspect, world-space labels): legible on any
   terrain without paying for panel chrome. (x,y) is the text baseline, like
   BitmapFont.draw."
  [^SpriteBatch batch ^BitmapFont font ^Color color ^String s x y]
  (.setColor font text-shadow)
  (.draw font batch s (float (+ (double x) 1.0)) (float (- (double y) 1.0)))
  (.setColor font color)
  (.draw font batch s (float x) (float y)))

(defn bar-color
  "Meter color by fill fraction: red under a quarter, amber under a half, else
   green. One rule, so every meter in the UI reads the same."
  ^Color [frac]
  (cond (< (double frac) 0.25) bar-bad
        (< (double frac) 0.50) bar-warn
        :else                  bar-ok))

(defn- draw-text-row!
  [^SpriteBatch batch ^BitmapFont font ^Color color [x y _w h] ^String s]
  (let [cap (.getCapHeight font)
        ty  (float (+ (double y) (/ (+ (double h) cap) 2.0)))]
    (.setColor font color)
    (.draw font batch s (float (+ (double x) 2.0)) ty)))

(defn- draw-bar-row!
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel [x y w h] ^String text frac ^Color color]
  (let [x (double x) y (double y) w (double w) h (double h)
        th (- h 4.0)]
    (.setColor batch bar-track)
    (.draw batch pixel (float x) (float (+ y 2.0)) (float w) (float th))
    (.setColor batch color)
    (.draw batch pixel (float x) (float (+ y 2.0)) (float (* w (double frac))) (float th))
    (.setColor batch Color/WHITE)
    (.setColor font label)
    (let [cap (.getCapHeight font)]
      (.draw font batch text (float (+ x 4.0)) (float (+ y (/ (+ h cap) 2.0)))))))

(defn draw-row!
  "Interpret ONE sim.detail row ({:type :text|:header|:note|:bar}) into `rect`. A
   :progress row is a :bar for work done, where low is not bad: always one color. In a
   :bad-bar (pain) it is a full one that is bad.
   An unknown row type is skipped rather than throwing, so a new row type added
   to sim.detail degrades to a blank line instead of a crashed frame."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel {:keys [type s label frac]} rect]
  (case type
    :header (draw-text-row! batch font header rect s)
    :text   (draw-text-row! batch font text   rect s)
    :note   (draw-text-row! batch font note   rect s)
    :bar      (draw-bar-row! batch font pixel rect label frac (bar-color frac))
    :bad-bar  (draw-bar-row! batch font pixel rect label frac (bar-color (- 1.0 (double frac))))
    :progress (draw-bar-row! batch font pixel rect label frac bar-ok)
    nil))

(defn draw-rows!
  "Interpret a row seq into the `rects` produced by row-rects (pairwise, so a
   short rect list simply truncates)."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel rows rects]
  (doseq [[row rect] (map vector rows rects)]
    (draw-row! batch font pixel row rect)))

