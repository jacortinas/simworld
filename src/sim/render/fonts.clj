(ns sim.render.fonts
  "UI font lifecycle: one TTF rasterized by FreeType into three BitmapFonts.

   Shaped exactly like sim.render.sprites (a defonce atom of GL resources,
   `load!` from gdx create, `dispose!` from gdx dispose, a lookup that DEGRADES
   rather than throws), because it is the same kind of thing: a GL-owned asset
   cache that the pure layers never touch.

   Three sizes, generated once and cached:
     :small  tooltips, alert sublabels, chip initials
     :body   everything the old default BitmapFont did
     :title  panel title strips, the pane's colonist name

   Two rules keep text crisp:

   1. NEVER setScale up. The blur this ns exists to fix came from upscaling a
      small bitmap atlas. Crispness comes from GENERATING at the target pixel
      size; the only setScale here is the HiDPI DOWNscale below, which is
      texel-dense and sharp.
   2. On a HiDPI display the backbuffer is larger than the logical window, so a
      15px atlas would be stretched by the UI camera's projection no matter how
      it was generated. `dpi-scale` measures that factor and the generator
      supersamples by it, then scales back down. The recipe lives in one place.

   Missing-file degrade: with no fonts/ui.ttf on disk every key falls back to a
   bare (BitmapFont.), the same 'a content gap degrades, it does not crash'
   discipline as sprites/graphic-region returning nil. That is deliberate: the
   pipeline ships BEFORE a font face is chosen, and dropping the TTF in later is
   a zero-code change.

   Tuning knob: the atlas filters are Nearest, which is right for a pixel face
   and for text drawn at native size. If a smooth (non-pixel) face reads jagged,
   switch both filters to Linear. That is the single knob."
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d BitmapFont)
   (com.badlogic.gdx.graphics.g2d.freetype
    FreeTypeFontGenerator
    FreeTypeFontGenerator$FreeTypeFontParameter
    FreeTypeFontGenerator$Hinting)))

(set! *warn-on-reflection* true)

(def ^:const font-path
  "Where the UI face is expected. Loose art lives at the REPO ROOT next to
   32rogues/ and graphics/, not under resources/, so this resolves working-dir
   relative through Gdx.files/internal."
  "fonts/ui.ttf")

(def sizes
  "Generated point sizes, in UI-cam pixels (the UI camera never zooms, so these
   are literal on-screen pixel heights)."
  {:small 12 :body 15 :title 20})

(defonce ^:private fonts
  (atom {}))

(defn dpi-scale
  "Backbuffer pixels per logical pixel, >= 1.0. 1.0 on a normal display, 2.0 on
   a retina Mac. Measured, never assumed: guessing here is the difference
   between crisp text and text that reads soft for no visible reason."
  ^double []
  (let [g Gdx/graphics]
    (if (nil? g)
      1.0
      (let [w  (.getWidth g)
            bw (.getBackBufferWidth g)]
        (if (pos? w)
          (max 1.0 (/ (double bw) (double w)))
          1.0)))))

(defn- generate-font
  "Rasterize one size from `gen` at `px` logical pixels, supersampled by `scale`
   and scaled back down so it lands texel-dense on a HiDPI backbuffer."
  ^BitmapFont [^FreeTypeFontGenerator gen ^long px ^double scale]
  (let [param (FreeTypeFontGenerator$FreeTypeFontParameter.)]
    (set! (.size param) (int (Math/round (* (double px) scale))))
    (set! (.hinting param) FreeTypeFontGenerator$Hinting/Full)
    (set! (.genMipMaps param) false)
    (set! (.minFilter param) Texture$TextureFilter/Nearest)
    (set! (.magFilter param) Texture$TextureFilter/Nearest)
    (let [f (.generateFont gen param)]
      (.setUseIntegerPositions f true)
      (when (> scale 1.0)
        (.setScale (.getData f) (float (/ 1.0 scale))))
      f)))

(defn- fallback-fonts
  "Three handles to bare default BitmapFonts, one per size key. Each key gets its
   OWN instance so dispose! can free them uniformly without double-freeing."
  []
  (into {} (map (fn [k] [k (BitmapFont.)])) (keys sizes)))

(defn load!
  "Generate every size from `font-path` and cache them. GL thread only (called
   from the gdx create callback). Idempotent-ish: a second call replaces the
   cache, so dispose! first if you ever reload. Degrades to default BitmapFonts
   when the TTF is absent, logging once so the reason is visible."
  []
  (let [fh (.internal Gdx/files font-path)]
    (if-not (.exists fh)
      (do (println (str "fonts: " font-path " not found, using the default BitmapFont"))
          (reset! fonts (fallback-fonts)))
      (let [gen   (FreeTypeFontGenerator. fh)
            scale (dpi-scale)]
        (try
          (reset! fonts (into {} (map (fn [[k px]] [k (generate-font gen (long px) scale)]))
                              sizes))
          (finally
            ;; The FT face is freed here; the generated BitmapFonts own their
            ;; atlases and outlive the generator.
            (.dispose gen)))))))

(defn dispose!
  "Free every cached font. GL thread only (gdx dispose). This ns owns all three,
   so nobody else may dispose one out from under it."
  []
  (doseq [[_ ^BitmapFont f] @fonts] (.dispose f))
  (reset! fonts {}))

(defn font
  "The cached BitmapFont for size key `k` (:small/:body/:title). An unknown key
   degrades to :body. nil before load! has run."
  ^BitmapFont [k]
  (let [m @fonts]
    (or (get m k) (get m :body))))
