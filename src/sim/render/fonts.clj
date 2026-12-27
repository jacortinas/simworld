(ns sim.render.fonts
  "The letters of the interface: PT Sans, regular and bold, in the three sizes of sim.text.

   They are made by FreeType at the very size in pixels at which they are drawn, for the size of
   the interface and the density of the screen there are (sim.ui.size), and made anew when one
   of these changes. So a letter is never stretched. sim.text is told how wide they came out.

   Where the font comes from, the first that is there:
     1. fonts/ in the folder of the game (see fonts/README.md)
     2. the copy that every Mac has
     3. the one font libGDX brings along, which has one size and no bold. It is stretched, and
        only there so that the game can be played without any font.

   All of it belongs to the GL thread."
  (:require
   [sim.text    :as text]
   [sim.ui.size :as size])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.files FileHandle)
   (com.badlogic.gdx.graphics Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d BitmapFont BitmapFont$Glyph TextureRegion)
   (com.badlogic.gdx.graphics.g2d.freetype
    FreeTypeFontGenerator
    FreeTypeFontGenerator$FreeTypeFontParameter
    FreeTypeFontGenerator$Hinting)))

(set! *warn-on-reflection* true)

(def ^:private in-the-game
  {false ["fonts/PT_Sans-Web-Regular.ttf" 0]
   true  ["fonts/PT_Sans-Web-Bold.ttf" 0]})

(def ^:private on-a-mac
  "One file with eight faces in it."
  {false ["/System/Library/Fonts/Supplemental/PTSans.ttc" 0]
   true  ["/System/Library/Fonts/Supplemental/PTSans.ttc" 7]})

(defn- file ^FileHandle [^String path]
  (if (.startsWith path "/") (.absolute Gdx/files path) (.internal Gdx/files path)))

(defn- source
  "The first place with both faces, {bold? [path face]}, or nil."
  []
  (first (filter (fn [faces] (every? (fn [[path]] (.exists (file path))) (vals faces)))
                 [in-the-game on-a-mac])))

(defonce ^:private made
  ;; {:for [scale density] :fonts {[size bold?] BitmapFont}}
  (atom nil))

(defn- make
  "One style at `px` pixels, measured in units of `fine` pixels."
  ^BitmapFont [^FreeTypeFontGenerator face px fine]
  (let [param (FreeTypeFontGenerator$FreeTypeFontParameter.)]
    (set! (.size param) (int px))
    (set! (.characters param) text/letters)
    (set! (.hinting param) FreeTypeFontGenerator$Hinting/Slight)
    (set! (.minFilter param) Texture$TextureFilter/Nearest)
    (set! (.magFilter param) Texture$TextureFilter/Nearest)
    (let [f (.generateFont face param)]
      ;; Whoever draws puts it on a whole pixel (sim.ui.panel); libGDX would round to units.
      (.setUseIntegerPositions f false)
      (.setScale (.getData f) (float (/ 1.0 (double fine))))
      f)))

(defn- make-all [faces fine]
  (let [open (update-vals faces (fn [[path face]] (FreeTypeFontGenerator. (file path) (int face))))]
    (try
      (into {} (for [[size bold? :as style] text/styles]
                 [style (make (open bold?) (Math/round (* (double size) (double fine))) fine)]))
      (finally (run! #(.dispose ^FreeTypeFontGenerator %) (vals open))))))

(defn- stand-ins
  "The font of libGDX, 15 pixels large, stretched to every style."
  []
  (into {} (for [[size :as style] text/styles]
             [style (let [f (BitmapFont.)]
                      (doseq [^TextureRegion r (.getRegions f)]
                        (.setFilter ^Texture (.getTexture r) Texture$TextureFilter/Linear Texture$TextureFilter/Linear))
                      (.setUseIntegerPositions f false)
                      (.setScale (.getData f) (float (/ (double size) 17.0)))
                      f)])))

(defn- wide
  "How many units each letter of `f` takes."
  [^BitmapFont f]
  (let [data (.getData f)]
    (fn [c]
      (when-let [^BitmapFont$Glyph g (.getGlyph data c)]
        (* (.xadvance g) (.scaleX data))))))

(defn dispose! "Free all letters." []
  (run! #(.dispose ^BitmapFont %) (vals (:fonts @made)))
  (reset! made nil)
  (text/go-by!))

(defn ensure!
  "Make the letters for the size of the interface there is now, if these are not they. Before
   any batch begins."
  []
  (let [{:keys [fine]} @size/now]
    (when-not (= fine (:for @made))
      (let [faces (source)
            fonts (if faces (make-all faces fine) (stand-ins))]
        (when (and (nil? faces) (nil? @made))
          (println "fonts: no PT Sans, using the one of libGDX (see fonts/README.md)"))
        (dispose!)
        (reset! made {:for fine :fonts fonts})
        (text/go-by! (update-vals fonts wide))))))

(defn font
  "The letters of `size` units, 14, 16 or 20, bold or not."
  (^BitmapFont [size bold?] (get (:fonts @made) [size (boolean bold?)]))
  (^BitmapFont [old-name] (case old-name :small (font 14 false) :title (font 20 true) (font 16 false))))
