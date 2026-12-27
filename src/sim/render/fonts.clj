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

   The signs of the interface (sim.art.signs) and a patch of plain white lie on the same sheet as
   the letters, so that a whole pane is drawn without changing the texture.

   All of it belongs to the GL thread."
  (:require
   [sim.art.signs     :as signs]
   [sim.render.people :as people]
   [sim.text    :as text]
   [sim.ui.size :as size])
  (:import
   (java.nio ByteBuffer)
   (java.util Arrays HashMap IdentityHashMap)
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.files FileHandle)
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d BitmapFont BitmapFont$Glyph BitmapFontCache PixmapPacker PixmapPacker$Page
                                  TextureAtlas TextureRegion)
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

(defn without-bitmaps
  "PURE: the bytes of a font file without its ready-made pictures of small letters, which have no
   soft edges and which FreeType would take instead of the outlines. The table that lists them is
   given a name nobody asks for, in every face of the file; `font` itself is left alone."
  ^bytes [^bytes font]
  (let [out   (aclone font)
        data  (ByteBuffer/wrap out)
        faces (if (= 0x74746366 (.getInt data 0))                     ; "ttcf", several faces
                (mapv #(.getInt data (int (+ 12 (* 4 (long %))))) (range (.getInt data 8)))
                [0])]
    (doseq [face faces
            i    (range (.getShort data (int (+ (long face) 4))))
            :let [at (int (+ (long face) 12 (* 16 (long i))))]
            :when (= 0x45424c43 (.getInt data at))]                   ; "EBLC"
      (.putInt data at (int 0x2d2d2d2d)))
    out))

(defn- outlines
  "The font file at `path`, as FreeType should see it."
  ^FileHandle [path]
  (let [f    (file path)
        font (without-bitmaps (.readBytes f))
        data (doto (ByteBuffer/allocateDirect (alength font)) (.put font) (.flip))]
    (proxy [FileHandle] [(.path f)]
      (length [] (long (alength font)))
      (map ([] data) ([_mode] data)))))

(defonce ^:private made
  ;; {:for screen-pixels-to-a-unit :fonts {[size bold?] BitmapFont} :packer PixmapPacker
  ;;  :signs {[id size] TextureRegion} :white TextureRegion :texts {BitmapFont {text corners}}}
  (atom nil))

(defn- make
  "One style at `px` pixels, measured in units of `fine` pixels."
  ^BitmapFont [^FreeTypeFontGenerator face ^PixmapPacker packer px fine]
  (let [param (FreeTypeFontGenerator$FreeTypeFontParameter.)]
    (set! (.size param) (int px))
    (set! (.characters param) text/letters)
    (set! (.packer param) packer)
    (set! (.hinting param) FreeTypeFontGenerator$Hinting/Slight)
    (set! (.gamma param) (float 1.0))                                 ; more makes light letters thin
    (set! (.minFilter param) Texture$TextureFilter/Nearest)
    (set! (.magFilter param) Texture$TextureFilter/Nearest)
    (let [f (.generateFont face param)]
      ;; Whoever draws puts it on a whole pixel (sim.ui.panel); libGDX would round to units.
      (.setUseIntegerPositions f false)
      (.setScale (.getData f) (float (/ 1.0 (double fine))))
      f)))

(defn- make-all [faces packer fine]
  (let [open (update-vals faces (fn [[path face]] (FreeTypeFontGenerator. (outlines path) (int face))))]
    (try
      (into {} (for [[size bold? :as style] text/styles]
                 [style (make (open bold?) packer (Math/round (* (double size) (double fine))) fine)]))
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

(defn- pack-signs!
  "Put the signs and the white patch on the sheet: {:signs :white}."
  [^PixmapPacker packer fine]
  (let [white (doto (Pixmap. 8 8 Pixmap$Format/RGBA8888) (.setColor Color/WHITE) (.fill))]
    (.pack packer "white" white)
    (.dispose white))
  (doseq [id signs/all, size signs/sizes]
    (let [pm (people/->pixmap (signs/image id (Math/round (* (double size) (double fine)))))]
      (.pack packer (str (name id) "-" size) pm)
      (.dispose pm)))
  (let [atlas (TextureAtlas.)
        _     (.updateTextureAtlas packer atlas Texture$TextureFilter/Nearest Texture$TextureFilter/Nearest false false)
        white (.findRegion atlas "white")]
    {:signs (into {} (for [id signs/all, size signs/sizes]
                       [[id size] (.findRegion atlas (str (name id) "-" size))]))
     ;; its middle, so that nothing beside it can show
     :white (TextureRegion. white 2 2 4 4)}))

(defn- wide
  "How many units each letter of `f` takes."
  [^BitmapFont f]
  (let [data (.getData f)]
    (fn [c]
      (when-let [^BitmapFont$Glyph g (.getGlyph data c)]
        (* (.xadvance g) (.scaleX data))))))

(defn dispose! "Free all letters." []
  (run! #(.dispose ^BitmapFont %) (vals (:fonts @made)))
  (when-let [^PixmapPacker packer (:packer @made)]
    (doseq [^PixmapPacker$Page page (.getPages packer)]
      (some-> (.getTexture page) .dispose))
    (.dispose packer))
  (reset! made nil)
  (text/go-by!))

(defn ensure!
  "Make the letters for the size of the interface there is now, if these are not they. Before
   any batch begins."
  []
  (let [{:keys [fine]} @size/now]
    (when-not (= fine (:for @made))
      (let [faces (source)
            packer (PixmapPacker. 1024 1024 Pixmap$Format/RGBA8888 1 false)
            fonts (if faces (make-all faces packer fine) (stand-ins))
            signs (pack-signs! packer fine)]
        (when (and (nil? faces) (nil? @made))
          (println "fonts: no PT Sans, using the one of libGDX (see fonts/README.md)"))
        (dispose!)
        (reset! made (merge {:for fine :fonts fonts :packer packer :texts (IdentityHashMap.)} signs))
        (text/go-by! (update-vals fonts wide))))))

(defn font
  "The letters of `size` units, 14, 16 or 20, bold or not."
  ^BitmapFont [size bold?]
  (get (:fonts @made) [size (boolean bold?)]))

(def ^:const ^:private most-texts 4000)

(defn written
  "The corners of `s` written from the point 0, 0, as SpriteBatch takes them: [[Texture floats]
   ...]. Kept, for the same few words stand on the screen for a long time. Not to be changed."
  [^String s size bold?]
  (let [f ^BitmapFont (font size bold?)
        ^IdentityHashMap all (:texts @made)
        ^HashMap of (or (.get all f) (let [m (HashMap.)] (.put all f m) m))]
    (or (.get of s)
        (let [cache (doto (BitmapFontCache. f false) (.addText s (float 0) (float 0)))
              pages (vec (for [page (range (.size (.getRegions f)))
                               :let [n (.getVertexCount cache (int page))]
                               :when (pos? n)]
                           [(.getTexture ^TextureRegion (.get (.getRegions f) (int page)))
                            (Arrays/copyOf (.getVertices cache (int page)) n)]))]
          (when (<= (long most-texts) (.size of)) (.clear of))
          (.put of s pages)
          pages))))

(defn sign
  "The sign `id` at 12, 16 or 24 units, white."
  ^TextureRegion [id size]
  (get (:signs @made) [id size]))

(defn white
  "A patch of plain white, to be stretched and tinted."
  ^TextureRegion []
  (:white @made))
