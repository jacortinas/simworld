(ns sim.render.photo
  "Small pictures of the game for the list of saves: one of how it looks now is taken every so often while
   somebody plays, so that there always is one when the game is saved (sim.keeping), whatever for. And those of the
   saves are drawn.

   What is on the screen is copied within the graphics card and made small there, and only read some frames
   later, when it has long been drawn: so no frame waits for it. GL thread, all of it."
  (:require
   [sim.keeping :as keeping]
   [sim.saves   :as saves])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color GL20 Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (com.badlogic.gdx.graphics.glutils FrameBuffer GLOnlyTextureData)
   (java.nio ByteBuffer ByteOrder)))

(set! *warn-on-reflection* true)

(def ^:const ^:private wide 384)
(def ^:const ^:private high 216)
(def ^:const ^:private every-ms "From one picture to the next." 15000)
(def ^:const ^:private frames-later "How long a picture is left before it is read." 3)

(defn part
  "PURE: the part of a screen of `w` by `h` pixels that a picture shows, [x y w h]: the middle, in its shape."
  [w h]
  (let [w (long w) h (long h)
        k (min (/ w (double wide)) (/ h (double high)))
        pw (max 1 (long (* k (long wide)))) ph (max 1 (long (* k (long high))))]
    [(quot (- w pw) 2) (quot (- h ph) 2) pw ph]))

;; --- of the game ------------------------------------------------------------------------

;; {:screen Texture, a copy of the screen; :size its; :small FrameBuffer; :batch SpriteBatch}
(defonce ^:private things (atom nil))
;; {:sitting :at :still? of the last one; :read-in frames, nil once it is read}
(defonce ^:private last-one (atom nil))

(defn- ensure-things! [[_ _ w h]]
  (when (not= [w h] (:size @things))
    (some-> ^Texture (:screen @things) .dispose)
    (swap! things assoc :size [w h]
           :screen (doto (Texture. (GLOnlyTextureData. (int w) (int h) 0 GL20/GL_RGB GL20/GL_RGB GL20/GL_UNSIGNED_BYTE))
                     (.setFilter Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear))))
  (when-not (:small @things)
    (swap! things assoc :small (FrameBuffer. Pixmap$Format/RGBA8888 (int wide) (int high) false) :batch (SpriteBatch. 1)))
  @things)

(defn- copy! []
  (let [g  Gdx/graphics
        [x y w h :as part] (part (.getBackBufferWidth g) (.getBackBufferHeight g))
        {:keys [^Texture screen ^FrameBuffer small ^SpriteBatch batch]} (ensure-things! part)]
    (.bind screen)
    (.glCopyTexSubImage2D Gdx/gl GL20/GL_TEXTURE_2D 0 0 0 (int x) (int y) (int w) (int h))
    (.glGenerateMipmap Gdx/gl20 GL20/GL_TEXTURE_2D)
    (.begin small)
    (.setToOrtho2D (.getProjectionMatrix batch) 0 0 (float wide) (float high))
    (.disableBlending batch)
    (.begin batch)
    ;; What comes from the screen has its foot first, other than what comes from a file.
    (.draw batch screen (float 0) (float 0) (float wide) (float high) 0 0 (int w) (int h) false true)
    (.end batch)
    (.end small)))

(defn- read! []
  (let [{:keys [^FrameBuffer small]} @things
        n   (* 4 (long wide) (long high))
        buf (.order (ByteBuffer/allocateDirect n) (ByteOrder/nativeOrder))
        out (byte-array n)]
    (.begin small)
    (.glReadPixels Gdx/gl 0 0 (int wide) (int high) GL20/GL_RGBA GL20/GL_UNSIGNED_BYTE buf)
    (.end small)
    (.get buf out)
    (keeping/picture! {:w wide :h high :rgba out})))

(declare let-go!)

(defn look!
  "Called in every frame once the world is on the screen and nothing of the interface yet. `still?`: is the menu open, from
   which one leaves? Then one is taken at once."
  [still?]
  (let-go!)
  (when-let [now-at (keeping/sitting)]
    (let [{:keys [sitting at read-in] was-still? :still?} @last-one
          now (System/currentTimeMillis)]
      (cond
        (or (not (identical? sitting now-at)) (and still? (not was-still?)) (< (long every-ms) (- now (long at))))
        (do (copy!) (reset! last-one {:sitting now-at :at now :still? still? :read-in frames-later}))

        (nil? read-in)         (swap! last-one assoc :still? still?)
        (zero? (long read-in)) (do (read!) (swap! last-one assoc :read-in nil))
        :else                  (swap! last-one update :read-in dec)))))

;; --- of the saves -----------------------------------------------------------------------

;; {slot Texture}, or :none if there is no picture that can be shown
(defonce ^:private of-saves (atom {}))
(defonce ^:private last-read (atom 0))           ; when that of the last one was done, in ns

(defn- picture-of
  "The picture of the save `slot`, nil for none. After each there is a pause of a frame, so they come one after the
   other and the page stays smooth."
  ^Texture [slot]
  (when (and (not (contains? @of-saves slot)) (< 12000000 (- (System/nanoTime) (long @last-read))))
    (swap! of-saves assoc slot
           (or (when-let [f (saves/picture-file slot)]
                 (try (doto (Texture. (.absolute Gdx/files (.getAbsolutePath f)) true)
                        (.setFilter Texture$TextureFilter/MipMapLinearLinear Texture$TextureFilter/Linear))
                      (catch Exception _ nil)))      ; half of one, or none at all: it goes without
               :none))
    (reset! last-read (System/nanoTime)))
  (let [t (get @of-saves slot)] (when (instance? Texture t) t)))

(defonce ^:private there-were (atom nil))        ; the saves when `let-go!` looked last

(defn- let-go!
  "Give back the pictures of saves that are gone. Never while something is drawn: a batch may still want them."
  []
  (let [saves (keeping/all-saves)]
    (when-not (identical? saves @there-were)
      (reset! there-were saves)
      (doseq [[slot t] (apply dissoc @of-saves (map :slot saves))]
        (when (instance? Texture t) (.dispose ^Texture t))
        (swap! of-saves dissoc slot)))))

(defn draw-saved!
  "Draw the picture of the save `slot` into `rect`, y up, if it has one."
  [^SpriteBatch batch [x y w h] slot]
  (when-let [t (picture-of slot)]
    (.setColor batch Color/WHITE)
    (.draw batch t (float x) (float y) (float w) (float h))))

(defn dispose! []
  (let [{:keys [^Texture screen ^FrameBuffer small ^SpriteBatch batch]} @things]
    (some-> screen .dispose) (some-> small .dispose) (some-> batch .dispose))
  (doseq [t (vals @of-saves) :when (instance? Texture t)] (.dispose ^Texture t))
  (reset! things nil)
  (reset! of-saves {})
  (reset! last-one nil))
