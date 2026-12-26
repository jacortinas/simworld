(ns sim.ui.crash-notice
  "The panel that says why time stands still when a tick has crashed (sim.clock/crash): what
   went wrong, and where the colony as it was just before is kept. It stays for as long as
   the clock is down, near the top, so that the colony can still be looked at.

   `text` and `rect` are pure and headless-tested; draw and click! are the GL edge."
  (:require
   [sim.ui.panel :as panel])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)
   (com.badlogic.gdx.utils Align)))

(set! *warn-on-reflection* true)

(def ^:const ^:private notice-w 456)
(def ^:const ^:private notice-h 170)      ; the longest error, and a long name for the file
(def ^:const ^:private from-top 110)      ; clear of the colonist bar
(def ^:const ^:private longest-error 160)

(defn rect
  "Pure: [x y w h] on a `vw` x `vh` viewport."
  [vw vh]
  [(quot (- (long vw) notice-w) 2) (- (long vh) from-top notice-h) notice-w notice-h])

(defn text
  "Pure: what it says of `crash`."
  ^String [{:keys [tick error file]}]
  (let [error (str error)]
    (str "Something went wrong after tick " tick ", and time cannot go on.\n"
         (if file
           (str "The colony as it was just before is saved in " file ".")
           "The colony could not be saved.")
         "\n\n"
         (if (> (count error) longest-error)
           (str (subs error 0 longest-error) "...")
           error))))

(defn draw
  "Draw the notice for `crash`; nothing when it is nil."
  [^SpriteBatch batch ^BitmapFont font ^BitmapFont font-small ^Texture pixel crash]
  (when crash
    (let [r           (rect (.getWidth Gdx/graphics) (.getHeight Gdx/graphics))
          [x y w h]   (panel/content-rect r true)]
      (panel/draw! batch pixel r {:title "The game has stopped" :font font})
      (.setColor font-small panel/text)
      (.draw font-small batch (text crash)
             (float x) (float (- (+ (double y) (double h)) 2.0)) (float w) Align/left true))))

(defn click!
  "True if screen click (sx,sy) is on the notice, which keeps it from the world below."
  [sx sy crash]
  (when crash
    (let [vh (.getHeight Gdx/graphics)]
      (some? (panel/hit-index [{:index 0 :rect (rect (.getWidth Gdx/graphics) vh)}] vh sx sy)))))
