(ns sim.ui.letter-dialog
  "The letter dialog: a centered panel showing the open letter's title, body
   and verbs (Jump to / Dismiss / Close). MODAL over the world: while a letter
   is open, every click is consumed here, so reading mail can never issue a
   stray move order. Clicking outside the panel closes it (the cheap escape).

   Which letter is open is view state (ui/open-letter); Dismiss is the world
   write and goes through command/dismiss-letter! (the bridge). Jump-to reuses
   alert-stack/jump-target: a letter's target is any entity with a :pos, and
   the tile->world-pixel Y-flip should exist in exactly one tested place.

   Pure geometry (dialog-rect, button-rects, hit-button) headless-tested; draw
   is the dumb GL edge."
  (:require
   [sim.letters        :as letters]
   [sim.command        :as command]
   [sim.ui-state       :as ui]
   [sim.ui.alert-stack :as alert-stack]
   [sim.ui.panel       :as panel]
   [sim.world          :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)
   (com.badlogic.gdx.utils Align)))

(set! *warn-on-reflection* true)

(def ^:const ^:private dialog-w 380)
(def ^:const ^:private dialog-h 200)
(def ^:const ^:private btn-w 92)
(def ^:const ^:private btn-h 24)

(defn dialog-rect
  "Pure: the centered [x y w h] of the dialog on a `vw` x `vh` viewport."
  [vw vh]
  [(quot (- (long vw) dialog-w) 2)
   (quot (- (long vh) dialog-h) 2)
   dialog-w dialog-h])

(defn button-rects
  "Pure: {:close r :dismiss r :jump r} along the dialog's bottom inner edge,
   right to left in that order (:jump present only when `jump?`). Y-up coords."
  [[x y w _h] jump?]
  (let [pad  (long panel/ipad)
        by   (+ (long y) pad 1)
        bx   (fn [i] (- (+ (long x) (long w)) (* (inc (long i)) (+ (long btn-w) pad))))
        base {:close   [(bx 0) by btn-w btn-h]
              :dismiss [(bx 1) by btn-w btn-h]}]
    (if jump?
      (assoc base :jump [(bx 2) by btn-w btn-h])
      base)))

(defn- inside?
  "Point (ux,uy) (Y-up) within rect?"
  [[x y w h] ux uy]
  (and (<= (double x) (double ux) (+ (double x) (double w)))
       (<= (double y) (double uy) (+ (double y) (double h)))))

(defn hit-button
  "Pure: the button keyword under Y-up point (ux,uy), or nil."
  [rects ux uy]
  (some (fn [[k r]] (when (inside? r ux uy) k)) rects))

(defn- jump-target-of
  "The [wx wy] camera target for `letter`'s first placed target entity, or nil."
  [world letter tile-size]
  (some #(alert-stack/jump-target world % tile-size) (:targets letter)))

(defn draw
  "Render the dialog when a letter is open. `font` titles and buttons,
   `font-small` the body. No-op when no letter is open or the open id has
   left the feed (capped or dismissed elsewhere)."
  [^SpriteBatch batch ^BitmapFont font ^BitmapFont font-small ^Texture pixel world tile-size]
  (when-let [l (some->> (ui/open-letter) (letters/by-id world))]
    (let [vw   (.getWidth Gdx/graphics)
          vh   (.getHeight Gdx/graphics)
          rect (dialog-rect vw vh)
          [cx cy cw ch] (panel/content-rect rect true)
          jump? (some? (jump-target-of world l tile-size))
          btns (button-rects rect jump?)]
      (panel/draw! batch pixel rect {:title (letters/title l) :font font})
      ;; body, wrapped to the content width, hanging from under the title strip
      (.setColor font-small panel/text)
      (.draw font-small batch ^String (letters/body l)
             (float cx) (float (- (+ (double cy) (double ch)) 2.0))
             (float cw) Align/left true)
      (doseq [[k [_ _ _ _ :as r]] btns]
        (panel/button! batch font pixel r
                       (case k :jump "Jump to" :dismiss "Dismiss" "Close")
                       (if (= k :jump) :strong nil))))))

(defn click!
  "Offer screen click (sx,sy) to the dialog. Consumes EVERY click while a
   letter is open (modal): buttons act, elsewhere-in-panel is swallowed,
   outside closes. Returns true if consumed, nil when no letter is open."
  [sx sy tile-size]
  (when-let [id (ui/open-letter)]
    (let [w  @world/world
          l  (letters/by-id w id)
          vw (.getWidth Gdx/graphics)
          vh (.getHeight Gdx/graphics)
          ux (double sx)
          uy (- (double vh) (double sy))]          ; touch is Y-down; flip once
      (if (nil? l)
        (do (ui/set-open-letter! nil) true)         ; stale id: just close
        (let [rect  (dialog-rect vw vh)
              tgt   (jump-target-of w l tile-size)
              btns  (button-rects rect (some? tgt))]
          (case (hit-button btns ux uy)
            :jump    (do (when-let [[wx wy] tgt] (ui/center-camera! wx wy))
                         (ui/set-open-letter! nil))
            :dismiss (command/dismiss-letter! id)
            :close   (ui/set-open-letter! nil)
            (when-not (inside? rect ux uy)
              (ui/set-open-letter! nil)))           ; outside: close
          true)))))
