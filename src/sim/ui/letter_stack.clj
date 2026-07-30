(ns sim.ui.letter-stack
  "Right-edge letter stack: one envelope-tinted pill per pending letter
   (sim.letters), NEWEST AT THE BOTTOM, stacking upward from mid-edge, the
   RimWorld placement. The dumb GL interpreter over the pure letter feed, the
   alert-stack split exactly.

   The stack sits BELOW the alert corner (alerts grow downward from the
   top-right column; letters grow upward from the 35%-height baseline), so the
   whole right edge reads as one nervous system: standing problems on top,
   history awaiting acknowledgement beneath.

   A click opens the letter dialog (pure view state, ui/set-open-letter!);
   dismissal is a DIALOG verb, because right-click never reaches the UI hook
   (sim.input routes it to move orders/tool exit)."
  (:require
   [sim.letters   :as letters]
   [sim.screens   :as screens]
   [sim.ui-state  :as ui]
   [sim.ui.layout :as layout]
   [sim.ui.panel  :as panel]
   [sim.world     :as world])
  (:import
   (com.badlogic.gdx Gdx)
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch BitmapFont)))

(set! *warn-on-reflection* true)

(def ^:const ^:private entry-w 190)   ; matches the alert pill, one visual language
(def ^:const ^:private entry-h 22)
(def ^:const ^:private accent-w 3)

(def ^:const baseline-frac
  "The newest pill's bottom edge sits at this fraction of the viewport height,
   clear of the bottom-right cluster below and (in any sane count) the alert
   stack above."
  0.35)

(defn stack-rects
  "Pure: [{:index i :rect [x y w h]} ...] for `n` letters, right-aligned,
   NEWEST (highest index) at the bottom on the baseline, older pills pushed
   upward. UI-cam coords (Y-up); :index matches the letters vector (oldest
   first), so (nth letters index) is the pill's letter."
  [vw vh n]
  (let [x    (- (double vw) (double layout/pad) (double entry-w))
        y0   (* (double vh) (double baseline-frac))
        step (+ (long entry-h) (long layout/gap))]
    (mapv (fn [i] {:index i
                   :rect  [x (+ y0 (* (- (long n) 1 (long i)) step)) entry-w entry-h]})
          (range n))))

(defn- draw-entry!
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel letter [x y w h]]
  (let [env (letters/envelope letter)]
    (panel/draw! batch pixel [x y w h] {:fill (panel/envelope-wash env)})
    (.setColor batch (panel/envelope-color env))
    (.draw batch pixel (float x) (float y) (float accent-w) (float h))
    (.setColor batch Color/WHITE)
    (.setColor font panel/label)
    (let [cap (.getCapHeight font)]
      (.draw font batch (letters/title letter)
             (float (+ (double x) accent-w 5.0))
             (float (+ (double y) (/ (+ (double h) cap) 2.0)))))))

(defn draw
  "Draw the letter stack for `world`. No-op when the feed is empty."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (let [ls (letters/letters world)]
    (when (seq ls)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (stack-rects vw vh (count ls))]
        (doseq [{:keys [index rect]} rects]
          (draw-entry! batch font pixel (nth ls index) rect))
        (screens/hover-cursor! (mapv :rect rects))))))

(defn click!
  "Offer screen click (sx,sy) to the stack. A hit opens that letter in the
   dialog and consumes the click. Returns true if consumed."
  [sx sy]
  (let [ls (letters/letters @world/world)]
    (when (seq ls)
      (let [vw    (.getWidth Gdx/graphics)
            vh    (.getHeight Gdx/graphics)
            rects (stack-rects vw vh (count ls))]
        (when-let [i (panel/hit-index rects vh sx sy)]
          (ui/set-open-letter! (:id (nth ls i)))
          true)))))
