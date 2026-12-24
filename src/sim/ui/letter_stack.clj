(ns sim.ui.letter-stack
  "Right-edge letter stack: one envelope-tinted pill per pending letter
   (sim.letters), NEWEST AT THE BOTTOM, stacking upward from mid-edge, the
   RimWorld placement. The dumb GL interpreter over the pure letter feed, the
   alert-stack split exactly.

   The stack sits BELOW the alert corner (alerts grow downward from the
   top-right column; letters grow upward from the 35%-height baseline), so the
   whole right edge reads as one nervous system: standing problems on top,
   history awaiting acknowledgement beneath. Letters that would run into the alerts are
   folded into one pill, the topmost: \"4 older letters\".

   A click opens the letter dialog (pure view state, ui/set-open-letter!);
   dismissal is a DIALOG verb, because right-click never reaches the UI hook
   (sim.input routes it to move orders/tool exit)."
  (:require
   [sim.alerts    :as alerts]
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

(def ^:const ^:private entry-w layout/pill-w)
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
   first), so (nth letters index) is the pill's letter.

   The stack ends below the `alerts` pills of the alert stack. When the letters do not all
   fit, the topmost pill stands for its own letter and every older one: it has :folded,
   how many that is."
  [vw vh n alerts]
  (let [n     (long n)
        step  (+ (long entry-h) (long layout/gap))
        x     (- (double vw) (double layout/pad) (double entry-w))
        y0    (* (double vh) (double baseline-frac))
        [_ y] (layout/slot :top-right :alerts vw vh entry-w entry-h)
        top   (- (double y) (* (double alerts) step))          ; the highest a pill may sit
        room  (max 1 (inc (long (Math/floor (/ (- top y0) step)))))
        fold  (if (> n room) (inc (- n room)) 0)]
    (mapv (fn [i]
            (let [i (long i)]
              (cond-> {:index i
                       :rect  [x (+ y0 (* (- n 1 i) step)) entry-w entry-h]}
                (= i (dec fold)) (assoc :folded fold))))
          (range (max 0 (dec fold)) n))))

(defn opens
  "Pure: the letter of `ls` that a click on `pill` (of `stack-rects`) opens. The folded pill
   stands for many: it opens one that will not wait, if there is any, else the newest."
  [ls {:keys [index folded]}]
  (or (when folded
        (first (filter :expires (take folded ls))))
      (nth ls index)))

(defn- rects-for
  "`stack-rects` for the letters `ls` of `world` in the live window."
  [world ls]
  (stack-rects (.getWidth Gdx/graphics) (.getHeight Gdx/graphics)
               (count ls) (count (alerts/alerts world))))

(defn- draw-entry!
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel env ^String text [x y w h]]
  (panel/draw! batch pixel [x y w h] {:fill (panel/envelope-wash env)})
  (.setColor batch (panel/envelope-color env))
  (.draw batch pixel (float x) (float y) (float accent-w) (float h))
  (.setColor batch Color/WHITE)
  (.setColor font panel/label)
  (let [cap (.getCapHeight font)]
    (.draw font batch text
           (float (+ (double x) accent-w 5.0))
           (float (+ (double y) (/ (+ (double h) cap) 2.0))))))

(defn draw
  "Draw the letter stack for `world`. No-op when the feed is empty."
  [^SpriteBatch batch ^BitmapFont font ^Texture pixel world]
  (let [ls (letters/letters world)]
    (when (seq ls)
      (let [rects (rects-for world ls)]
        (doseq [{:keys [index rect folded]} rects
                :let [letter (nth ls index)]]
          (if folded
            (draw-entry! batch font pixel :neutral (str folded " older letters") rect)
            (draw-entry! batch font pixel (letters/envelope letter)
                         (letters/heading world letter) rect)))
        (screens/hover-cursor! (mapv :rect rects))))))

(defn click!
  "Offer screen click (sx,sy) to the stack. A hit opens that letter in the
   dialog and consumes the click (see `opens`); the folded pill shrinks as its letters are
   dealt with. Returns true if consumed."
  [sx sy]
  (let [w  @world/world
        ls (letters/letters w)]
    (when (seq ls)
      (let [pills (rects-for w ls)]
        (when-let [i (panel/hit-index pills (.getHeight Gdx/graphics) sx sy)]
          (ui/set-open-letter! (:id (opens ls (first (filter #(= i (:index %)) pills)))))
          true)))))
