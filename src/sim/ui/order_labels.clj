(ns sim.ui.order-labels
  "What is written on the map while the player gives an order: the names under the pale figures of a line,
   and a word at the mouse when nobody can do as told. Drawn like the names under people
   (sim.ui.pawn-labels), with the camera of the interface."
  (:require
   [sim.render.layers.line-up :as line-up]
   [sim.render.names          :as names]
   [sim.ui-state              :as ui]
   [sim.ui.panel              :as panel]
   [sim.ui.pawn-labels        :as pawn-labels]
   [sim.ui.size               :as size])
  (:import
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (sim.render.names Plate)))

(set! *warn-on-reflection* true)

(defn plates
  "The plates of the names under the line being drawn, without those that would cover another."
  [world camera [vw vh] tile-size]
  (let [called (names/of world)
        ts     (double tile-size)]
    (names/choose
     (for [[pawn cell] (line-up/planned world)
           :let [[wx wy] (line-up/corner world cell ts)
                 [x y]   (size/over-map (pawn-labels/world->screen camera vw vh (+ (double wx) (* 0.5 ts)) wy))]]
       (names/plate pawn (:id pawn) (called (:id pawn)) x y nil))
     #{})))

(def ^:const ^:private word-ms "How long a word at the mouse is to be read." 2500)

(defonce ^:private said (atom nil))     ; {:word :ms}, the last one and when it was first shown

(defn- word-now
  "What there is to be read at the mouse, or nil."
  []
  (when-let [word (ui/word)]
    (let [now (System/currentTimeMillis)]
      (when-not (identical? word (:word @said)) (reset! said {:word word :ms now}))
      (when (<= (- now (long (:ms @said))) (long word-ms)) word))))

(defn word-plate
  "The plate of `word`, {:says :at}, or nil. It lies right under the point."
  [word world camera [vw vh] tile-size]
  (when-let [{:keys [says at]} word]
    (let [ts    (double tile-size)
          [x y] at
          [sx sy] (size/over-map (pawn-labels/world->screen camera vw vh (* (double x) ts)
                                                            (* (- (double (:height (:grid world))) (double y)) ts)))]
      (names/plate nil -1 says sx (- (double sy) 12.0) nil))))

(defn draw [^SpriteBatch batch world tile-size]
  (let [camera (ui/camera) window (size/window)
        plate! (fn [^Plate p how]
                 (panel/name-plate! batch (.-text p) [(.-x p) (.-y p) (.-w p) names/plate-h] names/beside
                                    (assoc how :much 1.0)))]
    (run! #(plate! % {:fill :pick :ink :onpick}) (plates world camera window tile-size))
    (some-> (word-plate (word-now) world camera window tile-size) (plate! {:fill :veil :ink :warn}))))
