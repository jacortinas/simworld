(ns sim.render.layers.traffic
  "Where our people walk (sim.traffic), laid over the map: for the player, who sees what is
   worth a road, a door or a lamp, and what is a detour; and for whoever builds something that
   asks for places.

   Two views (ui/traffic-view), one button (sim.ui.overlay-toggles):
     :people   every step, strolls as well: where they are
     :ways     only the steps that lead somewhere: how they get there
   The land goes dark and the steps shine on it, from a dull red to a pale yellow, each shade
   lighter than the last. It goes by doublings, for the busiest cell sees a hundred times what a
   way to the wood does, and the player ought to see both. The brightest is the busiest cell on
   the map, unless even that one is quiet. The closer one looks, the thinner it all gets.

   One quad, and a small picture of the map with one pixel a cell, painted anew every so many
   ticks. `picture` is pure and tested; the drawing is not."
  (:require
   [sim.pathgrid :as pathgrid]
   [sim.plug     :as plug]
   [sim.traffic  :as traffic]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks from one picture to the next." 250)

(def ^:const ^:private least "Fewer steps a day than this do not show." 0.5)
(def ^:const ^:private quiet "So many steps a day are the full shade where no cell sees more." 32.0)

(defn level
  "How bright a cell with `steps` a day is where the busiest has `most`: 0 for hardly any, to 1."
  ^double [^double steps ^double most]
  (if (< steps least)
    0.0
    (min 1.0 (/ (Math/log (/ steps (* 0.5 least)))
                (Math/log (/ (max most quiet) (* 0.5 least)))))))

(def ^:private ramp
  "[level [red green blue alpha]]: 0 is the darkened land."
  [[0.00 [8 8 18 115]]
   [0.25 [120 28 60 170]]
   [0.50 [205 62 48 200]]
   [0.75 [248 142 40 220]]
   [1.00 [255 240 165 235]]])

(defn- shade
  "The color of `level`, as RGBA in one int."
  [^double level]
  (let [[[a from] [b to]] (or (first (filter (fn [[_ [b]]] (<= level (double b))) (partition 2 1 ramp)))
                              (take-last 2 ramp))
        part  (/ (- level (double a)) (- (double b) (double a)))
        parts (mapv (fn [x y] (Math/round (+ (double x) (* part (- (double y) (double x)))))) from to)]
    (unchecked-int (reduce (fn [^long all ^long c] (bit-or (bit-shift-left all 8) c)) 0 parts))))

(def ^:private ^"[I" shades (int-array (map #(shade (/ (double %) 255.0)) (range 256))))

(defn picture
  "The color of every cell for `view`, in tile order."
  ^ints [world view]
  (let [{:keys [all work]} (traffic/heat world)
        ^doubles steps (if (= :ways view) work all)
        most (areduce steps i most 0.0 (max most (aget steps i)))
        out  (int-array (alength steps))]
    (dotimes [i (alength steps)]
      (aset out i (aget shades (Math/round (* 255.0 (level (aget steps i) most))))))
    out))

(defn opacity
  "How much of the colors is left at `zoom` (bigger is farther away). From close by one wants to
   see the people and the goods under it, and a cell is large enough to be told by a thin color."
  ^double [^double zoom]
  (+ 0.5 (* 0.5 (max 0.0 (min 1.0 (/ (- zoom 1.0) 2.0))))))

;; ---------------------------------------------------------------------------

(defonce ^:private painted (atom nil))   ; {:view :look :grid :texture}

(defn- texture ^Texture [{:keys [width height]} ^ints colors]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)]
    (.put (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN)) colors)
    (let [t (Texture. pix)]
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Linear)
      (.dispose pix)
      t)))

(defn- dispose! []
  (some-> ^Texture (:texture @painted) .dispose)
  (reset! painted nil))

(defn- texture-of ^Texture [{:keys [grid clock] :as world} view]
  (let [look (quot (long (or clock 0)) (long every))
        now  @painted]
    (when-not (and (= view (:view now)) (= look (:look now)) (identical? grid (:grid now)))
      (dispose!)
      (reset! painted {:view view :look look :grid grid :texture (texture grid (picture world view))}))
    (:texture @painted)))

(defn- draw [{:keys [world ^SpriteBatch batch tile-size]}]
  (when-let [view (ui/traffic-view)]
    (let [{:keys [width height]} (:grid world)
          ts (double tile-size)]
      (.setColor batch 1.0 1.0 1.0 (float (opacity (:zoom (ui/camera)))))
      (.draw batch (texture-of world view)
             (float 0.0) (float 0.0) (float (* ts (double width))) (float (* ts (double height))))
      (.setColor batch Color/WHITE))))

(defn- note
  "What the color of a cell stands for, for the hover panel, as long as the overlay is there."
  [world [x y :as cell]]
  (when-let [view (ui/traffic-view)]
    (when (pathgrid/passable? (pathgrid/for-world world) x y)
      (let [ways? (= :ways view)
            steps (if ways? (traffic/steps world cell :work) (traffic/steps world cell))]
        (if (< steps (double least))
          "Hardly anybody walks here"
          (str (max 1 (Math/round steps)) (if (< steps 1.5) " step" " steps") " a day"
               (when ways? " on errands")))))))

(plug/add! :layer {:id :traffic :at :marks :draw draw :dispose! dispose!})
(plug/add! :tile-note {:id :traffic :note note})
