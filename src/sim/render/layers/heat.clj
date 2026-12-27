(ns sim.render.layers.heat
  "How warm it is (sim.heat), laid over the map: for the player, who sees which room holds its
   warmth, where it gets out, and where one could sleep. Blue is cold and orange is warm; where it
   is just right there is hardly any color, and it is always thin enough to see people through.
   Rock has none, and what nobody has seen looks like rock, or the overlay would show the caves.

   One quad, and a small picture of the map with one pixel a cell, painted anew every so many
   ticks. `picture` is pure and tested; the drawing is not."
  (:require
   [sim.field    :as field]
   [sim.gloom    :as gloom]
   [sim.heat     :as heat]
   [sim.plug     :as plug]
   [sim.tile     :as tile]
   [sim.ui-state :as ui])
  (:import
   (com.badlogic.gdx.graphics Color Pixmap Pixmap$Format Texture Texture$TextureFilter)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks from one picture to the next." 50)

(def ^:private ramp
  "[degrees [red green blue alpha]], coldest first."
  [[-20 [26  44 130 165]]
   [ -2 [44 112 208 135]]
   [  8 [130 186 226 100]]
   [ 14 [226 226 206  60]]
   [ 20 [246 200 110 110]]
   [ 28 [240 128  40 175]]
   [ 45 [198  36  28 205]]])

(def ^:const ^:private lowest -30)
(def ^:const ^:private highest 60)

(defn- color
  "The color of `degrees`, as RGBA in one int."
  [degrees]
  (let [t             (max (double (ffirst ramp)) (min (double (first (peek ramp))) (double degrees)))
        [[a from] [b to]] (first (filter (fn [[_ [b]]] (<= t (double b))) (partition 2 1 ramp)))
        part          (/ (- t (double a)) (- (double b) (double a)))]
    (unchecked-int (reduce (fn [^long all [x y]]
                             (bit-or (bit-shift-left all 8)
                                     (Math/round (+ (double x) (* part (- (double y) (double x)))))))
                           0 (map vector from to)))))

(def ^:private ^"[I" colors
  "One for every half degree from the lowest on."
  (int-array (map #(color (/ (double %) 2.0)) (range (* 2 lowest) (inc (* 2 highest))))))

(defn picture
  "The color of every cell, in tile order; 0, which is none, for rock and for what nobody knows."
  ^ints [world]
  (let [{:keys [tiles width]} (:grid world)
        ^ints now (field/cells (heat/of-world world))
        width     (long width)
        out       (int-array (alength now))
        most      (dec (alength colors))]
    (dotimes [i (alength now)]
      (when-not (or (tile/holds-roof? (nth tiles i))
                    (gloom/hidden? world [(rem i width) (quot i width)]))
        (aset out i (aget colors (max 0 (min most (- (Math/round (/ (aget now i) 500.0)) (* 2 lowest))))))))
    out))

;; ---------------------------------------------------------------------------

(defonce ^:private painted (atom nil))   ; {:look :grid :texture}

(defn- texture ^Texture [{:keys [width height]} ^ints colors]
  (let [pix (Pixmap. (int width) (int height) Pixmap$Format/RGBA8888)]
    (.put (.asIntBuffer (.order (.getPixels pix) java.nio.ByteOrder/BIG_ENDIAN)) colors)
    (let [t (Texture. pix)]
      ;; sharp cells, or the warmth of a room would seem to run through its walls
      (.setFilter t Texture$TextureFilter/Linear Texture$TextureFilter/Nearest)
      (.dispose pix)
      t)))

(defn- dispose! []
  (some-> ^Texture (:texture @painted) .dispose)
  (reset! painted nil))

(defn- texture-of ^Texture [{:keys [grid clock] :as world}]
  (let [look (quot (long (or clock 0)) (long every))
        now  @painted]
    (when-not (and now (= look (:look now)) (identical? grid (:grid now)))
      (dispose!)
      (reset! painted {:look look :grid grid :texture (texture grid (picture world))}))
    (:texture @painted)))

(defn- draw [{:keys [world ^SpriteBatch batch tile-size]}]
  (when (ui/heat-view?)
    (let [{:keys [width height]} (:grid world)
          ts (double tile-size)]
      (.setColor batch Color/WHITE)
      (.draw batch (texture-of world)
             (float 0.0) (float 0.0) (float (* ts (double width))) (float (* ts (double height)))))))

(plug/add! :layer {:id :heat :at :marks :draw draw :dispose! dispose!})
