(ns groundwork.layer
  "The cells where groundwork is ordered (groundwork.groundwork), in the color of its kind, and a bar for how
   far it is where somebody has begun. Only what can be carried out is drawn, so a mark never lies on
   something nobody has seen. PURE but for `draw`."
  (:require
   [groundwork.groundwork         :as groundwork]
   [sim.plug               :as plug]
   [sim.render.cull        :as cull]
   [sim.render.layers.blueprints :as blueprints]
   [sim.render.layers.tint :as tint])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)))

(set! *warn-on-reflection* true)

(def ^:const ^:private strength 0.40)

(defn marked
  "[[color cells] ...]: the marked cells within `bounds`, by kind."
  [world bounds]
  (->> (groundwork/open-orders world)
       (filter (fn [[cell _]] (cull/in-bounds? bounds cell)))
       (group-by (comp first val))
       (sort-by key)
       (mapv (fn [[id cells]] [(:color (groundwork/kind id)) (mapv key cells)]))))

(defn begun
  "[[cell share] ...]: the marked cells within `bounds` on which some of the work is done."
  [world bounds]
  (let [open (groundwork/open-orders world)]
    (for [[[id cell] _] (:done (:groundwork world))
          :let [[ordered terrain] (get open cell)]
          :when (and (= id ordered) (cull/in-bounds? bounds cell))]
      [cell (groundwork/progress world id cell terrain)])))

(def ^:private bar-back (Color. 0.0 0.0 0.0 0.55))
(def ^:private bar-done (Color. 0.92 0.94 0.96 1.0))

(defn- draw [{:keys [world ^SpriteBatch batch tile-size bounds ^Texture pixel]}]
  (let [height (long (:height (:grid world)))
        ts     (long tile-size)
        bar!   (fn [^Color color [x y w h]]
                 (.setColor batch color)
                 (.draw batch pixel (float x) (float y) (float w) (float h)))]
    (doseq [[[r g b] cells] (marked world bounds)]
      (tint/cells! batch pixel (Color. (float r) (float g) (float b) (float strength)) cells bounds ts height))
    (doseq [[[x y] share] (begun world bounds)
            :let [[back done] (blueprints/progress-bar-rects (* (long x) ts) (* ts (tint/bottom y height)) ts ts share)]]
      (bar! bar-back back)
      (bar! bar-done done))
    (.setColor batch Color/WHITE)))

(plug/add! :layer {:id :groundwork :at :ground :draw draw})
