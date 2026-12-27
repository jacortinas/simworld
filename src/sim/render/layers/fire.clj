(ns sim.render.layers.fire
  "How fire looks (sim.fire): black ground where it was, flames in three sizes, sparks, flames on
   whoever is alight, and air that glows where it is hot enough to burn. Its light and its smoke are
   those of any light that says so (sim.light), and no business of this file.

   Flames and hot air shine by themselves, so they are drawn after night has fallen on the rest."
  (:require
   [sim.derived              :as derived]
   [sim.field                :as field]
   [sim.fire                 :as fire]
   [sim.gloom                :as gloom]
   [sim.plug                 :as plug]
   [sim.render.ahead         :as ahead]
   [sim.render.cull          :as cull]
   [sim.render.crowd         :as crowd]
   [sim.render.detail        :as detail]
   [sim.render.film          :as film]
   [sim.render.flames        :as flames]
   [sim.render.sprites       :as sprites])
  (:import
   (com.badlogic.gdx.graphics Color Texture)
   (com.badlogic.gdx.graphics.g2d SpriteBatch)
   (sim.render.crowd Person)))

(set! *warn-on-reflection* true)

;; --- what is laid over the ground and the air ---------------------------------------

(defn black
  "How black every cell is, 0 to 255, in tile order; nil if none is."
  ^bytes [{:keys [grid burnt] :as world}]
  (film/cells-of grid (map (fn [cell] [cell (fire/blackness world cell)]) (keys burnt))))

(def ^:private charred
  "Soot in patches that draw back as it gets green again, with a little ash on it."
  "float patches = 0.65 * noise(at * 1.9 + 3.7) + 0.35 * noise(at * 7.3);
   float soot = smoothstep(0.10, 0.55, w + 0.55 * (patches - 0.5));
   float ash = smoothstep(0.66, 0.90, noise(at * 5.1 + 11.0)) * smoothstep(0.35, 0.9, w);
   vec3 color = mix(vec3(0.105, 0.092, 0.088), vec3(0.36, 0.34, 0.33), 0.55 * ash);
   return vec4(color * (0.82 + 0.36 * noise(at * 11.0)), 0.90 * soot);")

(def ^:const ^:private glows-from "Degrees." 120.0)
(def ^:const ^:private glows-most 700.0)

(defn glow
  "How much the air of every cell glows, 0 to 255, in tile order; nil if none does."
  ^bytes [{:keys [heat] :as world}]
  (when heat
    (let [cells (field/cells heat)
          out   (byte-array (alength cells))
          width (long (:width heat))
          any?  (volatile! false)]
      (dotimes [i (alength cells)]
        (let [over (- (/ (aget cells i) 1000.0) (double glows-from))]
          (when (and (pos? over) (not (gloom/hidden? world [(rem i width) (quot i width)])))
            (vreset! any? true)
            (aset out i (unchecked-byte (Math/round (* 255.0 (min 1.0 (/ over (- (double glows-most) (double glows-from)))))))))))
      (when @any? out))))

(def ^:private shimmer
  "float rise = noise(vec2(at.x * 1.7, at.y * 1.1 + u_time * 1.3)) * 0.6 + noise(vec2(at.x * 4.1, at.y * 2.3 + u_time * 2.9)) * 0.4;
   return vec4(1.0, 0.30 + 0.24 * w, 0.06 + 0.10 * w, min(0.40, w * (0.34 + 0.34 * rise)));")

;; --- flames -------------------------------------------------------------------------

(defonce ^:private in-order-cache (atom nil))

(defn- in-order
  "[[cell size] ...] of all fires that can be seen, the hindmost first."
  [{:keys [fires] :as world}]
  (derived/kept in-order-cache [fires (gloom/levels world) (get-in world [:gloom :seen])]
                (fn [_] (vec (sort-by (fn [[[x y] _]] [y x]) (remove #(gloom/hidden? world (key %)) fires))))))

(defonce ^:private alight-cache (atom nil))

(defn- alight
  "Whoever is on fire, as sim.render.crowd has them."
  [world]
  (derived/of-world alight-cache world
                    (fn [_ world] (filterv (fn [^Person p] (:burning (.-e p))) (crowd/all (crowd/of world))))))

(ahead/look-at! :flames (fn [world] (in-order world) (alight world)))

(def ^:const ^:private sparks-from "Pixels to a tile from which sparks can be made out." 14.0)
(def ^:private ^Color spark-color (Color. 1.0 0.80 0.42 1.0))

(defn- draw-flames [{:keys [^SpriteBatch batch ^Texture pixel world tile-size bounds now-ms]}]
  (let [ts     (double tile-size)
        height (double (:height (:grid world)))
        flame! (fn [{:keys [x y] :as which}]
                 (sprites/draw-graphic! batch :blaze [(* ts (double x)) (* ts (- height (double y) 1.0))] tile-size which))
        fires  (filterv #(cull/in-bounds? bounds (key %)) (in-order world))]
    (doseq [[cell size] fires, f (flames/on-cell cell size now-ms)] (flame! f))
    (doseq [^Person p (alight world) :when (cull/in-bounds? bounds (:pos (.-e p)))]
      (flame! (flames/flame (.-x p) (- (.-y p) 0.1) (+ 0.35 (* 0.4 (double (:burning (.-e p))))) now-ms (.-id p))))
    (when (<= (double sparks-from) (double (:px @detail/now)))
      (let [side (* 0.055 ts)]
        (doseq [[cell size] fires, [x y alpha] (flames/sparks cell size now-ms)]
          (.setColor batch (.r spark-color) (.g spark-color) (.b spark-color) (float alpha))
          (.draw batch pixel (float (* ts (double x))) (float (* ts (- height (double y)))) (float side) (float side)))
        (.setColor batch Color/WHITE)))))

;; ------------------------------------------------------------------------------------

(plug/add! :layer (merge {:id :burnt :at :land :order 990}
                         (film/film {:cells black
                                     :look  (fn [{:keys [clock burnt]}] [(quot (long (or clock 0)) 250) (count burnt)])
                                     :paint charred})))
(plug/add! :layer {:id :flames :at :marks :order 1 :draw draw-flames})
(plug/add! :layer (merge {:id :hot-air :at :marks :order 2}
                         (film/film {:cells glow
                                     :look  #(quot (long (:clock % 0)) 20)
                                     :paint shimmer})))
(plug/add! :minimap {:id :fires :color :bad :px 3 :tiles (fn [world] (map key (in-order world)))})
