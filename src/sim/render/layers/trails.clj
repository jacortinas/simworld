(ns sim.render.layers.trails
  "Worn grass (sim.trails), drawn over the baked ground and under everything else. It is a
   film (sim.render.film): baked into the ground, every footstep would have to be painted again.

   A faint thing on purpose, for the player should want to build something better. The grass
   goes thin in patches, which grow together where more people walk, and the earth between them
   is never drawn at its full color.

   WHERE THERE IS GRASS the baked ground itself says: it is greener than it is red or blue. So
   the earth, stone or water that creeps over the edge of a cell keeps its own look."
  (:require
   [sim.plug        :as plug]
   [sim.render.film :as film]
   [sim.trails      :as trails]))

(set! *warn-on-reflection* true)

(def ^:const ^:private every "Ticks from one look at the trails to the next: they change slowly." 250)

(defn wear
  "How worn every cell is, 0 to 255, in tile order; nil if none is."
  ^bytes [{:keys [grid] :as world}]
  (film/cells-of grid (map (fn [cell] [cell (trails/worn world cell)]) (keys (:trails world)))))

(def ^:private paint
  "float grass = smoothstep(0.01, 0.06, ground.g - max(ground.r, ground.b));
   float patches = 0.6 * noise(at * 2.3 + 7.1) + 0.4 * noise(at * 6.1);
   float bare = smoothstep(0.08, 0.80, w + 0.45 * (patches - 0.5));
   return vec4(0.53, 0.47, 0.32, 0.55 * grass * bare * smoothstep(0.0, 0.15, w));")

(plug/add! :layer (merge {:id :trails :at :land}
                         (film/film {:cells wear
                                     :look  #(quot (long (:clock % 0)) (long every))
                                     :paint paint})))
