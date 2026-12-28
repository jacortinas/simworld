(ns sim.record.camp
  "Worlds to try the record in, and what was written in them."
  (:require
   [clojure.test   :refer [is]]
   [sim.entity     :as entity]
   [sim.events     :as events]
   [sim.field      :as field]
   [sim.simulation :as simulation]
   [sim.world      :as world]))

(defn camp
  "A meadow with these things and people on it, whose ids are 1, 2, 3... Nobody tells a story there."
  [& entities]
  (reduce entity/add-entity
          (assoc (world/initial-world {:width 40 :height 20 :seed 3}) :clock 1000 :storyteller {:def :nobody})
          entities))

(defn pawn [name x & {:as more}]
  (merge (dissoc (entity/make-pawn name [x 5]) :traits) {:age 30 :needs {:food 1.0 :rest 1.0 :recreation 1.0}} more))

(defn ticks [w n] (nth (iterate simulation/tick w) n))
(defn hear [w type extras] (events/handle w (events/event type extras)))

(defn written
  "The facts of `kind` in `w`, without what is the same for all."
  [w kind]
  (into [] (comp (filter #(= kind (:kind %))) (map #(dissoc % :id :kind :at :last)))
        (vals (:facts (:record w)))))

(defn everywhere "`w` with every cell `degrees` warm." [w degrees]
  (let [{:keys [width height]} (:grid w)]
    (assoc w :heat (field/field width height (int-array (* width height) (int (* 1000 (long degrees))))))))

(defn the "The one fact of `kind`." [w kind]
  (let [found (filter #(= kind (:kind %)) (vals (:facts (:record w))))]
    (is (= 1 (count found)) (str kind))
    (first found)))
