(ns sim.burning-ground
  "What the tests of fire share: a bare plot with rooms on it, and time that passes for the
   elements alone."
  (:require
   [sim.entity  :as entity]
   [sim.field   :as field]
   [fire.fire    :as fire]
   [sim.heat    :as heat]
   [sim.roof    :as roof]
   [sim.weather :as weather]
   [fire.wet     :as wet]
   [sim.world   :as world]))

(def hour 1250)

(defn plot
  "`side` by `side` cells of `ground`, all as warm as it is `outside`."
  [side ground outside & [seed]]
  (let [w (world/initial-world {:width side :height side})]
    (-> w
        (assoc-in [:grid :tiles] (vec (repeat (* side side) ground)))
        (assoc :rng-seed (or seed 1)
               :ground-seed (or seed 1)
               ::outside outside
               :heat (field/field side side (int-array (* side side) (int (* 1000 outside))))))))

(defn stack
  "`w` with a full stack of `what` on each of `cells`."
  [w what & cells]
  (reduce #(entity/add-entity %1 (entity/make-item what %2 75)) w cells))

(defn room
  "`w` with a room of `side` by `side` cells, the first at [x y], under a roof of its own. In the
   middle of its upper wall is a door, `open?` or shut."
  [w [x y] side wall & {:keys [open? door?] :or {door? true}}]
  (let [last-x (+ x side) last-y (+ y side)
        door   [(+ x (quot side 2)) (dec y)]
        all    (for [cy (range (dec y) (inc last-y)) cx (range (dec x) (inc last-x))] [cx cy])]
    (as-> w w
      (reduce (fn [w [cx cy]] (roof/set-roof-in w cx cy :thin)) w all)
      (reduce (fn [w [cx cy :as cell]]
                (cond
                  (and door? (= door cell))
                  (entity/add-entity w (assoc (entity/make-door cell) :open (if open? 19 0)))
                  (or (< cx x) (< cy y) (= cx last-x) (= cy last-y))
                  (entity/add-entity w (entity/make-built wall cell))
                  :else w))
              w all))))

(defn light
  "`w` with a fire of `size` on each of `cells`."
  [w size & cells]
  (reduce #(assoc-in %1 [:fires %2] size) w cells))

(defn tick [w]
  (reduce (fn [w system] (system w nil))
          (-> w (update :clock inc) (assoc :events []))
          [heat/heat-system wet/wet-system fire/fire-system]))

(defn with-steady-weather
  "A fixture: outside it is always as warm as `plot` was told. Once for all worlds of a file,
   as they may burn side by side on several threads."
  [run]
  (with-redefs [weather/degrees (fn ^double [w] (double (::outside w)))]
    (run)))

(defn after
  "`w` after `hours` in which only the elements are at work."
  [w hours]
  (nth (iterate tick w) (long (* hours hour))))

(defn mean [w cells]
  (/ (reduce + (map #(heat/degrees w %) cells)) (count cells)))

(defn cells [[x y] side]
  (for [cy (range y (+ y side)) cx (range x (+ x side))] [cx cy]))
