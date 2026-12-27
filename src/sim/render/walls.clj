(ns sim.render.walls
  "Which cells a wall joins to: built walls and doors, and the mountain itself. A
   derived set, memoized on the building index and grid identities like
   sim.pathgrid."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.tile   :as tile]
   [sim.render.graphic :as graphic]))

(set! *warn-on-reflection* true)

(defn joins?
  "Does this graphic pick its cell by its neighbours?"
  [graphic-id]
  (= :links (:pick (defs/graphic graphic-id))))

(defn cells
  "Pure: the set of cells holding a built wall or door."
  [world]
  (into #{}
        (comp (filter #(and (entity/built? %) (or (:portal? %) (joins? (:graphic %)))))
              (mapcat entity/footprint))
        (entity/buildings world)))

(defonce ^:private cache (atom nil))

(defn built
  "`cells`, the same object as long as no building came or went."
  [world]
  (let [k (get-in world [:kinds :building])
        c @cache]
    (if (and c (identical? k (:key c)))
      (:cells c)
      (:cells (reset! cache {:key k :cells (cells world)})))))

(defn- solid-ground?
  "Does terrain `t` stand up like a wall: mountain, or wall terrain?"
  [t]
  (or (tile/opaque? t) (joins? (:graphic (defs/terrain t)))))

(defn ground-links
  "The joined-cell index of the TERRAIN at (x, y): solid joins solid, and runs on past
   the edge of the map. Reads only the grid, so it can be baked with it."
  [grid x y]
  (graphic/links (fn [nx ny]
                   (if-let [t (tile/tile-at grid nx ny)]
                     (solid-ground? t)
                     true))
                 x y))

(defn links
  "The joined-cell index (sim.render.graphic/links) of the wall at (x, y)."
  [world x y]
  (let [walls (built world) grid (:grid world)]
    (graphic/links (fn [nx ny]
                     (or (contains? walls [nx ny])
                         (when-let [t (tile/tile-at grid nx ny)]
                           (solid-ground? t))))
                   x y)))
