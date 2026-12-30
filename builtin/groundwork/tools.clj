(ns groundwork.tools
  "The tools for groundwork (groundwork.groundwork), one for each kind there is in the content: drag over the map to
   order it wherever it can be done, with Shift to take the order back."
  (:require
   [sim.defs       :as defs]
   [groundwork.groundwork :as groundwork]
   [sim.plug       :as plug]
   [sim.world      :as world]
   [sim.zone       :as zone]))

(set! *warn-on-reflection* true)

(defn- order!
  "Order groundwork `id` in the rectangle from `start` to `current`, or take it back there."
  [id start current erase?]
  (swap! world/world (if erase? groundwork/unmark groundwork/mark) id (zone/cells-in-rect start current))
  nil)

(defn- tool [id]
  (when-let [kind (groundwork/kind id)]
    (assoc (select-keys kind [:in :order :label :icon :about])
           :id        id
           :drag?     true
           :on-commit (partial order! id))))

;; By what there is each time, as a mod may bring another kind.
(plug/add! :tools {:id :groundwork :tool tool :ids #(defs/ids :groundwork)})
