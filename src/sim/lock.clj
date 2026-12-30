(ns sim.lock
  "What the colony cannot build or sow yet, and what has to come first. The core knows of nothing of that kind: whoever
   does says so at the point :lock. If nobody does, everything can be had from the start."
  (:require
   [sim.plug :as plug]))

(set! *warn-on-reflection* true)

(defn by
  "The id of what has to come before `thing`, a def id, can be built or sown, or nil when nothing stands in the way."
  [world thing]
  (some (fn [{:keys [by]}] (by world thing)) (plug/entries :lock)))

(defn label
  "What that is called."
  [id]
  (some (fn [{:keys [label]}] (label id)) (plug/entries :lock)))
