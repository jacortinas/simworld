(ns sim.moment
  "What others have to hear of in the very moment it happens. An event (sim.events) is heard in the next tick, which is
   soon enough for nearly everything: use one if you can.

   DEEDS (point :deed) are what somebody of the colony does or suffers that may count for something. Who sees one done
   says so here, and whoever makes something of it plugs in at :deed-done."
  (:require
   [sim.plug       :as plug]
   [sim.tick-delta :as td]))

(set! *warn-on-reflection* true)

;; The deeds of the core. A test plays each one out to prove that it is counted.
(plug/add! :deed {:id :rock-mined})         ; sim.job :mine, one per cell dug out
(plug/add! :deed {:id :slept-on-ground})    ; sim.job :sleep, waking up without a bed
(plug/add! :deed {:id :bush-picked})        ; sim.job :chop, one per bush

(def deeds
  "() -> {deed {:needs #{thing}}}: every deed there is, and the things the colony must already have for it to be possible."
  (plug/view :deed (fn [entries] (into {} (map (fn [{:keys [id needs]}] [id {:needs (set needs)}])) entries))))

(defn deed-ops
  "For a job: the ops of all that comes of it that `pawn-id` has done `deed` once."
  [deed pawn-id]
  (assert (contains? (deeds) deed) (str "Not a registered deed: " deed))
  (into [] (mapcat (fn [{:keys [ops]}] (ops deed pawn-id))) (plug/entries :deed-done)))

(defn deed-done
  "The same for a system that threads the world."
  [world deed pawn-id]
  (reduce td/apply-op world (deed-ops deed pawn-id)))

(defn one-of-us
  "`world` once `pawn-id` is one of ours, a founder or somebody who came later, and all have heard who want to know at once
   (point :one-of-us)."
  [world pawn-id]
  (reduce (fn [w {:keys [welcome]}] (welcome w pawn-id)) world (plug/entries :one-of-us)))
