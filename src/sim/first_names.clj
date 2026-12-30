(ns sim.first-names
  "No two people of a colony, living or dead, share a first name: letters, the bar and the Life tab
   call them by nothing else, and the player has to know at once who is meant. OURS, RimWorld only
   avoids whole names that are alike.

   The dice roll a name as they always did. Whoever would come under one that is taken gets the next
   free one instead (sim.pawngen), so nobody else changes. Strangers may be called like one of ours
   for as long as they do not ask to stay."
  (:require
   [clojure.string :as str]
   [sim.entity     :as entity]
   [sim.maps       :as maps]
   [sim.plug       :as plug]))

(set! *warn-on-reflection* true)

(defn first-name "The first word of a `name`." ^String [name]
  (first (str/split (str name) #" ")))

(defn taken
  "The first names that nobody new to the colony can have: those of the living, wherever they are,
   of whoever waits in a letter for a yes, and of the dead."
  [{:keys [letters dead-names] :as world}]
  (-> (set dead-names)
      (into (map (comp first-name :name)) (maps/colonists world))
      (into (keep (comp #(some-> % :name first-name) :joiner)) letters)))

(defn- remember
  "The first name of one of ours who died stays theirs."
  [world {:keys [name faction]}]
  (cond-> world (nil? faction) (update :dead-names (fnil conj #{}) (first-name name))))

(defn- lying-dead
  "The first names of all who lie dead in `world`, a save from before anybody kept them."
  [world]
  (into #{} (comp (mapcat entity/items) (filter #(= :corpse (:def %))) (keep #(second (re-find #"^Corpse of (\S+)" (:name %)))))
        (maps/all world)))

;; The first names of all of ours who are dead, a set.
(plug/add! :state {:id :dead-names :of :game :fresh lying-dead})
(plug/add! :event {:id :dead-names :on :pawn-died :hear remember})
