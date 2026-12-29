(ns sim.record.hands
  "WHOSE HAND brought a roof down. PURE.

   Roofs are looked at once a second (sim.roof-collapse), and after a look at which nothing fell
   nothing is loose. So whatever brings one down has happened since all was last at rest. Until
   then everybody who takes away what holds a roof, or roof itself, leaves their hand in the record:

     :gone {1 {[:holder 10 10] 1653}}   by the map, and the cell of what is gone, [:holder x y] or [:roof x y]

   A hand is the id of a person; {:fact id}, for something that is written down already;
   :destroyed; or :nobody. If all are of one hand, that hand did it. If there are several nobody
   can say, and nobody is named.

   A roof can fall in waves, the far tiles first and a second later what they had joined on. So the
   hands stay until all is at rest, and :told, the id of what was written of them, stays with them:
   a later wave names it again and does not write it twice."
  (:require
   [sim.maps   :as maps]
   [sim.record :as record]))

(set! *warn-on-reflection* true)

(defn took
  "`world` in which `hand` has taken away `what`."
  [world what hand]
  (assoc world :record (assoc-in (record/all world) [:gone (maps/here world) what] hand)))

(defn at-rest
  "`world` with nothing loose: what has been taken away so far brings nothing down any more."
  [world]
  (cond-> world (seq (:gone (record/all world))) (update-in [:record :gone] dissoc (maps/here world))))

(defn- told-of
  "The fact that is to be written of `hand`, which took away what is in `gone`, or nil if nobody knows more
   than that it is gone. What was destroyed while a fire burns near what is ours, was burnt."
  [world hand gone]
  (let [blaze (record/now world [:blaze])
        cell  (first (sort (keep #(when (vector? %) (subvec % 1)) (keys gone))))]
    (cond
      (int? hand)                      {:kind :dug-away :who hand :cell cell}
      (and blaze (= :destroyed hand)) {:kind :burnt-away :cell cell :because [blaze]})))

(defn cause
  "[world ids]: what brings a roof down now, as the facts it comes from, written down if they are not
   yet. None if nobody can say."
  [world]
  (let [{:keys [told] :as gone} (get-in (record/all world) [:gone (maps/here world)])
        [hand & others]         (distinct (vals (dissoc gone :told)))]
    (cond
      others      [world nil]
      told        [world [told]]
      (map? hand) [world [(:fact hand)]]
      :else       (if-let [fact (told-of world hand gone)]
                    (let [[world id] (record/note world fact)]
                      [(took world :told id) [id]])
                    [world nil]))))
