(ns sim.party
  "A party: some people of one side who are on the map together and follow ONE plan. Whoever
   sent them keeps it under a key of their own in the world, a plain map:
     {:faction :fenlanders
      :members [41 42 43]     ; who came, those who are gone or dead since included
      ...}                    ; and the plan: what they are here for, where to, until when
   The people themselves know only which party they are of. So a plan is changed in one place,
   and nobody can be left behind with an old one (RimWorld's Lord).

   Here is what every party needs, whatever it came for: how it gets on to the map, who of it
   is still there, how it keeps together on the way, how it looks after its hurt, and how it
   gets off again with those who cannot walk. What it came for is the business of whoever sent
   it (sim.travelers).

   Whoever leaves is simply gone from the map, with the friend in their arms: nobody has
   died, so there is no event."
  (:require
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.fog         :as fog]
   [sim.health      :as health]
   [sim.plug :as plug]
   [sim.job         :as job]
   [sim.look        :as look]
   [sim.movement    :as movement]
   [sim.pathgrid    :as pathgrid]
   [sim.pawngen     :as pawngen]
   [sim.regions     :as regions]
   [sim.reservation :as reservation]
   [sim.roof        :as roof]
   [sim.storyteller :as storyteller]
   [sim.think       :as think]
   [sim.tick-delta  :as td]))

(set! *warn-on-reflection* true)

;; --- coming ----------------------------------------------------------------

(defn open-ground?
  "Is `cell` a place in the open where strangers can stand: seen, with no roof over it?"
  [world [x y :as cell]]
  (and (pathgrid/standable? world cell)
       (not (roof/roofed? world x y))
       (not (fog/fogged? (:grid world) x y))))

(defn ways-in
  "The cells at the edge of the map where a party can come in and get to the colony."
  [world]
  (filterv #(open-ground? world %) (storyteller/entry-cells world)))

(defn- somebody
  "Somebody of `faction`, dressed as its people are, and seed'."
  [seed faction pos]
  (let [[pawn seed'] (pawngen/pawn seed pos)]
    [(assoc pawn
            :faction faction
            :look    (merge (look/of pawn) (:dress (defs/entry :faction faction))))
     seed']))

(defn come-in
  "`n` people of `faction` walk in at the edge cell `at` and next to it. `also` is what each of
   them has besides: their :mind, and which party they are of. Returns [world' ids]."
  [world seed {:keys [faction n at also]}]
  (loop [w world, ids [], seed seed, cells (take n (filter #(open-ground? world %) (entity/outward world at)))]
    (if-let [cell (first cells)]
      (let [[pawn seed'] (somebody seed faction cell)
            [w pawn]     (entity/spawn w (merge pawn also))]
        (recur w (conj ids (:id pawn)) (long seed') (rest cells)))
      [w ids])))

;; --- on the way ------------------------------------------------------------

(def ^:const ^:private leg 20)          ; steps from one stop to the next

(defn way
  "The stops on the way to `spot` that `leader` would take, the last of them `spot` itself, or
   nil when there is no way now. That can be so even where `regions/reachable?` says yes: it knows
   the walls, and nothing of a fire that lies across the way.

   All of a party go from stop to stop. Each on a way of their own, they would lose each other:
   around a mountain one side is often as short as the other. OURS: RimWorld's do."
  [world leader spot]
  (when-let [route (movement/plan world leader spot)]
    (conj (into [] (comp (drop leg) (take-nth leg)) (butlast route)) spot)))

(defn give-walk
  "At a stroll to a place of their own at the next `stop`, or a rest there."
  [world pawn stop]
  (when-not (:strolled? pawn)
    (let [doors  (pathgrid/for-world world)
          places (->> (entity/outward world stop)
                      (filter (fn [[x y :as cell]]
                                (and (pathgrid/standable? world cell) (not (pathgrid/portal? doors x y)))))
                      (take 12)
                      vec)]
      (when (seq places)
        (job/stroll (nth places (mod (long (:id pawn)) (count places))))))))

;; --- being here ------------------------------------------------------------

(defn members
  "Those of `party` who are on the map."
  [world party]
  (keep #(entity/entity world %) (:members party)))

(defn able
  "Those of `party` who are on their feet, or could be."
  [world party]
  (remove health/downed? (members world party)))

(defn distance
  "In cells, as the crow flies."
  ^double [[ax ay] [bx by]]
  (Math/hypot (- (double ax) (double bx)) (- (double ay) (double by))))

(defn gathered?
  "Has everybody of `party` who can walk come within `radius` of `spot`?"
  [world party spot radius]
  (every? #(<= (distance spot (:pos %)) (double radius)) (able world party)))

(defn call-off
  "Everybody of `party` who is on their feet lets go of what they were doing, wakes up, and
   looks at the plan again."
  [world party]
  (reduce (fn [w {:keys [id]}]
            (entity/update-entity (entity/drop-carried w id) id
                                  assoc :job nil :idle-until nil :strolled? false))
          world
          (able world party)))

(defn- hands? [pawn] (pos? (double (health/capacity pawn :manipulation))))

(defn- to-see-to
  "Those of `party` lying on the ground whom `pawn` can get to, and nobody else is seeing to."
  [world pawn ctx party]
  (filter #(and (not= (:id %) (:id pawn))
                (health/downed? %)
                (nil? (:carried-by %))
                (reservation/reservable? (:claims ctx) (:id %) (:id pawn))
                (regions/reachable? world (:pos pawn) (:pos %)))
          (members world party)))

(defn give-bandage
  "A bandage for `pawn` themselves, else for one of `party` who is down. They ask nobody of
   ours for it, as RimWorld's visitors do not."
  [world pawn ctx party]
  (when (hands? pawn)
    (if (health/needs-tending? pawn)
      (when (reservation/reservable? (:claims ctx) (:id pawn) (:id pawn))
        (job/tend (:id pawn) (:pos pawn)))
      (some (fn [friend]
              (some->> (think/nearest-stand world pawn ctx (think/adjacent-passable world (:pos friend)))
                       (job/tend (:id friend))))
            (filter health/needs-tending? (to-see-to world pawn ctx party))))))

;; --- going -----------------------------------------------------------------

(defn way-out
  "The nearest cell at the edge of the map that somebody at `pos` can walk to, or nil when
   they are shut in."
  [world pos]
  (->> (storyteller/open-edge world)
       (sort-by (juxt #(distance pos %) identity))
       (filter #(regions/reachable? world pos %))
       first))

(defn depart
  "A job to walk off the map at the edge cell `target`: at a stroll, or as fast as one can
   with `friend-id`, who cannot walk, in one's arms. Reserves the friend."
  [target friend-id]
  (cond-> {:type       :depart
           :state      :pending
           :priority   :normal
           :source     :auto-assigned
           :target     target
           :friend-id  friend-id
           :phase      (if friend-id :go-to-friend :go-to-edge)   ; :go-to-friend | :go-to-edge
           :path       nil
           :path-index 0}
    (nil? friend-id) (assoc :urgency :walk)))

(defmethod reservation/reserved-targets :depart [job]
  (some-> (:friend-id job) list))

(defmethod job/advance-delta :depart
  [world pawn]
  (let [{:keys [target friend-id phase] :as job} (:job pawn)
        pid    (:id pawn)
        friend (some->> friend-id (entity/entity world))]
    (cond
      (job/done? job) td/empty-delta

      ;; dead, or on their feet again
      (and friend-id (not (some-> friend health/downed?)))
      (job/fail-carrying-delta world pawn)

      (= :go-to-friend phase)
      (let [[result d] (movement/walk-toward world pawn (:pos friend))]
        (case result
          :arrived (td/cat-delta d
                                 {:ops [(td/update-op pid {:carrying friend-id})
                                        (td/update-op friend-id {:carried-by pid})]
                                  :log [{:type :job/lifted :pawn pid :patient friend-id}]}
                                 (job/next-phase-delta pid :go-to-edge))
          :failed  (td/cat-delta d (job/mark-state-delta pawn :failed))
          :walking (td/cat-delta d (job/mark-in-progress-delta pawn))))

      :else
      (let [[result d] (movement/walk-toward world pawn target)]
        (case result
          :arrived {:ops (mapv td/remove-op (remove nil? [pid friend-id]))
                    :log [{:type :party/left :pawn pid :at target}]}
          :failed  (td/cat-delta d (job/fail-carrying-delta world pawn))
          :walking (cond-> (td/cat-delta d (job/mark-in-progress-delta pawn))
                     ;; somebody carried keeps a :pos, one tick behind
                     (and friend (not= (:pos friend) (:pos pawn)))
                     (td/cat-delta (td/delta [(td/update-op friend-id {:pos (:pos pawn)})]))))))))

(defn give-depart
  "The way off the map for `pawn`, with one of `party` who cannot walk if there is one that
   nobody else takes. By the party's own way :out if they can get to it, else by the nearest;
   nil when there is none."
  [world pawn ctx party]
  (let [{:keys [out]} party]
    (when-let [target (if (and out (regions/reachable? world (:pos pawn) out))
                        out
                        (way-out world (:pos pawn)))]
      (depart target (when (hands? pawn) (:id (first (to-see-to world pawn ctx party))))))))

(plug/add! :doing {:id :depart :says "Leaving"})
