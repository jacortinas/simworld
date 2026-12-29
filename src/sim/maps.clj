(ns sim.maps
  "ONE GAME, MANY MAPS. PURE.

   The world is the map in view together with what belongs to the game, so whoever draws, clicks or
   asks goes on asking the world. All other maps lie under one key, each without the game's part:

     {...              ; the map in view, and the game's part
      :map-id    1
      :next-map-id 3
      :home-map  1     ; of a game with several maps: the one where most of ours are
      :elsewhere {2 {...}}}

   WHOSE IS WHAT. The keys of the core stand here, in `of-core`. A key of a system (point :state) is
   its map's, unless the entry says :of :game. sim.maps-test wants every key to be in one of these.

   A TICK (sim.simulation/tick) puts each live map in view in turn, in the order of their ids, and in
   the end the one that was in view before. So a system never knows that there are others, and WHICH
   MAP IS IN VIEW NEVER CHANGES WHAT HAPPENS. What has to be done once for the whole game is done on
   the home map (`home?`), and who looks after somebody of ours wherever they are asks `colonists`.

   A map is LIVE if one of ours is there, or if something goes on there that began while they were: a
   letter that waits for an answer, or what a system calls :going-on?. The home map always is. Any
   other stands still, from :still-since on. When somebody comes back it is brought up to now
   (`awake`), by what is plugged in at the point :catch-up."
  (:require
   [sim.entity :as entity]
   [sim.plug   :as plug]))

(set! *warn-on-reflection* true)

(def of-core
  "Whose the keys of the core are. What is :derived is never saved."
  {:game    #{:clock :rng-seed :storyteller :research :letters :next-letter-id :next-entity-id :log
              :game-id :next-map-id :home-map}
   :map     #{:map-id :grid :roof-grid :entities :zones :next-zone-id :mine-cells :mine-progress
              :roof-cells :no-roof-cells :events :triggers :active-incidents :colony-name :still-since
              :ground-seed :made-with}
   :derived #{:schedule :kinds :item-cells}
   :others  #{:elsewhere}})

(def ^:private game-keys
  (plug/view :state #(into (vec (sort (:game of-core))) (comp (filter (comp #{:game} :of)) (map :id)) %)))

(defn owners
  "All that say key `k` of a world is theirs: :game, :map, :derived, :others. One, if all is well."
  [k]
  (into (vec (keep (fn [[whose ks]] (when (ks k) whose)) of-core))
        (when-let [entry (plug/entry :state k)] [(:of entry :map)])))

;; ---------------------------------------------------------------------------
;; Which there are
;; ---------------------------------------------------------------------------

(defn here "The id of the map in view." [world] (:map-id world 1))

(defn several? "Has the game more than one map?" [world] (boolean (seq (:elsewhere world))))

(defn ids "The ids of all maps, in order." [world] (sort (cons (here world) (keys (:elsewhere world)))))

(defn known? "Is there a map `id`?" [world id]
  (or (= id (here world)) (contains? (:elsewhere world) id)))

(defn all
  "Every map there is, each with what is its own, the one in view first."
  [world]
  (cons world (vals (:elsewhere world))))

(defn colonists
  "All of ours, on whatever map they are, by id."
  [world]
  (if (several? world)
    (sort-by :id (mapcat entity/colonists (all world)))
    (entity/colonists world)))

(defn home?
  "Is this map the one on which that is done which is done once for the whole game?"
  [world]
  (or (not (several? world)) (= (here world) (:home-map world (here world)))))

(defn home
  "The id of the map with the most of ours, of equals the lower one."
  [world]
  (first (sort-by (fn [id] [(- (count (entity/colonists (if (= id (here world)) world (get-in world [:elsewhere id])))))
                            id])
                  (ids world))))

;; ---------------------------------------------------------------------------
;; Another one in view
;; ---------------------------------------------------------------------------

(defn game-part
  "What of `world` belongs to the game."
  [world]
  (reduce (fn [m k] (if-let [e (find world k)] (conj m e) m)) {} (game-keys)))

(defn own
  "The map in view alone, without what belongs to the game."
  [world]
  (reduce dissoc (dissoc world :elsewhere) (game-keys)))

(defn lend
  "`a-map` with what belongs to the game that `world` is of."
  [a-map world]
  (reduce (fn [m k] (if-let [e (find world k)] (conj m e) m)) a-map (game-keys)))

(defn view
  "`world` with map `id` in view. The same if that is in view already, or if there is none such."
  [world id]
  (if-let [there (when (not= id (here world)) (get-in world [:elsewhere id]))]
    (assoc (lend there world)
           :elsewhere (-> (:elsewhere world) (dissoc id) (assoc (here world) (own world))))
    world))

(defn on
  "`world` after (f world & args) with map `id` in view, and then the one that was before."
  [world id f & args]
  (if (= id (here world))
    (apply f world args)
    (view (apply f (view world id) args) (here world))))

;; ---------------------------------------------------------------------------
;; Which are live
;; ---------------------------------------------------------------------------

(defn- waited-for?
  "Is there a letter from the map in view that waits for an answer, or whose time will be up?"
  [world]
  (some #(and (:expires %) (= (here world) (:map % 1))) (:letters world)))

(defn live?
  "Does time go by on map `id`?"
  [world id]
  (or (= id (:home-map world))
      (let [m (view world id)]
        (boolean (or (seq (entity/colonists m))
                     (seq (:events m))                ; what was announced is still heard
                     (waited-for? m)
                     (some (fn [{:keys [going-on?]}] (and going-on? (going-on? m))) (plug/entries :state)))))))

(defn asleep
  "`world` in a tick in which map `id` stands still."
  [world id]
  (let [mark (fn [m] (if (:still-since m) m (assoc m :still-since (:clock world 0))))]
    (if (= id (here world)) (mark world) (update-in world [:elsewhere id] mark))))

(defn awake
  "`world` with the map in view brought up to the tick `now`, if it has stood still: whatever is plugged
   in at the point :catch-up makes up for the ticks that it missed."
  [world now]
  (if-let [since (:still-since world)]
    (let [missed (- (inc (long now)) (long since))
          world  (dissoc world :still-since)]
      (if (pos? missed)
        ;; In a tick the clock is one further already, and that one has not been missed.
        (-> (reduce (fn [w {:keys [run]}] (run w missed)) (assoc world :clock now) (plug/entries :catch-up))
            (assoc :clock (:clock world)))
        world))
    world))

;; ---------------------------------------------------------------------------
;; One more map, and going from one to another
;; ---------------------------------------------------------------------------

(defn add
  "`world` with one more map, which nobody sees yet. `new` is a whole world with that map in view, begun by
   sim.world/another-map: it has to have the id that is next, and to have given no id to anything that
   is somebody else's by now."
  [world new]
  (let [id     (here new)
        lowest (reduce min Long/MAX_VALUE (keys (:entities new)))]
    (when-not (= id (:next-map-id world 2))
      (throw (ex-info "This map was made for another game, or is in it already." {:map-id id :next (:next-map-id world 2)})))
    (when (< (long lowest) (long (:next-entity-id world 1)))
      (throw (ex-info "Since this map was begun, its ids were given to others." {:map-id id :lowest lowest})))
    (-> world
        (assoc-in [:elsewhere id] (own new))
        (assoc :next-map-id (inc (long id))
               :next-entity-id (max (long (:next-entity-id world 1)) (long (:next-entity-id new 1)))))))

(defn where
  "The id of the map that entity `id` is on, or nil."
  [world id]
  (some (fn [m] (when (get-in m [:entities id]) (here m))) (all world)))

(defn- empty-handed
  "`world` once pawn `id` has put down what they carry, and whoever carried them has put them down."
  [world id]
  (let [carrier (:carried-by (entity/entity world id))]
    (-> (cond-> world carrier (entity/drop-carried carrier))
        (entity/drop-carried id))))

(defn move
  "`world` after pawn `id` has gone from the map they are on to `cell` of map `to`. They remain who they are, with
   all that is on them. What they were doing is over, and so is a step they had begun."
  [world id to cell]
  (let [from (where world id)]
    (if (or (nil? from) (= from to) (not (known? world to)))
      world
      (let [world (on world from empty-handed id)
            pawn  (some #(get-in % [:entities id]) (all world))]
        (-> world
            (on from entity/remove-entity id)
            (on to (fn [w] (entity/add-entity (awake w (:clock w 0))
                                              (-> (assoc pawn :pos cell :job nil :strolled? false)
                                                  (dissoc :move :idle-until :drafted))))))))))
