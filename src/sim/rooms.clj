(ns sim.rooms
  "Rooms: enclosed groups of regions, RimWorld's Room layer atop the region graph.

   A room is a maximal set of NORMAL (non-portal) regions connected by direct
   region-to-region edges, the flood STOPPING at portal (door) regions. Because a
   door is its own portal region (see sim.regions), the two sides of a doorway
   fall into DIFFERENT rooms even though they stay reachable THROUGH the door.
   That is exactly what 'a door encloses a room' means: a sealed area with a
   walk-through door is its own room, not fused with the space outside it.

   Enclosure: a room is ENCLOSED unless one of its cells lies on the map edge, or on the
   shore of water too deep to cross, which is no wall. This is the hook future per-room
   systems read; per docs/rimworld-engine-internals.md rooms are a PREREQUISITE for
   per-room temperature, not an optimization of it (temperature is per-room, never
   per-tile), so the room object reserves room for that state later.

   INDOORS, the shelter signal, is RimWorld's rule: in an enclosed room with less than a
   quarter of it open to the sky. A hole in the roof lets no cold in, a roof on posts and
   the mouth of a cave keep none out.

   PURE projection of a region index (itself a pure projection of the PathGrid), kept by it
   (sim.derived), so rooms CANNOT go stale. A region says how many cells it has and whether it
   lies on the edge, so no cell is looked at here. NOT in the world, NOT saved.

   Layering: PathGrid (costs) -> Regions (reachability) -> Rooms (enclosure). Each
   layer reads the one below by identity and memoizes; none writes the world."
  (:require
   [sim.derived  :as derived]
   [sim.pathgrid :as pathgrid]
   [sim.regions  :as regions]))

(set! *warn-on-reflection* true)

(defn- find-rooms
  "{room id -> room} for `room-of`, the room id of every region."
  [region-index ^ints room-of]
  (let [n       (alength room-of)
        cells   (long-array n)
        edge    (boolean-array n)
        members (object-array n)]
    (regions/each-region
     region-index
     (fn [rid {:keys [size outer? door?]}]
       (when-not door?
         (let [id (aget room-of (int rid))]
           (aset cells id (+ (aget cells id) (long size)))
           (when outer? (aset edge id true))
           (aset members id (conj (or (aget members id) []) rid))))))
    (loop [id 0 rooms (transient {})]
      (if (< id n)
        (recur (inc id)
               (if-let [regions (aget members id)]
                 (assoc! rooms id {:id            id
                                   :regions       regions
                                   :cell-count    (aget cells id)
                                   :touches-edge? (aget edge id)
                                   :enclosed?     (not (aget edge id))})
                 rooms))
        (persistent! rooms)))))

(defonce ^:private cache (atom nil))

(defn of-index
  "Rooms index for a region index. A room is all the regions that are joined without going
   through a door, and its id the lowest of theirs. Shape:
     {:region-index ri
      :room-of      an int array: region id -> room id, -1 for a door
      :rooms        {room-id -> {:id :regions :cell-count :touches-edge? :enclosed?}}}"
  [region-index]
  (derived/kept cache [region-index]
                (fn [_]
                  (let [room-of (regions/label region-index false)]
                    {:region-index region-index
                     :room-of      room-of
                     :rooms        (find-rooms region-index room-of)}))))

(defn for-world
  "Rooms index for `world`: composes PathGrid -> regions -> rooms, each memoized."
  [world]
  (of-index (regions/of-pathgrid (pathgrid/for-world world))))

;; ---------------------------------------------------------------------------
;; Queries
;; ---------------------------------------------------------------------------

(defn room-at
  "Room id at (x, y), or -1 if the cell is impassable, out of bounds, or a door
   (a portal cell belongs to no room)."
  ^long [rooms-index x y]
  (let [r (regions/region-at (:region-index rooms-index) x y)]
    (if (>= r 0)
      (aget ^ints (:room-of rooms-index) r)
      -1)))

(defn each-cell
  "Calls (f i) for the index of every cell of `room`."
  [rooms-index room f]
  (run! #(regions/each-cell (:region-index rooms-index) % f) (:regions room)))

(defn room
  "Room object for `room-id`, or nil."
  [rooms-index room-id]
  (get (:rooms rooms-index) room-id))

(defn count-rooms
  "Number of rooms (normal-region groups) in the index."
  ^long [rooms-index]
  (count (:rooms rooms-index)))

(defn enclosed?
  "True iff (x, y) lies in an ENCLOSED room (one that does not touch the map
   edge). False for outdoor rooms, doors, walls, and out of bounds."
  [rooms-index x y]
  (let [rid (room-at rooms-index x y)]
    (and (>= rid 0)
         (boolean (:enclosed? (room rooms-index rid))))))

;; ---------------------------------------------------------------------------
;; Shelter
;; ---------------------------------------------------------------------------

(defonce ^:private shelter-cache (atom nil))

(defn- sheltered
  "Ids of the rooms that are indoors, a set."
  [world]
  (let [ri    (for-world world)
        roofs (:cells (:roof-grid world))
        open  (fn [room]
                (let [n (volatile! 0)]
                  (each-cell ri room #(when-not (nth roofs % nil) (vswap! n inc)))
                  (long @n)))]
    (derived/kept shelter-cache [ri roofs]
                  (fn [_]
                    (into #{}
                          (comp (filter :enclosed?)
                                (filter (fn [room] (< (* 4 (long (open room))) (long (:cell-count room)))))
                                (map :id))
                          (vals (:rooms ri)))))))

(defn indoors?
  "Is (x, y) sheltered from the weather? A doorway belongs to no room, and is indoors when
   one beside it is."
  [world x y]
  (let [ids  (sheltered world)
        ri   (for-world world)
        x    (long x) y (long y)
        in?  (fn [x y] (contains? ids (room-at ri x y)))]
    (and (boolean (seq ids))
         (if (neg? (room-at ri x y))
           (or (in? (dec x) y) (in? (inc x) y) (in? x (dec y)) (in? x (inc y)))
           (in? x y)))))
