(ns sim.zone
  "Zones: areas of ground the player paints for a use. A :stockpile is where goods are
   brought to; any other kind is plugged in at the point :zone, as a field is (farming.farming).
   Pure model + rectangle geometry; nothing here touches input or rendering.

   Zones are plain world state under :zones, saved with the world:
     {:id n :kind :stockpile :cells #{[x y] ...}}
   and whatever else its kind keeps on it. A cell belongs to at most one zone. :next-zone-id is a monotonic
   counter, so each zone keeps its identity."
  (:require
   [sim.defs   :as defs]
   [sim.entity :as entity]
   [sim.gloom  :as gloom]
   [sim.plug   :as plug]
   [sim.tile   :as tile]))

(set! *warn-on-reflection* true)

(defn cells-in-rect
  "Set of [x y] cells in the INCLUSIVE rectangle spanned by `a` and `b`,
   normalized so drag direction doesn't matter."
  [[ax ay] [bx by]]
  (let [x0 (min (long ax) (long bx)) x1 (max (long ax) (long bx))
        y0 (min (long ay) (long by)) y1 (max (long ay) (long by))]
    (into #{} (for [x (range x0 (inc x1))
                    y (range y0 (inc y1))]
                [x y]))))

;; --- reading ---------------------------------------------------------------

(defn zones
  "The zones of the world, or only those of one `kind`."
  ([world] (:zones world))
  ([world kind] (filter #(= kind (:kind %)) (:zones world))))

(defn zone
  "The zone with this `id`, or nil."
  [world id]
  (first (filter #(= id (:id %)) (:zones world))))

(defn zone-at
  "The zone that `cell` belongs to, or nil."
  [world cell]
  (first (filter #(contains? (:cells %) cell) (:zones world))))

(defn cell-zoned?
  "Is `cell` part of any zone?"
  [world cell]
  (some? (zone-at world cell)))

(defn kind
  "What the game knows of zones like `z`, an entry of the point :zone, or nil if it has lost it."
  [z]
  (plug/entry :zone (:kind z)))

(def plain-color "That of a zone of which nothing is known any more." [0.5 0.5 0.5 0.3])

(defn- ground
  "What zones like `z` have to have in common to be one zone, by their kind."
  [z]
  ((:ground (kind z) (constantly nil)) z))

(defn stockpile-cells
  "Union of every stockpile's cells."
  [world]
  (into #{} (mapcat :cells) (zones world :stockpile)))

(defn label
  "What the player reads for `z`: \"Growing zone 2\"."
  [z]
  (str (:label (kind z) "Zone") " " (:id z)))

;; --- painting --------------------------------------------------------------

(defn- blocked-cells
  "The cells under whatever blocks the way, or will once it is built: walls, but no doors."
  [world]
  (into #{} (comp (filter #(:blocks-path? (defs/thing (:def %)))) (mapcat entity/footprint))
        (entity/buildings world)))

(defn- zonable?
  "Can `cell` join a zone like `z`: walkable ground in sight, in no zone yet, not one of the
   `blocked` cells, and whatever else its kind asks for?"
  [world z blocked [x y :as cell]]
  (let [{:keys [width height] :as grid} (:grid world)
        {:keys [takes?]} (kind z)]
    (and (tile/in-bounds? width height x y)
         (tile/passable? (tile/tile-at grid x y))
         (not (blocked cell))
         (or (nil? takes?) (takes? world z cell))
         (not (gloom/hidden? world cell))
         (not (cell-zoned? world cell)))))

(defn- joined
  "Those of `cells` that hang together with `cells-of-zone`, edge to edge."
  [cells cells-of-zone]
  (loop [todo (seq cells-of-zone) left (set cells) got #{}]
    (if-let [[x y] (first todo)]
      (let [next-to (filter left [[(inc (long x)) y] [(dec (long x)) y] [x (inc (long y))] [x (dec (long y))]])]
        (recur (into (rest todo) next-to) (reduce disj left next-to) (into got next-to)))
      got)))

(defn- pieces
  "`cells` as sets that each hang together, the biggest first."
  [cells]
  (loop [left (into (sorted-set) cells) got []]
    (if-let [start (first left)]
      (let [piece (conj (joined (disj left start) #{start}) start)]
        (recur (reduce disj left piece) (conj got piece)))
      (sort-by (comp - count) got))))

(defn- add-zones
  "World with a zone like `z` for each of `pieces`, each with an :id of its own."
  [world z pieces]
  (reduce (fn [w cells]
            (let [id (long (:next-zone-id w 1))]
              (-> w
                  (update :zones (fnil conj []) (assoc z :id id :cells cells))
                  (assoc :next-zone-id (inc id)))))
          world
          pieces))

(defn paint
  "Zone the rectangle from `a` to `b` as `kind`, as far as its cells can be. Whatever hangs
   together with the zone `into-id`, or else with the only zone of the kind that the rectangle
   touches, is added to that one, if both are for the same ground; the rest becomes a new zone,
   with `props` on it, or several when it does not hang together. Returns [world' id], the id
   being that of the zone added to, else of the biggest new one, or nil when nothing was painted."
  [world kind a b & {:keys [into-id props]}]
  (let [rect    (cells-in-rect a b)
        z       (assoc props :kind kind)
        blocked (blocked-cells world)
        cells   (into #{} (filter #(zonable? world z blocked %)) rect)
        same    (filter #(= (ground z) (ground %)) (zones world kind))
        touched (filter #(some (:cells %) rect) same)
        old     (or (first (filter #(= into-id (:id %)) same))
                    (when (= 1 (count touched)) (first touched)))
        more    (if old (joined cells (:cells old)) #{})
        fresh   (reduce disj cells more)]
    [(cond-> world
       (seq more)
       (update :zones (fn [zs] (mapv #(if (= (:id old) (:id %)) (update % :cells into more) %) zs)))
       (seq fresh)
       (add-zones z (pieces fresh)))
     (cond (seq more)  (:id old)
           (seq fresh) (:next-zone-id world 1))]))

(defn add-stockpile
  "`paint` a stockpile, and return the world alone."
  [world a b]
  (first (paint world :stockpile a b)))

(defn remove-cells
  "Take the rectangle from `a` to `b` out of every zone, or of every zone of one `kind`,
   dropping any zone left with no cells. One cut in two goes on as the bigger part, and the
   other becomes a zone like it. Returns world'. The erase twin of `paint`."
  ([world a b] (remove-cells world nil a b))
  ([world kind a b]
   (let [doomed (cells-in-rect a b)]
     (reduce (fn [w z]
               (if (or (and kind (not= kind (:kind z))) (not-any? (:cells z) doomed))
                 (update w :zones conj z)
                 (let [[cells & others] (pieces (reduce disj (:cells z) doomed))]
                   (-> w
                       (cond-> cells (update :zones conj (assoc z :cells cells)))
                       (add-zones z others)))))
             (assoc world :zones [])
             (:zones world)))))

(defn change
  "Merge `props` into zone `id`."
  [world id props]
  (update world :zones (fn [zs] (mapv #(if (= id (:id %)) (merge % props) %) zs))))

(defn remove-zone
  "World without zone `id`. What grows or lies there stays."
  [world id]
  (update world :zones (fn [zs] (filterv #(not= id (:id %)) zs))))

(plug/add! :zone
  {:id    :stockpile :order 10 :label "Stockpile zone" :color [0.2 0.8 0.3 0.30] :left "What lies there stays."
   :says  (constantly ["Loose things are brought here, by somebody with [Haul](work) work." nil])
   :full  (fn [world {:keys [cells]}]
            (let [taken (into #{} (keep :pos) (entity/items world)), n (count cells)]
              (str (count (filter taken cells)) " of " n (if (= 1 n) " cell" " cells") " full")))})
