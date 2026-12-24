(ns sim.zone
  "Zones: areas of ground the player paints for a use. A :stockpile is where goods are
   brought to, a :growing zone is where crops are sown (sim.farming). Pure model + rectangle
   geometry; nothing here touches input or rendering.

   Zones are plain world state under :zones, saved with the world:
     {:id n :kind :stockpile|:growing :cells #{[x y] ...}}
   and a growing zone has the thing-def of its :crop, and :sow? false while the player wants
   nothing new sown there. A cell belongs to at most one zone. :next-zone-id is a monotonic
   counter, so each zone keeps its identity."
  (:require
   [sim.defs :as defs]
   [sim.fog  :as fog]
   [sim.tile :as tile]))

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

(defn stockpile-cells
  "Union of every stockpile's cells."
  [world]
  (into #{} (mapcat :cells) (zones world :stockpile)))

(defn label
  "What the player reads for `z`: \"Growing zone 2\"."
  [z]
  (str (case (:kind z) :growing "Growing zone" "Stockpile zone") " " (:id z)))

;; --- painting --------------------------------------------------------------

(defn- zonable?
  "Can `cell` join a zone of `kind`: walkable ground in sight, in no zone yet, and for
   growing, soil that crops grow in."
  [world kind [x y :as cell]]
  (let [{:keys [width height] :as grid} (:grid world)]
    (and (tile/in-bounds? width height x y)
         (tile/passable? (tile/tile-at grid x y))
         (or (not= :growing kind)
             (>= (tile/fertility (tile/tile-at grid x y)) (double (defs/rule :farm-fertility))))
         (not (fog/fogged? grid x y))
         (not (cell-zoned? world cell)))))

(defn- joined
  "Those of `cells` that hang together with `cells-of-zone`, edge to edge."
  [cells cells-of-zone]
  (loop [todo (seq cells-of-zone) left (set cells) got #{}]
    (if-let [[x y] (first todo)]
      (let [next-to (filter left [[(inc (long x)) y] [(dec (long x)) y] [x (inc (long y))] [x (dec (long y))]])]
        (recur (into (rest todo) next-to) (reduce disj left next-to) (into got next-to)))
      got)))

(defn paint
  "Zone the rectangle from `a` to `b` as `kind`, as far as its cells can be. Whatever hangs
   together with the zone `into-id`, or else with the only zone of the kind that the rectangle
   touches, is added to that one; the rest becomes a new zone, with `props` on it. Returns
   [world' id], the id being that of the zone painted last, or nil when nothing was."
  [world kind a b & {:keys [into-id props]}]
  (let [rect    (cells-in-rect a b)
        cells   (into #{} (filter #(zonable? world kind %)) rect)
        same    (zones world kind)
        touched (filter #(some (:cells %) rect) same)
        old     (or (first (filter #(= into-id (:id %)) same))
                    (when (= 1 (count touched)) (first touched)))
        more    (if old (joined cells (:cells old)) #{})
        fresh   (reduce disj cells more)
        id      (long (:next-zone-id world 1))]
    [(cond-> world
       (seq more)
       (update :zones (fn [zs] (mapv #(if (= (:id old) (:id %)) (update % :cells into more) %) zs)))
       (seq fresh)
       (-> (update :zones (fnil conj []) (merge props {:id id :kind kind :cells fresh}))
           (assoc :next-zone-id (inc id))))
     (cond (seq fresh) id
           (seq more)  (:id old))]))

(defn add-stockpile
  "`paint` a stockpile, and return the world alone."
  [world a b]
  (first (paint world :stockpile a b)))

(defn remove-cells
  "Take the rectangle from `a` to `b` out of every zone, or of every zone of one `kind`,
   dropping any zone left with no cells. Returns world'. The erase twin of `paint`."
  ([world a b] (remove-cells world nil a b))
  ([world kind a b]
   (let [doomed (cells-in-rect a b)]
     (update world :zones
             (fn [zs]
               (into []
                     (keep (fn [z]
                             (if (and kind (not= kind (:kind z)))
                               z
                               (let [cells' (reduce disj (:cells z) doomed)]
                                 (when (seq cells') (assoc z :cells cells'))))))
                     zs))))))

(defn change
  "Merge `props` into zone `id`."
  [world id props]
  (update world :zones (fn [zs] (mapv #(if (= id (:id %)) (merge % props) %) zs))))

(defn remove-zone
  "World without zone `id`. What grows or lies there stays."
  [world id]
  (update world :zones (fn [zs] (filterv #(not= id (:id %)) zs))))
