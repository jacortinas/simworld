(ns sim.render.blocks
  "What lies and stands on the map, by blocks of `side` x `side` cells, so that a frame looks only
   at what is in view. PURE.

   Kept beside the world and never in it: each time it is asked for, it is brought up to that
   world by what differs from the last one (sim.differs), and only the blocks concerned are new
   objects. So `identical?` tells whoever made something from a block whether it still holds.

   A block is a map of shelves, each {id entity} or missing:
     :goods      items that lie flat on the ground
     :dead       corpses, which lie flat too, but are drawn as people
     :upright    items that stand among the bodies (:standing? in their def)
     :trees      plants of all kinds
     :buildings  built or not
   People are on no shelf: they are few, and never still."
  (:require
   [sim.differs :as differs]))

(set! *warn-on-reflection* true)

(def ^:const side 16)

(def ^:const reach
  "Cells around the view to look in: art is drawn up from its base cell, so what stands just below
   the picture still shows in it. More than the tallest art there is."
  3)

(defn- shelf [{:keys [kind pos standing?] :as e}]
  (when pos
    (case kind
      :tree     :trees
      :building :buildings
      :item     (cond standing? :upright, (= :corpse (:def e)) :dead, :else :goods)
      nil)))

(defn- across ^long [cells] (quot (+ (long cells) (dec side)) side))

(defn index-at
  "The number of the block that cell [x y] lies in."
  ^long [{:keys [wide]} [x y]]
  (+ (quot (long x) side) (* (long wide) (quot (long y) side))))

(defn- take-off [blocks n on id]
  (let [block (nth blocks n)
        left  (dissoc (get block on) id)]
    (assoc! blocks n (if (empty? left) (dissoc block on) (assoc block on left)))))

(defn- put-on [blocks n on id e]
  (let [block (nth blocks n)]
    (assoc! blocks n (assoc block on (assoc (get block on) id e)))))

(defn- empty-index [width height]
  (let [wide (across width) high (across height)]
    {:size [width height] :wide wide :high high :entities {} :blocks (vec (repeat (* wide high) {}))}))

(defn brought-up
  "`index` (nil for none yet) as it is for `world`."
  [index world]
  (let [{:keys [width height]} (:grid world)
        entities (:entities world {})]
    (if (and index (identical? entities (:entities index)) (= [width height] (:size index)))
      index
      (let [index  (if (= [width height] (:size index)) index (empty-index width height))
            blocks (volatile! (transient (:blocks index)))
            on-map (fn [e] (let [[x y] (:pos e)]
                             (and (< -1 (long x) (long width)) (< -1 (long y) (long height)))))]
        (differs/each (:entities index) entities
                      (fn [id old new]
                        (let [was (some-> old shelf) now (some-> new shelf)]
                          (when (and was (on-map old)) (vswap! blocks take-off (index-at index (:pos old)) was id))
                          (when (and now (on-map new)) (vswap! blocks put-on (index-at index (:pos new)) now id new)))))
        (assoc index :entities entities :blocks (persistent! @blocks))))))

(defonce ^:private latest (atom nil))

(defn of
  "The blocks of `world`."
  [world]
  (let [was @latest
        now (brought-up was world)]
    (when-not (identical? was now) (reset! latest now))
    now))

(defn numbers
  "The numbers of the blocks that the cells [x0 y0 x1 y1] touch, in rows from the top."
  [{:keys [wide high]} [x0 y0 x1 y1]]
  (let [at (fn ^long [v most] (max 0 (min (dec (long most)) (Math/floorDiv (long v) (long side)))))]
    (for [by (range (at y0 high) (inc (at y1 high)))
          bx (range (at x0 wide) (inc (at x1 wide)))]
      (+ (long bx) (* (long wide) (long by))))))

(defn cells-of
  "The cells [x0 y0 x1 y1] of block `n`, also where they run over the edge of the map."
  [{:keys [wide]} n]
  (let [x (* side (rem (long n) (long wide))) y (* side (quot (long n) (long wide)))]
    [x y (+ x (dec side)) (+ y (dec side))]))

(defn each-on
  "Calls (f e) for all on the shelf `on` whose cell lies within [x0 y0 x1 y1]."
  [{:keys [blocks] :as index} on [x0 y0 x1 y1 :as cells] f]
  (let [x0 (long x0) y0 (long y0) x1 (long x1) y1 (long y1)]
    (run! (fn [n]
            (when-let [found (get (nth blocks n) on)]
              (reduce-kv (fn [_ _ e]
                           (let [pos (:pos e) x (long (nth pos 0)) y (long (nth pos 1))]
                             (when (and (<= x0 x x1) (<= y0 y y1)) (f e)))
                           nil)
                         nil found)))
          (numbers index cells))))

(defn everywhere
  "All on the shelf `on` for which (keep? e) holds."
  [{:keys [blocks]} on keep?]
  (into [] (comp (mapcat #(vals (get % on))) (filter keep?)) blocks))
