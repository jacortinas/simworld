(ns sim.render.scenery
  "What stands and lies still, as the pictures of whole blocks show it that are used far away
   (sim.render.far): which things are in the picture of a block, and which pictures no longer
   hold. PURE.

   A thing counts by its LOOK, by what is drawn of it and nothing else. A tree that grows is
   another object every few ticks, and looks the same for thousands. Where a look differs from the
   one before, all blocks are due that it was drawn into or now is: a crown reaches up into the
   next one. What a thing looks like can also change without it: a wall joins to its neighbours,
   and what stands in the dark of a mountain shows once a light has fallen on it.

   A PLAN is {:index :looks :due :blank ...}: the blocks it goes by, {id look} of all that is in a
   picture, the blocks to paint, and those of them that were never painted. Nobody has to say what
   changed: `caught-up` compares worlds, however far apart. sim.scenery-test holds the pictures
   that come of it against pictures made anew."
  (:require
   [sim.defs           :as defs]
   [sim.derived        :as derived]
   [sim.differs        :as differs]
   [sim.entity         :as entity]
   [sim.flora          :as flora]
   [sim.fog            :as fog]
   [sim.gloom          :as gloom]
   [sim.render.blocks  :as blocks]
   [sim.render.graphic :as graphic]
   [sim.render.walls   :as walls]
   [sim.render.zsort   :as zsort]))

(set! *warn-on-reflection* true)

(defn still?
  "Does `e` belong in a picture, for it neither moves nor burns? People, doors and fires do not,
   nor the dead, who are drawn like people."
  [{:keys [kind graphic] :as e}]
  (case kind
    (:tree :building) (not (or (:portal? e) (= :time (:pick (defs/graphic graphic)))))
    :item             (not= :corpse (:def e))
    false))

(defn- flat? [e] (and (= :item (:kind e)) (not (:standing? e))))

(defn look
  "What is to be seen of `e`: two things of equal look are drawn alike. nil if there is nothing to
   see, or nothing in a picture. Whoever asks about many hands over (gloom/hides? world)."
  ([world e] (look world (gloom/hides? world) e))
  ([world hidden? {:keys [kind graphic pos] :as e}]
   (when (and pos (still? e))
     (cond
       (flat? e)
       [graphic pos (graphic/cell-index (defs/graphic graphic) {:count (:count e 1)})]

       (and (zsort/standing? e) (not (hidden? e)))
       (case kind
         :tree     [graphic pos (flora/stage e) (long (* 32.0 (zsort/size e)))]     ; less than a pixel
         :building [graphic pos (:size e) (:opened? e)
                    (when (walls/joins? graphic) (walls/links world (first pos) (second pos)))]
         [graphic pos (graphic/cell-index (defs/graphic graphic) {:count (:count e 1)})])))))

(defn- cells-drawn
  "The cells [x0 y0 x1 y1] that the art of `e` lies on."
  [{:keys [graphic pos size]}]
  (let [gr    (defs/graphic graphic)
        rects (for [[x y] (graphic/cells-to-draw gr pos (or size [1 1]))]
                (graphic/draw-rect gr [x (- -1 (long y))] 1.0))      ; one to a cell, y up
        edge  (fn [pick f] (reduce f (map pick rects)))]
    [(long (Math/floor (edge #(nth % 0) min)))
     (- (long (Math/ceil (edge #(+ (double (nth % 1)) (double (nth % 3))) max))))
     (dec (long (Math/ceil (edge #(+ (double (nth % 0)) (double (nth % 2))) max))))
     (dec (- (long (Math/floor (edge #(nth % 1) min)))))]))

(defn reaches
  "The numbers of the blocks that `e` is drawn into. Goods never leave their cell."
  [index e]
  (if (flat? e)
    [(blocks/index-at index (:pos e))]
    (blocks/numbers index (cells-drawn e))))

(defn in-block
  "All that is in the picture of block `n`, in the order of drawing, {:goods :standing}."
  [world index n]
  (let [cells (blocks/cells-of index n)
        hidden? (gloom/hides? world)
        here? (fn [e] (some #{n} (reaches index e)))
        goods (volatile! [])]
    (blocks/each-on index :goods cells #(vswap! goods conj %))
    {:goods    (sort-by :id @goods)
     :standing (filterv #(and (here? %) (not (hidden? %)))
                        (zsort/still-entities world cells still?))}))

(defn picture
  "What the picture of block `n` shows, as the looks of all in it: what two pictures are compared by."
  [world index n]
  (let [{:keys [goods standing]} (in-block world index n)]
    (mapv #(look world %) (concat goods standing))))

;; ---------------------------------------------------------------------------
;; The plan
;; ---------------------------------------------------------------------------

(defn- looked-at
  "`plan` after a look at one thing, `old` before and `new` now, either of them nil for none."
  [{:keys [index looks] :as plan} world hidden? id old new]
  (let [was (get looks id)
        now (when new (look world hidden? new))]
    (if (= was now)
      plan
      (-> plan
          (assoc :looks (if now (assoc looks id now) (dissoc looks id)))
          (update :due into (concat (when was (reaches index old)) (when now (reaches index new))))))))

(defonce ^:private dark-cache (atom nil))

(defn- dark-cells
  "For every cell, whether a plant or a building there is hidden, as gloom/hides? has it."
  ^booleans [world]
  (let [grid   (:grid world)
        levels (gloom/levels world)
        fogs   (fog/fogged-cells grid)
        seen   (get-in world [:gloom :seen] #{})]
    (derived/kept dark-cache [levels fogs seen]
                  (fn [old]
                    (let [hidden? (gloom/hides? world)
                          w       (long (:width grid))
                          out     (boolean-array (alength levels))]
                      (dotimes [i (alength out)]
                        (when (or (aget fogs i)
                                  (and (pos? (aget levels i)) (hidden? {:kind :tree :pos [(rem i w) (quot i w)]})))
                          (aset out i true)))
                      (if (and old (= (alength ^booleans old) (alength out))) (derived/or-same old out) out))))))

(defn- each-in
  "Calls (f e) for all on the shelf `on` in `cells`, or everywhere if that is nil."
  [index on ^java.util.BitSet cells f]
  (if cells
    (let [w (long (first (:size index)))]
      (derived/each-cell cells 0 (fn [i] (let [x (rem (long i) w) y (quot (long i) w)] (blocks/each-on index on [x y x y] f)))))
    (run! f (blocks/everywhere index on (constantly true)))))

(defn- joined-anew
  "The cells where a wall may join in another way than before: beside ground that changed from
   `tiles` to `now`, and beside every building of `changed`, [id old new] each. nil for any."
  [tiles now changed [w h]]
  (when-let [^java.util.BitSet cells (derived/changed [tiles] [now])]
    (let [w (long w) h (long h)]
      (doseq [[_ old new] changed, e [old new]
              :when (and e (= :building (:kind e)))
              [x y] (entity/footprint e)
              :let [x (long x) y (long y)]
              :when (and (< -1 x w) (< -1 y h))]
        (.set cells (int (+ x (* w y)))))
      (derived/round cells w h))))

(defn- begun
  "A plan of which nothing is painted. No thing has a look yet, for that takes a while when there
   are many: it gets one when it is painted, and until then its blocks are due anyway."
  [index from]
  (let [all (set (range (count (:blocks index))))]
    {:index index :from from :looks {} :due all :blank all}))

(defn caught-up
  "`plan` (nil for none) as it is for `world`. `art` is another object when all art was made anew."
  [plan world art]
  (let [index (blocks/of world)
        from  [art (defs/content) (:size index)]
        dark  (dark-cells world)
        tiles (:tiles (:grid world))
        built (walls/built world)
        now   {:index index :dark dark :tiles tiles :built built}]
    (if-not (and plan (every? true? (map identical? (butlast from) (:from plan))) (= (:size index) (peek (:from plan))))
      (merge (begun index from) now)
      (let [changed (volatile! [])
            again   (volatile! [])
            note    (fn [e] (vswap! again conj e))
            hidden? (gloom/hides? world)]
        (differs/each (:entities (:index plan)) (:entities index)
                      (fn [id old new] (when-not (= :pawn (:kind (or new old))) (vswap! changed conj [id old new]))))
        (when-not (and (identical? tiles (:tiles plan)) (identical? built (:built plan)))
          (each-in index :buildings (joined-anew (:tiles plan) tiles @changed (:size index))
                   #(when (walls/joins? (:graphic %)) (note %))))
        (when-not (identical? dark (:dark plan))
          (let [cells (derived/changed [(:dark plan)] [dark])]
            (doseq [on [:trees :buildings :upright]] (each-in index on cells note))))
        (as-> (merge plan now) plan
          (reduce (fn [plan [id old new]] (looked-at plan world hidden? id old new)) plan @changed)
          (reduce (fn [plan e] (looked-at plan world hidden? (:id e) e e)) plan @again))))))

(defn painted
  "`plan` once block `n` has its picture, of the things {:goods :standing} that are `in-block`."
  [plan world n {:keys [goods standing]}]
  (let [hidden? (gloom/hides? world)]
    (-> plan
        (update :due disj n)
        (update :blank disj n)
        (update :looks into (map (fn [e] [(:id e) (look world hidden? e)])) (concat goods standing)))))

(defn next-ones
  "The blocks that are due, those in the cells `view` first, and among them the nearest to its middle."
  [{:keys [index due]} [x0 y0 x1 y1 :as view]]
  (when (seq due)
    (let [seen (set (blocks/numbers index view))
          mx   (/ (+ (long x0) (long x1)) 2.0) my (/ (+ (long y0) (long y1)) 2.0)]
      (sort-by (fn [n]
                 (let [[bx0 by0 bx1 by1] (blocks/cells-of index n)]
                   [(if (seen n) 0 1)
                    (+ (abs (- (/ (+ (long bx0) (long bx1)) 2.0) mx)) (abs (- (/ (+ (long by0) (long by1)) 2.0) my)))
                    n]))
               due))))

(defn ready?
  "Is there a picture for every block in the cells `view`?"
  [{:keys [index blank]} view]
  (or (empty? blank) (not-any? blank (blocks/numbers index (zsort/expand-bounds view 0)))))
