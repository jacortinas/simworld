(ns places.places
  "What was here before the colony: ruins in the open, and one vault shut up in the rock.
   `settle` is a pass of worldgen; what each place is made of is content
   (places.edn), and so is what it sets off (triggers.triggers).

   RimWorld scatters up to 3 ruins on 10,000 cells and has an ancient danger on some maps.
   OURS: every map big enough has its vault, and no two ruins are alike before each kind has
   been used, so that there is always something to find.

   No place ever cuts the map in two: a ruin stands on open ground with open ground all
   round it, and a vault is only put where everybody can still get everywhere."
  (:require
   [clojure.spec.alpha :as s]
   [places.finds :as finds]
   [sim.area    :as area]
   [sim.cargo   :as cargo]
   [sim.defs    :as defs]
   [sim.entity  :as entity]
   [sim.pawngen :as pawngen]
   [sim.plug    :as plug]
   [sim.rng     :as rng]
   [sim.roof    :as roof]
   [sim.tile    :as tile])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(def ^:const ^:private ruin-from-start 9)     ; cells kept clear between the clearing and a ruin,
(def ^:const ^:private vault-from-start 18)   ; and a vault
(def ^:const ^:private ruins-apart 10)        ; cells between two places
(def ^:const ^:private from-edge 4)           ; cells between a place and the edge of the map
(def ^:const ^:private face 4)                ; cells of a vault's wall that can be walked up to

;; --- the lie of the land ---------------------------------------------------

(defn- walked
  "The cells one can walk to from the middle of the map in straight steps, `open?` being the
   ones that can be walked on, as [boolean-array how-many]."
  [^booleans open? ^long width ^long height]
  (let [seen  (boolean-array (alength open?))
        queue (ArrayDeque.)
        visit (fn [i] (let [i (int i)]
                        (when (and (aget open? i) (not (aget seen i)))
                          (aset seen i true)
                          (.add queue i))))]
    (visit (+ (* width (quot height 2)) (quot width 2)))
    (loop [n 0]
      (if-let [i (.poll queue)]
        (let [i (long i) x (rem i width) y (quot i width)]
          (when (pos? x)            (visit (dec i)))
          (when (< (inc x) width)   (visit (inc i)))
          (when (pos? y)            (visit (- i width)))
          (when (< (inc y) height)  (visit (+ i width)))
          (recur (inc n)))
        [seen n]))))

(defn- sums
  "Summed-area table of `flags`, a fn of a rectangle [x y w h] to how many of them are in it."
  [flags width height]
  (let [w1    (inc (long width))
        table (long-array (* w1 (inc (long height))))]
    (doseq [y (range 1 (inc (long height))) x (range 1 w1)]
      (let [x (long x) y (long y) i (+ (* y w1) x)]
        (aset table i (+ (if (flags (dec x) (dec y)) 1 0)
                         (- (+ (aget table (dec i)) (aget table (- i w1)))
                            (aget table (- i w1 1)))))))
    (fn [[x y w h]]
      (let [x (long x) y (long y) x2 (+ x (long w)) y2 (+ y (long h))]
        (+ (- (aget table (+ (* y2 w1) x2)) (aget table (+ (* y w1) x2)) (aget table (+ (* y2 w1) x)))
           (aget table (+ (* y w1) x)))))))

(defn- survey
  "What is where on the map of `world`: how many cells of a rectangle are :rock, and how many
   are :land, soil and gravel that people can walk to."
  [{:keys [grid]}]
  (let [{:keys [width height]} grid
        open?    (boolean-array (map tile/passable? (:tiles grid)))
        [seen n] (walked open? width height)
        ground?  (fn [x y] (let [t (tile/tile-at grid x y)]
                             (and (aget ^booleans seen (tile/idx width x y))
                                  (zero? (tile/avoid-cost t)))))]
    {:open? open? :seen seen :walked n
     :rock  (sums (fn [x y] (tile/opaque? (tile/tile-at grid x y))) width height)
     :land  (sums ground? width height)}))

(defn- area-size ^long [[_ _ w h]] (* (long w) (long h)))

(defn- far-from-start?
  "Are there `n` cells at least between `rect` and the clearing in the middle?"
  [{:keys [width height]} clearing rect n]
  (let [[cx cy]     [(quot (long width) 2) (quot (long height) 2)]
        [x y w h]   rect
        off         (fn [c from size]
                      (max 0 (- (long from) (long c)) (- (long c) (+ (long from) (long size) -1))))
        dx          (long (off cx x w))
        dy          (long (off cy y h))
        far         (+ (long clearing) (long n))]
    (> (+ (* dx dx) (* dy dy)) (* far far))))

(defn- spots
  "Every place on the map for the top left corner of a `w` by `h` rectangle."
  [{:keys [width height]} [w h]]
  (for [y (range from-edge (- (long height) (long h) from-edge -1))
        x (range from-edge (- (long width) (long w) from-edge -1))]
    [x y w h]))

(defn- in-pieces?
  "Would a solid thing on `rect` keep people from anywhere they can walk to now?"
  [{:keys [width height]} {:keys [open? seen walked] :as _survey} walk rect]
  (let [without (aclone ^booleans open?)
        covered (reduce (fn [n [x y]]
                          (let [i (tile/idx width x y)]
                            (aset without i false)
                            (if (aget ^booleans seen i) (inc (long n)) n)))
                        0 (area/cells rect))
        [_ n]   (walk without width height)]
    (< (long n) (- (long walked) (long covered)))))

;; --- the parts of a place --------------------------------------------------

(defn- between
  "A number between the two of `span`, both included, and seed'."
  [seed [least most]]
  (let [[n seed] (rng/next-int seed (inc (- (long most) (long least))))]
    [(+ (long least) (long n)) seed]))

(defn- ring
  "The cells along the edge of a rectangle, in the order one walks round it."
  [[x y w h]]
  (let [x (long x) y (long y) x2 (+ x (long w) -1) y2 (+ y (long h) -1)]
    (concat (for [i (range x x2)]     [i y])
            (for [j (range y y2)]     [x2 j])
            (for [i (range x2 x -1)]  [i y2])
            (for [j (range y2 y -1)]  [x j]))))

(defn- inner
  "The cells inside the walls of a rectangle."
  [rect]
  (area/cells (area/grow rect -1)))

(defn- standing
  "[wall cells, doorway, seed'] of a ruin on `rect` with `share` of its walls still up. They
   have fallen in stretches, not cell by cell, and the doorway is always open."
  [seed rect share]
  (let [round     (vec (ring rect))
        n         (count round)
        [door s]  (loop [seed seed]          ; never a corner
                    (let [[[x y :as c] s] (rng/pick seed round)
                          [rx ry w h]     rect]
                      (if (and (#{rx (+ (long rx) (long w) -1)} x) (#{ry (+ (long ry) (long h) -1)} y))
                        (recur (long s))
                        [c s])))
        [luck s]  (reduce (fn [[ls s] _] (let [[r s] (rng/next-double s)] [(conj ls r) s]))
                          [[] s] round)
        firmness  (fn [i] (reduce + (map #(double (nth luck (mod (+ (long i) (long %)) n))) [-1 0 1])))
        up        (->> (range n)
                       (sort-by (juxt (comp - firmness) identity))
                       (take (long (Math/round (* (double share) n))))
                       (map round)
                       (remove #{door}))]
    [(vec up) door s]))

(defn- pave
  "World with `share` of `cells` made `terrain`, and seed'."
  [world seed cells share terrain]
  (reduce (fn [[w seed] [x y]]
            (let [[r seed] (rng/next-double seed)]
              [(if (< (double r) (double share)) (update w :grid tile/set-tile x y terrain) w) seed]))
          [world seed] cells))

(defn- plant-rows
  "World with the garden of a ruin on `rect`: a row of one plant, then a row of the next, and
   seed'."
  [world seed rect plants share]
  (reduce (fn [[w seed] [_ y :as cell]]
            (let [[r seed] (rng/next-double seed)
                  row      (- (long y) (long (second rect)))]
              [(if (< (double r) (double share))
                 (entity/add-entity w (entity/make-flora (nth plants (mod row (count plants))) cell))
                 w)
               seed]))
          [world seed] (inner rect)))

(defn- gravestone
  "A gravestone at `cell`, with what it says as its :epitaph, and seed'."
  [seed cell]
  (let [[{:keys [name]} seed] (pawngen/generate seed)
        [line seed]           (rng/pick seed (:names (defs/name-pool :epitaph)))]
    [(assoc (entity/make-built :gravestone cell) :epitaph {:dead name :line line}) seed]))

(defn- crate
  "A crate at `cell` with what place `id` keeps in one, and seed'."
  [seed cell id]
  (let [spec         (:crate (defs/entry :place id))
        [goods seed] (cargo/rolls seed spec)]
    [(assoc (entity/make-built :old-crate cell)
            :holds (cond-> {:goods goods} (:notes spec) (assoc :notes id)))
     seed]))

(defn- farthest
  "The cell of `cells` that is the farthest from `from`."
  [cells [fx fy]]
  (last (sort-by (fn [[x y :as cell]]
                   [(+ (Math/abs (- (long x) (long fx))) (Math/abs (- (long y) (long fy)))) cell])
                 cells)))

(defn- set-off
  "World with the triggers of place `id` on `rect`; `more` goes into each."
  [world id rect more]
  (update world :triggers (fnil into [])
          (for [{:keys [script around]} (:scripts (defs/entry :place id))]
            (merge {:script script :place rect :area (area/grow rect around)} more))))

(defn- roof-over
  "World with some roof over every cell of `rect`; a mountain that is there already stays."
  [world rect]
  (reduce (fn [w [x y]] (if (roof/roofed? w x y) w (roof/set-roof-in w x y :thin)))
          world (area/cells rect)))

;; --- places ----------------------------------------------------------------

(defn put-ruin
  "World with ruin `id` standing on `rect`."
  [world id rect seed]
  (let [{:keys [floor roofed? soil plants planted grave?] :as place} (defs/entry :place id)
        [share seed]     (rng/next-double seed)
        [least most]     (:standing place)
        share            (+ (double least) (* (double share) (- (double most) (double least))))
        [walls door seed] (standing seed rect share)
        world            (reduce #(entity/add-entity %1 (entity/make-built :old-wall %2)) world walls)
        [world seed]     (if soil (pave world seed (inner rect) 1 soil) [world seed])
        [world seed]     (pave world seed (cons door (inner rect)) floor :old-floor)
        [world seed]     (if plants (plant-rows world seed rect plants planted) [world seed])
        [thing seed]     (cond grave?         (gravestone seed (area/middle rect))
                               (:crate place) (crate seed (farthest (inner rect) door) id)
                               :else          [nil seed])
        {:keys [dead line]} (:epitaph thing)]
    (-> (cond-> world
          roofed? (roof-over rect)
          thing   (entity/add-entity thing))
        (set-off id rect (cond-> {:targets [(or (:pos thing) (area/middle rect))]}
                           dead (assoc :params {:dead dead :epitaph line}))))))

(def ^:private numbers ["No casket" "One casket" "Two caskets" "Three caskets" "Four caskets" "Five caskets"])

(defn put-vault
  "World with vault `id` in the rock on `rect`, shut. What is inside is in its triggers until
   somebody has seen it: nobody should know from the minimap what is in a mountain."
  [world id rect seed]
  (let [{:keys [wall caskets sleepers]} (defs/entry :place id)
        room         (area/grow rect -1)
        [x y w h]    room
        [n seed]     (between seed caskets)
        n            (min (long n) (quot (inc (long w)) 2))      ; one cell between two of them
        [who seed]   (finds/roll-sleepers seed n sleepers)
        left         (+ (long x) (quot (- (long w) (dec (* 2 n))) 2))
        row          (for [[i sleeper] (map-indexed vector who)]
                       (assoc (entity/make-built :casket [(+ left (* 2 (long i))) (inc (long y))])
                              :group rect
                              :holds {:sleeper sleeper :seed (rng/derive-seed seed i)}))
        [box _]      (crate seed [(+ (long x) (quot (long w) 2)) (+ (long y) (long h) -2)] id)
        world        (reduce (fn [w [cx cy]] (update w :grid tile/set-tile cx cy wall)) world (ring rect))
        world        (reduce (fn [w [cx cy]] (update w :grid tile/set-tile cx cy :vault-floor)) world (inner rect))]
    (-> (roof-over world rect)
        (set-off id rect {:targets [(area/middle rect)]
                          :params  {:caskets (nth numbers n)}})
        (update :triggers (partial mapv (fn [{:keys [script] :as t}]
                                          (if (and (= rect (:place t))
                                                   (some #(= :bring (:do %)) (:does (defs/entry :script script))))
                                            (assoc t :bring (conj (vec row) box))
                                            t)))))))

;; --- where -----------------------------------------------------------------

(defn- walls-to-walk-up-to
  "The most cells along one side of `rect` that border on land people can walk to."
  ^long [{:keys [land]} [x y w h]]
  (let [x (long x) y (long y) w (long w) h (long h)]
    (long (max (long (land [x (dec y) w 1])) (long (land [x (+ y h) w 1]))
               (long (land [(dec x) y 1 h])) (long (land [(+ x w) y 1 h]))))))

(defn- vault-spot
  "[rect seed'] for vault `id`: in the rock, with a wall that can be walked up to. The more
   rock the better; out in the open when there is no rock. nil on a map without room."
  [{:keys [grid]} clearing id seed]
  (let [{:keys [rock land] :as survey} (survey {:grid grid})
        fits  (fn [share]
                (fn [size]
                  (filterv (fn [rect]
                             (let [stone (long (rock rect))]
                               (and (= (area-size rect) (+ stone (long (land rect))))   ; no water, no caves
                                    (>= stone (* (double share) (area-size rect)))
                                    (<= (long face) (walls-to-walk-up-to survey rect))
                                    (far-from-start? grid clearing rect vault-from-start))))
                           (spots grid size))))
        [sizes seed] (rng/shuffle seed (:sizes (defs/entry :place id)))]
    (some (fn [share]
            (some (fn [size]
                    (let [[tries seed] (rng/shuffle seed ((fits share) size))]
                      (when-let [rect (first (remove #(in-pieces? grid survey walked %) (take 12 tries)))]
                        [rect seed])))
                  sizes))
          [0.8 0.6 0.4 0.0])))

(defn- ruin-spots
  "Every rectangle of `size` that has open land under it and all round it, and room to the
   clearing and to `others`."
  [{:keys [grid]} {:keys [land]} clearing size others]
  (filterv (fn [rect]
             (let [round (area/grow rect 1)]
               (and (= (area-size round) (long (land round)))
                    (far-from-start? grid clearing rect ruin-from-start)
                    (not-any? (fn [[ox oy ow oh]]
                                (let [[x y w h] (area/grow rect ruins-apart)]
                                  (and (< (long x) (+ (long ox) (long ow))) (< (long ox) (+ (long x) (long w)))
                                       (< (long y) (+ (long oy) (long oh))) (< (long oy) (+ (long y) (long h))))))
                              others))))
           (spots grid size)))

(defn- kinds
  "The ids of the places that are, or are not, :sealed?."
  [sealed?]
  (sort (filter #(= sealed? (boolean (:sealed? (defs/entry :place %)))) (defs/ids :place))))

(defn settle
  "World with everything that was here before. `opts`: :clearing-radius, :ruins [least most]
   on 10,000 cells, and :vault-from, the number of cells a map needs to have a vault."
  [world seed {:keys [clearing-radius ruins vault-from]}]
  (let [{:keys [width height]} (:grid world)
        cells        (* (long width) (long height))
        [vault seed] (rng/pick seed (when (<= (long vault-from) cells) (kinds true)))
        [spot seed]  (or (when vault (vault-spot world clearing-radius vault seed)) [nil seed])
        world        (cond-> world spot (put-vault vault spot (rng/derive-seed seed 1)))
        [share seed] (rng/next-double seed)
        [least most] ruins
        n            (Math/round (* (/ cells 10000.0)
                                    (+ (double least) (* (double share) (- (double most) (double least))))))
        survey       (survey world)
        decks        (reduce (fn [[deck seed] _]
                               (let [[more seed] (rng/shuffle seed (kinds false))] [(into deck more) seed]))
                             [[] seed] (range (inc (quot n (max 1 (count (kinds false)))))))
        [deck seed]  decks]
    (first
     (reduce (fn [[world seed others] id]
               (let [sides       (:sides (defs/entry :place id))
                     [w seed]    (between seed sides)
                     [h seed]    (between seed sides)
                     [rect seed] (rng/pick seed (ruin-spots world survey clearing-radius [w h] others))]
                 (if rect
                   [(put-ruin world id rect seed) (rng/derive-seed seed (count others)) (conj others rect)]
                   [world seed others])))
             [world seed (if spot [spot] [])]
             (take n deck)))))

;; --- on a new map -------------------------------------------------------------

(def ^:private usual
  "[least most] ruins on 10,000 cells, and a vault on a map of at least :vault-from cells. The options of worldgen
   can say otherwise."
  {:ruins [1.2 2.8] :vault-from 10000})

(defn- places-pass
  "What was here before the colony. After the roof, which knows only of mountains, and before anything grows
   between the ruins. What it went by is noted with the other options of the map."
  [{:keys [seed opts] :as state}]
  (let [opts (merge usual opts)]
    (-> state
        (update-in [:world :made-with] merge (select-keys opts (keys usual)))
        (update :world settle (rng/derive-seed seed 3000) opts))))

(plug/add! :worldgen {:id :places :order 50 :pass places-pass})

;; --- its content --------------------------------------------------------------

(s/def ::share     :sim.defs/share)
(s/def ::span      (s/and (s/tuple nat-int? nat-int?) #(apply <= %)))
(s/def ::sides     ::span)
(s/def ::caskets   ::span)
(s/def ::standing  (s/and (s/tuple ::share ::share) #(apply <= %)))
(s/def ::floor     ::share)
(s/def ::planted   ::share)
(s/def ::roofed?   boolean?)
(s/def ::grave?    boolean?)
(s/def ::sealed?   boolean?)
(s/def ::notes     string?)
(s/def ::soil      keyword?)
(s/def ::wall      keyword?)
(s/def ::plants    (s/coll-of keyword? :kind vector? :min-count 1))
(s/def ::sizes     (s/coll-of :sim.defs/size :kind vector? :min-count 1))
(s/def ::sleepers  (s/map-of #{:empty :well :hurt :dead} pos?))
(s/def ::rolls     pos-int?)
(s/def ::crate     (s/keys :req-un [:sim.defs/contents :sim.defs/budget :sim.defs/stack :sim.defs/max-stacks ::rolls] :opt-un [::notes]))
(s/def ::script    keyword?)
(s/def ::around    nat-int?)
(s/def ::scripts   (s/coll-of (s/keys :req-un [::script ::around]) :kind vector? :min-count 1))
(s/def ::place
  (s/or :sealed (s/and #(:sealed? %)
                       (s/keys :req-un [::sizes ::wall ::caskets ::sleepers ::crate ::scripts] :opt-un [::sealed?]))
        :ruin   (s/and #(not (:sealed? %))
                       (s/keys :req-un [::sides ::standing ::floor ::scripts]
                               :opt-un [::roofed? ::soil ::plants ::planted ::grave? ::crate]))))

(defs/add-category! :place ::place)
(defs/add-leads! {[:place :soil]                 :terrain
                  [:place :wall]                 :terrain
                  [:place :plants]               :thing
                  [:place :crate :contents :key] :thing
                  [:place :scripts :script]      :script})
