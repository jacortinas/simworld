(ns sim.caves
  "Caves: winding tunnels in every mountain with room for one, dark inside (sim.gloom), with
   mushrooms that shine in there, and at the far end of the longest what is left of somebody
   who went in before.

   RimWorld's caves, dug by its rules (MapGenCavesUtility): a tunnel starts at the edge of the
   rock, narrows as it goes, winds, and now and then sends out a branch. An open one is there
   to walk into; a closed one starts deep inside, never comes out, and nobody knows of it until
   somebody digs into it.
   OURS: only some of its maps have caves, and all of ours with a mountain big enough; and as
   our mountains are smaller, a tunnel keeps inside instead of coming out on the other side,
   and winds more. The mushrooms are picked and grow again, where RimWorld's are gone. A ripe one shines and a
   picked one does not, so whoever eats the light sits in the dark."
  (:require
   [gridnoise.noise :as noise]
   [sim.curve       :as curve]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.finds       :as finds]
   [sim.flora       :as flora]
   [sim.fog         :as fog]
   [sim.gloom       :as gloom]
   [sim.light       :as light]
   [sim.plug        :as plug]
   [sim.rng         :as rng]
   [sim.roof        :as roof]
   [sim.tile        :as tile]
   [sim.trigger     :as trigger])
  (:import
   (java.util ArrayDeque Random)))

(set! *warn-on-reflection* true)

(def ^:const ^:private rock-for-a-cave 300)      ; cells of rock a mountain needs to have any
(def ^:const ^:private open-tunnels 0.00058)     ; per cell of rock
(def ^:const ^:private closed-tunnels 0.00025)
(def ^:const ^:private most-open 3)
(def ^:const ^:private narrows 0.034)            ; cells of width lost with each cell dug
(def ^:const ^:private narrowest 1.4)
(def ^:const ^:private bends 24.0)               ; degrees a tunnel turns in one cell, at most
(def ^:const ^:private mouth 5)                  ; cells from where on it keeps inside of the mountain
(def ^:const ^:private branches 0.02)            ; the chance of a branch to each side, per cell
(def ^:const ^:private branch-after 10)          ; cells
(def ^:const ^:private branch-room 18)           ; cells of rock a branch needs ahead of it
(def ^:const ^:private shortest 8)               ; cells of way that are worth calling a cave
(def ^:const ^:private from-edge 3)              ; cells between a mouth and the edge of the map

(def ^:private width-by-rock
  "Cells of rock in the mountain -> how wide its tunnels start."
  [[100 2.0] [300 4.0] [3000 5.5]])

;; ---------------------------------------------------------------------------
;; Where the rock is
;; ---------------------------------------------------------------------------

(defn- mountains
  "The mountains of `grid`, each the set of its cells, the biggest first."
  [{:keys [width height] :as grid}]
  (let [rock? (fn [x y] (= :stone (tile/tile-at grid x y)))
        done  (boolean-array (* (long width) (long height)))
        flood (fn [x y]
                (let [queue (doto (ArrayDeque.) (.add [x y]))]
                  (aset done (tile/idx width x y) true)
                  (loop [cells (transient #{})]
                    (if-let [[cx cy :as cell] (.poll queue)]
                      (do (doseq [[nx ny] (tile/neighbors-4 grid cx cy)
                                  :let [i (tile/idx width nx ny)]
                                  :when (and (rock? nx ny) (not (aget done i)))]
                            (aset done i true)
                            (.add queue [nx ny]))
                          (recur (conj! cells cell)))
                      (persistent! cells)))))]
    (->> (for [y (range height) x (range width)
               :when (and (rock? x y) (not (aget done (tile/idx width x y))))]
           (flood x y))
         (filterv #(<= (long rock-for-a-cave) (count %)))
         (sort-by (juxt (comp - count) #(first (sort %))))
         vec)))

(defn- cell-at [x y] [(long (Math/floor (double x))) (long (Math/floor (double y)))])

(defn- ahead
  "[x y] a distance of `d` on in direction `deg`."
  [[x y] deg d]
  (let [a (Math/toRadians (double deg))]
    [(+ (double x) (* (double d) (Math/cos a))) (+ (double y) (* (double d) (Math/sin a)))]))

(defn- rock-ahead
  "How many cells of `rock` lie one after another from `cell` in direction `deg`, up to `most`."
  ^long [rock [x y] deg most]
  (let [from [(+ 0.5 (double x)) (+ 0.5 (double y))]]
    (long (or (first (remove #(contains? rock (apply cell-at (ahead from deg %))) (range (inc (long most)))))
              most))))

(defn- between ^double [^Random rnd lo hi]
  (+ (double lo) (* (.nextDouble rnd) (- (double hi) (double lo)))))

(defn- pick [^Random rnd coll] (nth coll (.nextInt rnd (count coll))))

;; ---------------------------------------------------------------------------
;; Digging. A cave is {:cells #{cell ...} :way [cell ...]}, the way being the middle of the
;; main tunnel from its mouth to its end.
;; ---------------------------------------------------------------------------

(defn- disc
  "The cells within `r` of `cell`."
  [[x y] r]
  (let [n (long (Math/ceil (double r)))]
    (for [dy (range (- n) (inc n)) dx (range (- n) (inc n))
          :when (<= (Math/hypot (double dx) (double dy)) (double r))]
      [(+ (long x) (long dx)) (+ (long y) (long dy))])))

(defn- fits?
  "Would a tunnel `width` wide at point `at` keep a wall of rock all round it?"
  [rock at width]
  (every? rock (disc (apply cell-at at) (+ 1.5 (/ (double width) 2.0)))))

(defn- clear-of?
  "Is there a wall between point `at` and the older part of the `way` that led there?"
  [way [x y] width]
  (let [near (+ 2.5 (double width))]
    (every? (fn [[wx wy]] (< near (Math/hypot (- (double x) (double wx) 0.5) (- (double y) (double wy) 0.5))))
            (subvec way 0 (max 0 (- (count way) (long (Math/ceil (* 2.0 near)))))))))

(defn- steered
  "The direction nearest to `deg` in which a tunnel at `at` stays inside of `rock` for its next
   steps, and out of its own `way`; nil when there is none."
  [rock way at deg width]
  (first (filter (fn [d]
                   (let [next (ahead at d 3.0)]
                     (and (fits? rock (ahead at d 1.0) width) (fits? rock next width) (clear-of? way next width))))
                 (map #(+ (double deg) (double %)) [0 -12 12 -24 24 -36 36 -50 50 -65 65 -80 80]))))

(declare dig)

(defn- branch
  "`cave` with a side tunnel, where there is room for one, dug out of `rock` from `cell`."
  [cave ^Random rnd rock cell deg width turn bend]
  (let [ways (vec (repeatedly 6 #(+ (double deg) (* (double turn) (between rnd 40 90)))))
        best (apply max-key #(rock-ahead rock cell % 50) ways)]
    (if (< (rock-ahead rock cell best 50) (long branch-room))
      cave
      (update cave :cells into
              (:cells (dig rnd rock cell best (- (double width) (between rnd 0.2 0.4)) (:cells cave) bend))))))

(defn- dig
  "A tunnel through `rock` from cell `start` in direction `deg`. `dug` is what is open already:
   it ends where it runs into that, unless that is where it comes from. Once it is well inside
   it never comes out again: it steers along the edge, and ends where it cannot."
  [^Random rnd rock [sx sy] deg width dug bend]
  (loop [at    [(+ 0.5 (double sx)) (+ 0.5 (double sy))]
         deg   (double deg)
         width (double width)
         n     0
         left  #{1 -1}                      ; the sides it has not sent a branch to yet
         cave  {:cells #{} :way []}]
    (let [cell (apply cell-at at)
          room (filter rock (disc cell (/ width 2.0)))
          met? (and (< 6 n) (some #(and (contains? dug %) (not (contains? (:cells cave) %))) room))]
      (if-not (contains? rock cell)
        cave
        (let [cave (-> cave (update :cells into room) (update :way conj cell))
              deg  (+ deg (* (double bends) (double (bend sx sy n))))
              deg  (if (< n (long mouth)) deg (steered rock (:way cave) at deg width))]
          (if (or met? (nil? deg) (< width (double narrowest)))
            cave
            (let [off  (when (and (<= (long branch-after) n) (< (+ (double narrowest) 0.4) width))
                         (first (filter (fn [_] (< (.nextDouble rnd) (double branches))) (sort left))))
                  cave (if off (branch cave rnd rock cell deg width off bend) cave)
                  next (ahead at deg 1.0)
                  ;; a step past a corner would leave two cells that touch at a point only
                  [cx _] cell
                  [_ ny] (apply cell-at next)
                  cave (cond-> cave (contains? rock [cx ny]) (update :cells conj [cx ny]))]
              (recur next (double deg) (- width (double narrows)) (inc n) (cond-> left off (disj off)) cave))))))))

(defn- how-many
  "`x` rounded up or down, the likelier the nearer, and at most `most`."
  ^long [^Random rnd x most]
  (min (long most) (long (Math/floor (+ (double x) (.nextDouble rnd))))))

(defn- edge
  "The cells of mountain `rock` where a tunnel can begin: beside open land of `grid` that the
   colony can see."
  [{:keys [width height] :as grid} rock]
  (let [lo (long from-edge)
        hi (fn [n] (- (long n) lo 1))]
    (filterv (fn [[x y]]
               (and (<= lo (long x) (long (hi width))) (<= lo (long y) (long (hi height)))
                    (some (fn [[nx ny]]
                            (and (tile/passable? (tile/tile-at grid nx ny)) (not (fog/fogged? grid nx ny))))
                          (tile/neighbors-4 grid x y))))
             (sort rock))))

(defn- away
  "How far `cell` is from the nearest of `cells`, up to 40."
  ^double [[x y] cells]
  (reduce (fn [^double d [cx cy]] (min d (Math/hypot (- (double x) (double cx)) (- (double y) (double cy)))))
          40.0 cells))

(defn- caves-of
  "The caves dug into mountain `rock`: [{:cells :way :closed?} ...]."
  [^Random rnd grid rock bend at-least]
  (let [n       (count rock)
        widest  (curve/at width-by-rock n)
        width   #(between rnd (* 0.8 widest) widest)
        mouths  (edge grid rock)
        inside  (vec (sort rock))
        some-of (fn [share most] (how-many rnd (* n (between rnd 0.9 1.1) (double share)) most))
        open    (if (seq mouths) (max (long at-least) (long (some-of open-tunnels most-open))) 0)
        closed  (some-of closed-tunnels 1)
        dug     (fn [caves] (into #{} (mapcat :cells) caves))
        ;; ten places, the ones farthest from what is there first, each with its way in
        starts  (fn [caves from]
                  (->> (repeatedly 10 #(pick rnd from))
                       (sort-by #(- (away % (mapcat :way caves))))
                       (mapv (fn [cell] [cell (apply max-key #(rock-ahead rock cell % 40) (range 0 360 45))]))))
        ;; several are tried, and the longest is dug
        longest (fn [caves from rock]
                  (let [all (dug caves)]
                    (->> (take 5 (starts caves from))
                         (map (fn [[cell deg]] (dig rnd rock cell deg (width) all bend)))
                         (sort-by (comp count :way)) last)))
        add     (fn [caves cave] (cond-> caves (< (long shortest) (count (:way cave))) (conj cave)))
        caves   (reduce (fn [caves _] (add caves (longest caves mouths rock))) [] (range open))]
    (reduce (fn [caves _]
              (add caves (assoc (longest caves inside (reduce disj rock (dug caves))) :closed? true)))
            caves (range closed))))

;; ---------------------------------------------------------------------------
;; What is in them
;; ---------------------------------------------------------------------------

(defn- mushrooms
  "[def-id def] of all that grows in caves, in a fixed order."
  []
  (sort-by first (filter (comp :cave val) (defs/all :thing))))

(defn- grow-mushrooms
  "World with mushrooms in the dark parts of `cells`: in groups, as they grow."
  [world ^Random rnd cells]
  (let [dark    (filterv (fn [[x y]] (<= 2 (gloom/level world x y))) (sort cells))
        kinds   (mushrooms)
        weights (mapv (comp double :share :cave val) kinds)
        kind    (fn []
                  (loop [left (* (.nextDouble rnd) (double (reduce + weights))) [[id _] & more] kinds [w & ws] weights]
                    (if (or (empty? more) (< left (double w))) id (recur (- left (double w)) more ws))))
        groups  (if (seq dark) (long (Math/ceil (/ (count dark) (double (defs/rule :cells-per-mushroom-group))))) 0)
        dark?   (set dark)]
    (first
     (reduce (fn [[w taken] _]
               (let [middle (pick rnd dark)
                     id     (kind)
                     {:keys [group radius]} (:cave (defs/thing id))
                     spots  (filterv #(and (dark? %) (not (taken %))) (disc middle radius))
                     spots  (take (+ (long (first group)) (.nextInt rnd (inc (- (long (second group)) (long (first group))))))
                                  (repeatedly (count spots) #(pick rnd spots)))]
                 (reduce (fn [[w taken] cell]
                           [(entity/add-entity w (entity/make-flora id cell (min 1.0 (between rnd 0.4 1.6))))
                            (conj taken cell)])
                         [w taken] (distinct spots))))
             [world #{}] (range groups)))))

(defn- leave-behind
  "World with what somebody left at the end of `cave`, and a word for whoever walks in."
  [world seed {:keys [way]}]
  (let [end        (peek way)
        [goods _]  (finds/roll-goods seed (defs/entry :cave :left-behind))
        in         (nth way (min 6 (dec (count way))))
        round      (fn [[x y] n] (trigger/grow [x y 1 1] n))
        trigger    (fn [script cell n] {:script script :place (round cell 0) :area (round cell n) :targets [cell]})]
    (-> world
        (entity/add-entity (assoc (entity/make-built :old-crate end) :holds {:goods goods}))
        (update :triggers (fnil into []) [(trigger :cave-found in 1) (trigger :cave-end end 2)]))))

(defn- open-up
  "World with `cells` dug out. They keep the roof that was over the rock; and where there was
   none, near the rim of the mountain, they get one, all but the mouth, or daylight would fall
   into the middle of a cave."
  [world cells]
  (let [world   (update world :grid
                        (fn [g] (reduce (fn [g [x y]] (tile/set-tile g x y :rough-stone)) g (sort cells))))
        inside? (fn [[x y]]
                  (every? (fn [cell] (or (contains? cells cell) (apply light/stops? world cell)))
                          (for [dy [-1 0 1] dx [-1 0 1]] [(+ (long x) (long dx)) (+ (long y) (long dy))])))
        open?   (fn [[x y]] (nil? (roof/roof-at (:roof-grid world) x y)))]
    (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin)) world (filter #(and (open? %) (inside? %)) (sort cells)))))

(defn cave-pass
  "Worldgen: caves in every mountain that has room. After the mountains have their roof, which
   stays over what is dug out of them, and before the vault looks for solid rock."
  [{:keys [world seed] :as state}]
  (let [seed  (rng/derive-seed (long seed) 4000)
        rnd   (Random. seed)
        field (noise/field {:seed seed :freq 0.123 :octaves 4 :persistence 0.5})
        bend  (fn [sx sy n] (- (* 2.0 (double (field (+ (* 7.0 (double sx)) (double n)) (* 7.0 (double sy))))) 1.0))
        grid  (:grid world)
        caves (into [] (mapcat (fn [[i rock]] (caves-of rnd grid rock bend (if (zero? (long i)) 1 0))))
                    (map-indexed vector (mountains grid)))
        long-one (last (sort-by (juxt (comp count :way) (comp first :way)) (remove :closed? caves)))
        cells (into #{} (mapcat :cells) caves)
        world (open-up world cells)]
    (assoc state :world
           (cond-> world
             (and long-one (< 14 (count (:way long-one)))) (leave-behind seed long-one)
             ;; not where they would show the crate to whoever has not been there
             (seq cells) (grow-mushrooms rnd (remove #(< (away % [(peek (:way long-one [[-99 -99]]))]) 8.0) cells))))))

(defn- glows
  "The mushrooms that shine: a young one does not, nor one that was picked."
  [world]
  (into [] (comp (filter flora/ripe?) (map light/light-of)) (light/shining world :tree)))

;; ---------------------------------------------------------------------------

(defs/add-category! :cave map?)
(defs/add-content! "defs/caves.edn")

(plug/add! :light {:id :mushrooms :lights glows})
(plug/add! :worldgen {:id :caves :order 45 :pass cave-pass})
