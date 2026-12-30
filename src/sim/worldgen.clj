(ns sim.worldgen
  "Procedural map generation -- the GAME layer. Composes a pipeline of pure
   `state -> state` passes over the gridnoise core. Two phases:
     - terrain phase: passes that write ONLY the cell grid (base-pass, clearing-pass,
                      way-out-pass)
     - detail phase:  passes that read finished terrain: the roof over the mountains, the
                      ruins and the vault (places-pass, which also builds on it), all that
                      grows and lies there (scatter-pass), the colony's name

   state = {:world <world> :seed <long> :opts <map> :reachable <set-or-nil>}

   Determinism: all goes by the seed of the MAP, never by that of the game, which its people and
   their story come from: whoever chooses a place does not choose who lives there. Every pass derives
   a stream of its own from it, so they do not depend on each other's draws."
  (:require
   [gridnoise.noise :as noise]
   [gridnoise.grid  :as grid]
   [sim.defs        :as defs]
   [sim.flora       :as flora]
   [sim.fog         :as fog]
   [sim.places      :as places]
   [sim.plug        :as plug]
   [sim.rng         :as rng]
   [sim.tile        :as tile]
   [sim.roof        :as roof]
   [sim.entity      :as entity])
  (:import
   (java.util ArrayDeque)))

(set! *warn-on-reflection* true)

(def default-opts
  "Tuning knobs. Override any via the opts arg to `generate`."
  {:width 160 :height 160
   ;; lower freq -> larger, more coherent landmasses (mountain ranges, lakes) on
   ;; the bigger map, not fine scatter.
   :freq 0.06 :octaves 4 :persistence 0.5
   ;; terrain thresholds. Elevation drives water (low, and at its lowest too deep to
   ;; cross) and MOUNTAIN ROCK (high, :stone, impassable, mineable); moisture splits the
   ;; mid band into gravel/dirt/grass, tuned so GRASS dominates with dirt and
   ;; rocky-gravel as accents. :clearing-radius carves a guaranteed-open disc at map
   ;; center, where the colony starts.
   :deep-level 0.24 :water-level 0.30 :mountain-level 0.62 :moist-low 0.34 :moist-high 0.46
   :clearing-radius 7
   ;; the roof of a mountain follows its elevation, so much above :mountain-level: none over the
   ;; outermost rock, then thin rock, then overhead mountain. A patch of fewer cells than
   ;; :smallest-roof is none.
   :thin-roof-above 0.025 :thick-roof-above 0.087 :smallest-roof 20
   ;; what was here before (sim.places): [least most] ruins on 10,000 cells, and a vault on
   ;; a map of at least :vault-from cells.
   :ruins [1.2 2.8] :vault-from 10000
   ;; loose stone, in piles of :stone-stack.
   :stone-count 40 :stone-stack 8
   ;; what the colony brings along, in as few stacks as it takes, around the center.
   :supplies [[:food 50] [:wood 300]]})

;; --- terrain phase -------------------------------------------------------

(defn classify
  "Map an elevation + moisture sample to a terrain keyword. Elevation gates the
   extremes (low = :water, lowest = :deep-water, high = :stone mountain rock);
   moisture splits the mid band into gravel/dirt/grass. Rock and deep water are
   impassable, so they can fragment the open map: see clearing-pass and way-out-pass."
  [^double elev ^double moist {:keys [deep-level water-level mountain-level moist-low moist-high]}]
  (cond
    (< elev (double deep-level))      :deep-water
    (< elev water-level)              :water
    (>= elev (double mountain-level)) :stone
    (< moist moist-low)               :gravel
    (< moist moist-high)              :dirt
    :else                             :grass))

;; Each pass draws from a stream of its own. Seeds that are only next to each other will not do: the
;; wetness of one map would be the height of the next.
(def ^:private ^:const elevation-salt 1)
(def ^:private ^:const moisture-salt  2)
(def ^:private ^:const scatter-salt   1000)
(def ^:private ^:const name-salt      2000)
(def ^:private ^:const places-salt    3000)     ; caves.caves has 4000

(defn- elevation
  "The map's elevation, a fn of x and y: 0 to 1."
  [seed {:keys [freq octaves persistence]}]
  (noise/field {:seed (rng/derive-seed seed elevation-salt) :freq freq :octaves octaves :persistence persistence}))

(defn build-terrain-grid
  "Pure: produce the game grid {:width :height :tiles [...]} from noise.
   Uses gridnoise to make the shape, then renames :cells -> :tiles for the
   game world (the only naming bridge between core and game)."
  [seed {:keys [width height freq octaves persistence] :as opts}]
  (let [elev  (elevation seed opts)
        moist (noise/field {:seed (rng/derive-seed seed moisture-salt) :freq freq
                            :octaves octaves :persistence persistence})
        g     (grid/generate width height
                             (fn [x y] (classify (elev x y) (moist x y) opts)))]
    {:width width :height height :tiles (:cells g)}))

(defn base-pass
  "Terrain phase: write the cell grid from noise. Reads/writes only :world's
   :grid, nothing entity-related. Invokes (:on-phase opts) with :terrain
   before starting if present, the optional progress hook the screens layer
   uses for phase-by-phase reporting."
  [state]
  (when-let [cb (:on-phase (:opts state))] (cb :terrain))
  (assoc-in state [:world :grid]
            (build-terrain-grid (:seed state) (:opts state))))

(defn clearing-pass
  "Connectivity guard (terrain phase): carve a guaranteed-OPEN clearing at map
   center so colonists always land on open ground. Sets a radius `:clearing-radius` disc of cells around center to
   :grass. Pure state -> state, writes only :grid. Runs after base-pass (so it
   overrides whatever terrain the noise put at center) and before scatter-pass (so
   trees/items can decorate the cleared ground)."
  [state]
  (let [{:keys [width height] :as grid} (:grid (:world state))
        r  (long (:clearing-radius (:opts state) 6))
        cx (quot (long width) 2) cy (quot (long height) 2)
        cells (for [dy (range (- r) (inc r)) dx (range (- r) (inc r))
                    :let [x (+ cx (long dx)) y (+ cy (long dy))]
                    :when (and (<= (+ (* dx dx) (* dy dy)) (* r r))
                               (tile/in-bounds? width height x y))]
                [x y])
        grid' (reduce (fn [g [x y]] (tile/set-tile g x y :grass)) grid cells)]
    (assoc-in state [:world :grid] grid')))

(defn- beside
  "The indices of the cells side by side with cell `i` of a map."
  [^long i ^long width ^long height]
  (let [x (rem i width) y (quot i width)]
    (cond-> []
      (pos? x)               (conj (dec i))
      (< (inc x) width)      (conj (inc i))
      (pos? y)               (conj (- i width))
      (< (inc y) height)     (conj (+ i width)))))

(defn- way-out
  "Indices of the cells of the easiest way from the center to the edge of the map: the one
   that goes through the fewest `blocked` cells."
  [^booleans blocked ^long width ^long height]
  (let [start (+ (* width (quot height 2)) (quot width 2))
        cost  (long-array (* width height) Long/MAX_VALUE)
        from  (long-array (* width height) -1)
        queue (doto (ArrayDeque.) (.add start))]
    (aset cost start 0)
    (loop []
      (let [i (long (.poll queue)) near (beside i width height)]
        (if (< (count near) 4)
          (take-while #(not (neg? (long %))) (iterate #(aget from (int %)) i))
          (do (doseq [n near]
                (let [n (long n) c (+ (aget cost i) (if (aget blocked n) 1 0))]
                  (when (< c (aget cost n))
                    (aset cost n c)
                    (aset from n i)
                    ;; an open cell costs nothing, so it is looked at before all others
                    (if (aget blocked n) (.addLast queue n) (.addFirst queue n)))))
              (recur)))))))

(defn way-out-pass
  "Connectivity guard (terrain phase): from the clearing one can always walk to the edge of
   the map, where new people come in. When mountains or deep water close it in, a gap one
   cell wide is opened where they are thinnest."
  [state]
  (update-in state [:world :grid]
             (fn [{:keys [width height tiles] :as grid}]
               (let [blocked (boolean-array (map (complement tile/passable?) tiles))]
                 (reduce (fn [g i]
                           (if (aget blocked i)
                             (update g :tiles update i #(if (tile/opaque? %) :gravel :water))
                             g))
                         grid
                         (way-out blocked width height))))))

;; --- detail phase --------------------------------------------------------

(defn- shuffle-with
  "Deterministic Fisher-Yates using a seeded java.util.Random."
  [^java.util.Random rng coll]
  (let [arr (object-array coll)]
    (loop [i (dec (alength arr))]
      (if (pos? i)
        (let [j   (.nextInt rng (inc i))
              tmp (aget arr i)]
          (aset arr i (aget arr j))
          (aset arr j tmp)
          (recur (dec i)))
        (vec arr)))))

(defn- tiles-of
  "All [x y] coords whose terrain == kind, row-major (deterministic order)."
  [grid kind]
  (vec (for [y (range (:height grid)) x (range (:width grid))
             :when (= kind (tile/tile-at grid x y))]
         [x y])))

(defn- built-up
  "The cells where nothing grows or lies by chance: those of a ruin's walls and what is in it,
   and those under its roof."
  [{:keys [grid roof-grid] :as world}]
  (into (into #{} (mapcat entity/footprint) (concat (entity/buildings world) (entity/trees world)))
        (when roof-grid
          (for [y (range (:height grid)) x (range (:width grid))
                :when (and (tile/passable? (tile/tile-at grid x y)) (roof/roofed? world x y))]
            [x y]))))

(defn- scatter-stone
  "Loose stone on the gravel."
  [world rng {:keys [stone-count stone-stack]}]
  (let [grid  (:grid world)
        taken (built-up world)]
    (->> (tiles-of grid :gravel)
         (remove (fn [[x y :as cell]] (or (fog/fogged? grid x y) (taken cell))))
         (shuffle-with rng)
         (take stone-count)
         (reduce (fn [w pos] (entity/add-entity w (entity/make-item :stone pos stone-stack))) world))))

(defn- stamp!
  "Set every cell of `near` within `radius` of [x y]."
  [^booleans near {:keys [width height]} [x y] radius]
  (let [reach (long radius) x (long x) y (long y)]
    (doseq [dy (range (- reach) (inc reach)) dx (range (- reach) (inc reach))
            :let  [dx (long dx) dy (long dy)]
            :when (and (<= (+ (* dx dx) (* dy dy)) (* reach reach))
                       (tile/in-bounds? width height (+ x dx) (+ y dy)))]
      (aset near (tile/idx width (+ x dx) (+ y dy)) true))))

(defn- plant
  "Everything that grows wild, as much of it as belongs on the land, from saplings to full
   grown. Each empty cell of soil is asked once (sim.flora/wild-plant), in random order, so
   that woods form around what already stands."
  [world ^java.util.Random rng]
  (let [{:keys [width height] :as grid} (:grid world)
        kinds (flora/wild-plants)
        wild  (update-vals (into {} kinds) :wild)
        near  (update-vals wild (fn [_] (boolean-array (* (long width) (long height)))))
        taken (into (built-up world) (map :pos) (entity/items world))
        cells (for [y (range height) x (range width)
                    :when (and (pos? (flora/soil (tile/tile-at grid x y)))
                               (not (taken [x y]))
                               (not (fog/fogged? grid x y)))]
                [x y])]
    (loop [[[x y :as cell] & more] (shuffle-with rng cells)
           belong 0.0                    ; how many plants the cells asked so far should have
           counts {}
           world  world]
      (if (nil? cell)
        world
        (let [terrain (tile/tile-at grid x y)
              belong  (+ belong (flora/soil terrain))
              crowd   (fn [id] (/ (double (get counts id 0))
                                  (max 1.0 (* belong (double (:share (wild id)))))))
              near?   (fn [id] (aget ^booleans (near id) (tile/idx width x y)))
              id      (flora/wild-plant kinds terrain crowd near? (.nextDouble rng))]
          (if (nil? id)
            (recur more belong counts world)
            (let [growth (min 1.0 (+ flora/sprout-growth (* 1.35 (.nextDouble rng))))]
              (when-let [r (:cluster-radius (wild id))]
                (stamp! (near id) grid cell r))
              (recur more belong (update counts id (fnil inc 0))
                     (entity/add-entity world (entity/make-flora id cell growth))))))))))

(defn- unload
  "What the colony brought along, in full stacks on free cells of the clearing."
  [world rng {:keys [supplies clearing-radius]}]
  (let [{:keys [width height] :as grid} (:grid world)
        taken  (into #{} (map :pos) (entity/all-entities world))
        r      (dec (long clearing-radius))
        cells  (for [dy (range (- r) (inc r)) dx (range (- r) (inc r))
                     :let  [x (+ (quot (long width) 2) (long dx)) y (+ (quot (long height) 2) (long dy))]
                     :when (and (<= (+ (* dx dx) (* dy dy)) (* r r))
                                (tile/in-bounds? width height x y)
                                (tile/passable? (tile/tile-at grid x y))
                                (not (taken [x y])))]
                 [x y])
        stacks (for [[def-id n] supplies
                     units      (partition-all (entity/stack-limit {:def def-id}) (range n))]
                 [def-id (count units)])]
    (reduce (fn [w [[def-id n] cell]] (entity/add-entity w (entity/make-item def-id cell n)))
            world
            (map vector stacks (shuffle-with rng cells)))))

(defn scatter-pass
  "Detail phase: what is on the finished terrain: loose stone, all that grows wild, and the
   colony's supplies. Nothing is put where nobody can see it. Derives its own
   Random so it's independent of any other pass's draws. Invokes
   (:on-phase opts) with :detail before starting if present."
  [{:keys [world opts seed] :as state}]
  (when-let [cb (:on-phase opts)] (cb :detail))
  (let [rng (java.util.Random. (rng/derive-seed seed scatter-salt))]
    (assoc state :world (-> world
                            (scatter-stone rng opts)
                            (plant rng)
                            (unload rng opts)))))

(defn- patches
  "`cells`, a set of indices, as the groups that join side by side."
  [cells width height]
  (loop [left cells, found []]
    (if-let [start (first left)]
      (let [patch (loop [patch #{start}, edge [start]]
                    (let [more (into #{} (comp (mapcat #(beside % width height))
                                               (filter left)
                                               (remove patch))
                                     edge)]
                      (if (empty? more) patch (recur (into patch more) more))))]
        (recur (reduce disj left patch) (conj found patch)))
      found)))

(defn roof-pass
  "The natural roof: over rock, by how high up it is, so open at the rim of a mountain, then
   thin, then overhead mountain. It stays when the rock below is dug out. Runs AFTER the
   terrain phase has settled."
  [{:keys [seed opts] :as state}]
  (let [{:keys [width height tiles]} (:grid (:world state))
        {:keys [mountain-level thin-roof-above thick-roof-above smallest-roof]} opts
        elev   (elevation seed opts)
        roof   (fn [i t]
                 (when (tile/opaque? t)
                   (let [e (double (elev (rem (long i) (long width)) (quot (long i) (long width))))]
                     (cond (>= e (+ (double mountain-level) (double thick-roof-above))) :thick
                           (>= e (+ (double mountain-level) (double thin-roof-above)))  :thin))))
        cells  (into [] (map-indexed roof) tiles)
        scraps (->> (patches (into #{} (keep-indexed #(when %2 %1)) cells) width height)
                    (filter #(< (count %) (long smallest-roof))))]
    (assoc-in state [:world :roof-grid]
              {:width width :height height
               :cells (reduce #(assoc %1 %2 nil) cells (mapcat identity scraps))})))

(defn places-pass
  "Detail phase: what was here before the colony (sim.places). Runs AFTER roof-pass, which
   knows only of mountains, and before anything grows between the ruins."
  [{:keys [seed opts] :as state}]
  (update state :world places/settle (rng/derive-seed seed places-salt) opts))

(defn name-pass
  "Detail phase: christen the colony. A seeded pick from the :colony name pool
   (names.edn), so the same seed founds the same-named settlement. A missing
   pool keeps initial-world's default name: content degrades, never crashes."
  [state]
  (let [pool   (:names (defs/name-pool :colony))
        [nm _] (rng/pick (rng/derive-seed (:seed state) name-salt) pool)]
    (cond-> state nm (assoc-in [:world :colony-name] nm))))

;; --- pipeline ------------------------------------------------------------

(defn init-state
  "Build the initial pipeline state. The map is made by :ground-seed of the opts, or else by the one
   that the world has. The opt :seed is one number for a whole game, its people and its first map: it
   becomes the seed of the game, and that of the map comes from it. Both are kept in the world, and
   with them the options the map was :made-with."
  [world opts]
  (let [{:keys [seed ground-seed]} opts
        world (cond-> world
                seed        (assoc :rng-seed (long seed) :ground-seed (rng/derive-seed seed rng/ground))
                ground-seed (assoc :ground-seed (long ground-seed)))
        opts  (merge default-opts opts)]
    {:world (assoc world :made-with (dissoc opts :seed :ground-seed :on-phase :passes))
     :seed (:ground-seed world 0) :opts opts :reachable nil}))

;; The terrain phase and then the detail phase, in :order. A system adds a pass of its own at
;; the point :worldgen; a test or a tool gives others in the :passes opt.
(doseq [[order id pass] [[10 :base     base-pass]
                         [20 :clearing clearing-pass]
                         [30 :way-out  way-out-pass]
                         [40 :roof     roof-pass]
                         [50 :places   places-pass]
                         [60 :scatter  scatter-pass]
                         [70 :name     name-pass]]]
  (plug/add! :worldgen {:id id :order order :pass pass}))

(defn generate
  "Pure: (world opts) -> world'. Runs every pass plugged in at :worldgen (or opts :passes) by
   reducing each over the initial state."
  ([world] (generate world {}))
  ([world opts]
   (let [passes (:passes opts (map :pass (plug/entries :worldgen)))]
     (:world (reduce (fn [s pass] (pass s)) (init-state world opts) passes)))))
