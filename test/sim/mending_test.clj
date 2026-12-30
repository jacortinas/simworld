(ns sim.mending-test
  "Every map that is mended (sim.derived) has to be what it would be if it were made anew, after
   any change to the world, and any other world asked about in between."
  (:require
   [clojure.test          :refer [deftest is]]
   [sim.derived           :as derived]
   [sim.entity            :as entity]
   [fire.fire              :as fire]
   [fire.firefighting      :as firefighting]
   [sim.fog               :as fog]
   [sim.gloom             :as gloom]
   [sim.heat              :as heat]
   [sim.light             :as light]
   [sim.pathgrid          :as pathgrid]
   [sim.regions           :as regions]
   [sim.render.contact    :as contact]
   [sim.render.lighting   :as lighting]
   [sim.render.rock       :as rock]
   [sim.render.roof-shade :as roof-shade]
   [sim.render.water      :as water]
   [sim.roof              :as roof]
   [sim.roof-plan         :as roof-plan]
   [sim.roof-support      :as roof-support]
   [sim.rooms             :as rooms]
   [sim.tile              :as tile]
   [sim.world             :as world]
   [sim.worldgen          :as worldgen])
  (:import
   (java.util Random)))

(def ^:private caches
  "All that the maps are kept in."
  (into (vec (vals @#'derived/standing-caches))
        [@#'pathgrid/cache @#'pathgrid/walking-cache @#'regions/cache @#'rooms/cache @#'rooms/shelter-cache
         @#'fog/cache @#'roof-support/cache @#'roof-support/joined-cache @#'roof-support/loose-cache
         @#'gloom/cache @#'roof-plan/enclosed-cache @#'light/standing
         @#'fog/fogged-cache @#'contact/terrain @#'rock/rocks-cache @#'rock/outlines @#'water/cache
         @#'roof-shade/shaded-cache @#'roof-shade/levels-cache @#'lighting/unknown-cache @#'lighting/known-cache @#'heat/cache
         @#'pathgrid/shunned-cache @#'pathgrid/planning-cache @#'fire/shunned @#'fire/by-cell @#'firefighting/home]))

(def ^:private maps
  "name -> (fn [world]) -> the map as plain data, or arrays."
  {:pathgrid pathgrid/for-world
   :walking  pathgrid/for-walking
   :regions  #(regions/of-pathgrid (pathgrid/for-world %))
   :rooms    #(dissoc (rooms/for-world %) :region-index)
   :shelter  #'rooms/sheltered
   :fog      (comp fog/seen :grid)
   :reach    #'roof-support/reach
   :joined   #'roof-support/joined
   :loose    roof-support/unsupported-roof-cells
   :gloom    gloom/levels
   :enclosed roof-plan/enclosed-cells
   :light    #'light/lit-by-standing
   :heat     heat/shares
   :planning #(pathgrid/for-planning % false)
   :daring   #(pathgrid/for-planning % true)
   :home     #'firefighting/home-cells
   :to-burn  (fn [w] (for [y (range 0 (:height (:grid w)) 3) x (range 0 (:width (:grid w)) 3)] (fire/burns? w [x y])))
   ;; what the drawing side makes of them
   :fogged   (comp fog/fogged-cells :grid)
   :cover    (comp @#'contact/terrain-cover :grid)
   :outline  #(update (rock/outline (:grid %) 5) :edges (partial mapv (fn [e] (some-> e vec))))
   :waves    (comp water/waves :grid)
   :dim      lighting/dim-map})

(deftest what-is-hidden-is-the-same-asked-of-one-cell-or-of-all
  (let [{:keys [width height] :as grid} (:grid (worldgen/generate (world/initial-world {:width 60 :height 50}) {:seed 3 :width 60 :height 50}))]
    (is (= (vec (fog/fogged-cells grid))
           (for [y (range height) x (range width)] (fog/fogged? grid x y))))))

(defn- plain
  "`x` with every array in it as a vector, so that = tells whether two are the same."
  [x]
  (cond (map? x)                                 (update-vals x plain)
        (and (some? x) (.isArray (class x)))     (vec x)
        :else                                    x))

(defn- made-anew
  "What `ask` gives for `world` with nothing kept, and all that was kept put back."
  [ask world]
  (let [before (mapv deref caches)]
    (run! #(reset! % nil) caches)
    (try (plain (ask world))
         (finally (run! (fn [[c v]] (reset! c v)) (map vector caches before))))))

;; ---------------------------------------------------------------------------
;; Any change to a world
;; ---------------------------------------------------------------------------

(defn- change
  "`world` with one thing done to it, near cell [fx fy], so that what is done meets."
  [^Random r world [fx fy]]
  (let [rnd   (fn [n] (.nextInt r (int n)))
        {:keys [width height] :as grid} (:grid world)
        near  (fn [f most] (-> (+ f (rnd 13) -6) (max 0) (min (dec most))))
        [x y :as cell] [(near fx width) (near fy height)]
        terrain (tile/tile-at grid x y)
        there (first (filter #(entity/building-covers? % cell) (entity/buildings world)))
        free? (and (tile/passable? terrain) (not there))
        lay   (fn [t] (update world :grid tile/set-tile x y t))
        put   (fn [e] (if free? (entity/add-entity world e) world))
        any   (fn [es] (when (seq es) (nth (vec es) (rnd (count es)))))]
    (condp > (rnd 100)
      30 (if (tile/mineable? terrain) (lay :rough-stone) world)
      36 (if free? (lay (any [:collapsed-rocks :stone])) world)
      38 (if there world (lay (any [:deep-water :water])))
      40 (if free? (lay (any [:grass :dirt :gravel])) world)
      52 (put (entity/make-building cell))
      54 ;; a house: walls all round but for a door, on whatever of it is free
      (let [a (+ 3 (rnd 6)) b (+ 3 (rnd 6))
            taken (into #{} (mapcat entity/footprint) (entity/buildings world))
            ring  (for [i (range a) j (range b)
                        :when (or (zero? i) (zero? j) (= i (dec a)) (= j (dec b)))
                        :let  [cell [(+ x i) (+ y j)]
                               t    (apply tile/tile-at grid cell)]
                        :when (and t (tile/passable? t) (not (taken cell)))]
                    cell)]
        (reduce entity/add-entity world
                (map-indexed (fn [k cell] ((if (= 1 k) entity/make-door entity/make-building) cell)) ring)))
      58 (put (entity/make-door cell))
      62 (put (entity/make-built (any [:campfire :torch :bed]) cell))
      68 (put (entity/make-blueprint (any [:wall :door :bed :campfire]) cell))
      74 (if-let [b (any (entity/blueprints world))]
           (-> world (entity/remove-entity (:id b)) (entity/add-entity (entity/promote-blueprint b)))
           world)
      81 (if-let [b (or there (any (entity/buildings world)))] (entity/remove-entity world (:id b)) world)
      86 (if-let [t (any (entity/trees world))] (entity/remove-entity world (:id t)) world)
      89 (put (entity/make-flora (any [:tree :berry-bush]) cell 0.5))
      91 (roof/set-roof-in world x y (any [nil :thin :thick]))
      93 (reduce (fn [w [i j]] (roof/set-roof-in w (+ x i) (+ y j) (when (< 40 (rnd 100)) :thin)))
                 world (for [i (range 4) j (range 4)] [i j]))
      ;; a wall and a strip of roof that hangs on it alone, and then a hole in some strip
      95 (reduce (fn [w i] (roof/set-roof-in w (+ x i) y :thin)) (put (entity/make-building cell)) (range 7))
      98 (if-let [i (any (keep-indexed (fn [i r] (when (= :thin r) i)) (:cells (:roof-grid world))))]
           (roof/set-roof-in world (rem i width) (quot i width) nil)
           world)
      99 (update world :fires #(if (% cell) (dissoc % cell) (assoc % cell 1.0)))
      ;; loaded from a file: all equal, and nothing the same object
      (-> world
          (update-in [:grid :tiles] #(into [] %))
          (update-in [:roof-grid :cells] #(into [] %))
          (update :entities update-vals #(into {} %))
          entity/reindex-kinds))))

(defn- made-for-itself
  "`world` as if it had been made on its own, with the same things on the same cells: all of
   them have other ids, and most ids are those of something else."
  [^Random r world]
  (let [es  (java.util.ArrayList. ^java.util.Collection (vals (:entities world)))
        _   (java.util.Collections/shuffle es r)
        off (.nextInt r 3)]
    (-> world
        (assoc :entities (into {} (map-indexed (fn [k e] [(+ off k) (assoc e :id (+ off k))])) es)
               ;; or the next to come would take the id of something that is there
               :next-entity-id (+ off (.size es)))
        entity/reindex-kinds)))

(deftest every-mended-map-is-what-it-would-be-if-it-were-made-anew
  (doseq [[seed width height] [[1 60 50] [3 37 61] [4 84 84]]]
    (let [r     (Random. seed)
          rnd   (fn [n] (.nextInt r (int n)))
          start (worldgen/generate (world/initial-world {:width width :height height})
                                   {:seed seed :width width :height height})
          ;; some building sites, for they are what is known by an id
          start (reduce (fn [w cell] (entity/add-entity w (entity/make-blueprint :wall cell))) start
                        (take-nth 40 (for [y (range height) x (range width)
                                           :when (= :grass (tile/tile-at (:grid start) x y))]
                                       [x y])))
          rock  (vec (for [y (range height) x (range width)
                           :when (= :stone (tile/tile-at (:grid start) x y))]
                       [x y]))
          wrong (loop [n 0, world start, past [start], focus [(quot width 2) (quot height 2)], wrong []]
                  (if (= n 150)
                    wrong
                    (let [;; now and then on from an older world, or somewhere else
                          from  (if (< (rnd 100) 8) (nth past (rnd (count past))) world)
                          focus (cond (< (rnd 100) 85) focus
                                      (zero? (rnd 2))  [(rnd width) (rnd height)]
                                      :else            (nth rock (rnd (count rock))))
                          world (or (first (remove #(identical? from %) (repeatedly 40 #(change r from focus)))) from)
                          ;; another game, so to say: from here on both are gone on from
                          world (if (< (rnd 100) 10) (made-for-itself r world) world)
                          _     (when (< (rnd 100) 20) (doseq [ask (vals maps)] (ask (nth past (rnd (count past))))))
                          bad   (for [[id ask] maps
                                      :when (not= (made-anew ask world) (plain (ask world)))]
                                  [n id])]
                      (recur (inc n) world (conj past world) focus (into wrong bad)))))]
      (is (= [] wrong) (str "seed " seed)))))

(deftest a-site-is-the-one-of-the-world-that-is-asked-about
  ;; two worlds made each for itself: the same blueprint on the same cell, under another id
  (let [empty (assoc (world/initial-world {:width 10 :height 10}) :grid (tile/make-grid 10 10 :grass))
        site  (fn [id delivered] (assoc (entity/make-blueprint :wall [5 5]) :id id :delivered delivered))
        one   (entity/add-entity empty (site 1 {}))
        two   (-> empty
                  (entity/add-entity (assoc (entity/make-item :wood [1 1]) :id 1))
                  (entity/add-entity (site 2 {:wood 2})))
        cost  #(pathgrid/walk-cost % [4 5] [5 5])]
    (is (= [1.0 7.0 1.0] [(cost one) (cost two) (cost one)]))))
