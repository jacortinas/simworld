(ns sim.worldgen-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.world :as world]
   [sim.tile :as tile]
   [sim.defs :as defs]
   [sim.entity :as entity]
   [sim.flora :as flora]
   [sim.fog :as fog]
   [sim.regions :as regions]
   [sim.roof :as roof]
   [sim.worldgen :as wg]))

(def ^:private test-opts {:seed 7 :width 48 :height 48})

(defn- gen [opts]
  (wg/generate (world/initial-world {}) opts))

(deftest base-pass-fills-valid-terrain
  (testing "every tile is a known terrain keyword (now incl. :stone mountains)"
    (let [w     (gen (assoc test-opts :passes [wg/base-pass]))
          tiles (set (:tiles (:grid w)))]
      (is (= 48 (:width (:grid w))))
      (is (= 48 (:height (:grid w))))
      (is (every? #{:deep-water :water :gravel :dirt :grass :stone} tiles)
          (str "unexpected terrain: " tiles)))))

(deftest base-pass-produces-variety
  (testing "a reasonably sized map yields several distinct terrain types
            (guards against a classifier that collapses to one band)"
    (let [w     (gen (assoc test-opts :passes [wg/base-pass]))
          tiles (set (:tiles (:grid w)))]
      (is (>= (count tiles) 3)
          (str "expected >=3 terrain types, got " tiles)))))

(deftest terrain-is-deterministic
  (testing "same seed -> identical grid"
    (let [a (gen (assoc test-opts :passes [wg/base-pass]))
          b (gen (assoc test-opts :passes [wg/base-pass]))]
      (is (= (:grid a) (:grid b))))))

(deftest classify-emits-mountains
  (testing "elevation gates water (low) and mountain rock (high); moisture splits
            the mid band"
    (let [opts {:deep-level 0.2 :water-level 0.30 :mountain-level 0.66 :moist-low 0.42 :moist-high 0.70}]
      (is (= :deep-water (wg/classify 0.10 0.50 opts)) "the middle of a lake")
      (is (= :water  (wg/classify 0.25 0.50 opts)) "below water-level")
      (is (= :stone  (wg/classify 0.90 0.50 opts)) "high elevation is mountain rock")
      (is (= :stone  (wg/classify 0.66 0.50 opts)) "stone at the mountain threshold")
      (is (= :gravel (wg/classify 0.50 0.10 opts)) "dry mid band")
      (is (= :dirt   (wg/classify 0.50 0.50 opts)) "moist mid band")
      (is (= :grass  (wg/classify 0.50 0.90 opts)) "wet mid band"))))

(deftest clearing-pass-opens-spawn
  (testing "the center clearing is all PASSABLE, so colonists never spawn boxed in
            by mountains/water (the connectivity guard)"
    (let [w    (gen (assoc test-opts :clearing-radius 6 :passes [wg/base-pass wg/clearing-pass]))
          grid (:grid w)
          cx   (quot 48 2) cy (quot 48 2)]
      (is (every? (fn [[dx dy]]
                    (tile/passable? (tile/tile-at grid (+ cx dx) (+ cy dy))))
                  (for [dy (range -5 6) dx (range -5 6)
                        :when (<= (+ (* dx dx) (* dy dy)) (* 5 5))]
                    [dx dy]))
          "every cell within the clearing radius is passable"))))

(defn- terrain-map
  "A grid drawn as rows of characters: # rock, ~ deep water, anything else grass."
  [& rows]
  {:width (count (first rows)) :height (count rows)
   :tiles (mapv {\# :stone \~ :deep-water \. :grass} (apply str rows))})

(deftest one-can-always-walk-off-the-map
  (let [out (fn [grid] (get-in (wg/way-out-pass {:world {:grid grid}}) [:world :grid]))
        in  (terrain-map "#######"
                         "#######"
                         "##...##"
                         "##....~"
                         "##...##"
                         "#######"
                         "#######")]
    (is (= (assoc-in in [:tiles 27] :water) (out in)) "a ford, where the ring is thinnest")
    (is (= (tile/make-grid 7 7) (out (tile/make-grid 7 7))) "an open map stays as it is")
    (is (regions/reachable? {:grid (out in) :kinds (entity/empty-kinds)} [3 3] [6 3]))))

(deftest a-new-map-is-wooded
  (let [w      (gen {:seed 7})
        grid   (:grid w)
        trees  (filter #(= :tree (:def %)) (entity/trees w))
        belong (* 0.098 (reduce + (map flora/soil (:tiles grid))))
        share  (fn [ok?] (/ (count (filter ok? trees)) (double (count trees))))]
    (is (< 0.9 (/ (count trees) belong) 1.3))
    (is (< 0.3 (share flora/mature?) 0.45) "of every age")
    (is (< 0.12 (share #(< (:growth %) 0.4)) 0.25))
    (is (every? (fn [[x y]] (<= 0.7 (tile/fertility (tile/tile-at grid x y)))) (map :pos trees)))
    (is (not-any? (fn [[x y]] (fog/fogged? grid x y)) (map :pos (remove (comp :cave defs/thing :def) (entity/all-entities w))))
        "nothing where nobody can see it")
    (is (apply distinct? (map :pos (entity/all-entities w))) "one thing to a cell")))

(deftest a-new-map-has-berries-to-pick
  (let [w      (gen {:seed 5})
        bushes (filter #(= :berry-bush (:def %)) (entity/trees w))]
    (is (< 45 (count bushes) 80) "one wild plant in two hundred")
    (is (< 1/3 (/ (count (filter flora/ripe? bushes)) (count bushes)) 5/6) "a good part of them on day one")))

(deftest the-colony-starts-with-its-supplies-around-it
  (let [near  (filter (fn [{[x y] :pos}] (<= (+ (* (- x 80) (- x 80)) (* (- y 80) (- y 80))) 36))
                      (entity/items (gen {:seed 7})))
        total (fn [d] (reduce + (map :count (filter #(= d (:def %)) near))))]
    (is (= [50 300] [(total :food) (total :wood)]))
    (is (= 9 (count near)) "in a few big stacks")))

(deftest a-mountain-is-roofed-by-its-height
  (let [w     (gen {:seed 7 :ruins [0 0] :vault-from Long/MAX_VALUE})   ; those have roofs of their own
        at    (fn [[x y]] (roof/roof-at (:roof-grid w) x y))
        cells (for [y (range 160) x (range 160)] [x y])
        rock? (fn [[x y]] (tile/opaque? (tile/tile-at (:grid w) x y)))
        share (fn [kind] (/ (count (filter #(= kind (at %)) (filter rock? cells)))
                            (double (count (filter rock? cells)))))]
    (is (every? nil? (map at (remove #(or (rock? %) (= :rough-stone (tile/tile-at (:grid w) (first %) (second %)))) cells)))
        "none in the open, but over what was dug out of the rock")
    (is (< 0.15 (share nil) 0.4) "open at the rim")
    (is (< 0.3 (share :thin) 0.55))
    (is (< 0.2 (share :thick) 0.45))
    (testing "no scraps"
      (is (= [nil] (distinct (:cells (get-in (wg/roof-pass {:seed 7 :opts (assoc wg/default-opts :smallest-roof 30000)
                                                            :world w})
                                             [:world :roof-grid]))))))))

(deftest scatter-places-valid-items
  (testing "items are ground items with known materials"
    (let [w     (gen test-opts)
          items (entity/items w)]
      (is (pos? (count items)) "at least one item placed")
      (doseq [i items]
        (is (= :item (:kind i)))
        (is (some? (:pos i)))
        (is (#{:wood :food :stone} (:material i)))))))

(deftest full-generation-is-deterministic
  (testing "same seed -> identical grid AND identical entity layout (modulo :id)"
    (let [strip (fn [w] (->> (entity/all-entities w)
                             (map #(dissoc % :id))
                             set))
          a (gen test-opts)
          b (gen test-opts)]
      (is (= (:grid a) (:grid b)))
      (is (= (strip a) (strip b))))))

(deftest the-game-has-one-seed-and-its-map-another
  (let [small {:width 48 :height 48}
        by    (fn [opts] (gen (merge small opts)))
        seeds (juxt :rng-seed :ground-seed)]
    (testing "one number does for a whole game: both come from it"
      (is (= 424242 (:rng-seed (by {:seed 424242}))))
      (is (= (seeds (by {:seed 7})) (seeds (world/initial-world {:seed 7}))))
      (is (apply distinct? (mapcat #(seeds (by {:seed %})) (range 5)))))
    (testing "who chooses a place does not choose its people"
      (let [[a b] (map #(by {:ground-seed %}) [1 2])]
        (is (= [1 2] (map :ground-seed [a b])))
        (is (= (:rng-seed a) (:rng-seed b) (:rng-seed (world/initial-world {}))))
        (is (not= (:grid a) (:grid b)))
        (is (= (:grid a) (:grid (by {:ground-seed 1 :rng-seed 9}))))))
    (testing "and the map says how it was made, so that it can be made again"
      (let [w (by {:ground-seed 5 :mountain-level 0.55 :on-phase identity})]
        (is (= 0.55 (:mountain-level (:made-with w))))
        (is (= (:grid w) (:grid (gen (assoc (:made-with w) :ground-seed (:ground-seed w))))))
        (is (not-any? fn? (vals (:made-with w))))))))

(deftest how-wet-a-map-is-says-nothing-of-the-next
  (let [opts  (assoc wg/default-opts :width 40 :height 40)
        ;; the same threshold for how high and for how wet it is shows whether they are one field
        high  (fn [seed] (map #{:stone} (:tiles (wg/build-terrain-grid seed (assoc opts :deep-level 0 :water-level 0 :mountain-level 0.5)))))
        dry   (fn [seed] (map #{:gravel} (:tiles (wg/build-terrain-grid seed (assoc opts :deep-level 0 :water-level 0 :mountain-level 2 :moist-low 0.5)))))
        alike (fn [a b] (/ (count (filter true? (map #(= (some? %1) (nil? %2)) a b))) 1600.0))]
    (doseq [seed (range 5)]
      (is (< (alike (high (inc seed)) (dry seed)) 0.9)))))

(deftest the-roof-follows-the-mountains
  (doseq [level [0.52 0.70]]
    (let [w     (gen {:seed 7 :mountain-level level :ruins [0 0] :vault-from Long/MAX_VALUE})
          rock  (filter (fn [[x y]] (tile/opaque? (tile/tile-at (:grid w) x y))) (for [y (range 160) x (range 160)] [x y]))
          open  (count (remove (fn [[x y]] (roof/roof-at (:roof-grid w) x y)) rock))]
      (is (< 0.08 (/ open (double (count rock))) 0.7) "there is always a rim under the open sky, and more behind it"))))

(deftest reset-world-generate-opt
  (testing "reset-world! {:generate? true} produces a varied, populated world"
    ;; This test mutates the shared world/world atom. Capture and restore the
    ;; exact prior value so it can't bleed into other tests regardless of run
    ;; order.
    (let [before @world/world]
      (try
        (world/reset-world! {:generate? true :seed 7 :width 48 :height 48})
        (let [w @world/world]
          (is (> (count (set (:tiles (:grid w)))) 1) "more than one terrain type")
          (is (pos? (count (entity/trees w))))
          (is (pos? (count (entity/items w)))))
        (finally
          (reset! world/world before))))))

(deftest on-phase-callback-fires-in-order
  (testing ":on-phase callback invoked once per pipeline phase, in pipeline order"
    (let [seen (atom [])
          _    (gen (assoc test-opts :on-phase #(swap! seen conj %)))]
      (is (= [:terrain :detail] @seen)
          (str "expected [:terrain :detail], got " @seen)))))

(deftest on-phase-callback-is-optional
  (testing "generate without :on-phase still works (existing call sites unaffected)"
    (let [w (gen test-opts)]
      (is (some? (:grid w))))))
