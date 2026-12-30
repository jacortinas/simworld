(ns sim.gone-test
  "A colony that was played with a mod, opened without it."
  (:require
   [clojure.java.io  :as io]
   [clojure.string   :as str]
   [clojure.test     :refer [deftest is testing use-fixtures]]
   [sim.defs         :as defs]
   [sim.entity       :as entity]
   [sim.farming      :as farming]
   [sim.job          :as job]
   [sim.letters      :as letters]
   [sim.maps         :as maps]
   [sim.roof         :as roof]
   [sim.roof-support :as roof-support]
   [sim.save         :as save]
   [sim.simulation   :as simulation]
   [sim.systems      :as systems]
   [sim.tile         :as tile]
   [sim.world        :as world]))

(def ^:private moon
  "What the mod brings, each like one of ours."
  {:moon/rice :rice-plant, :moon/ore :stone, :moon/wall :wall, :moon/door :door, :moon/statue :wall
   :moon/chest :old-crate, :moon/casket :casket, :moon/bench :bed, :moon/wolf :colonist})

(def ^:private with-the-mod
  (reduce-kv (fn [db id like] (assoc-in db [:thing id] (dissoc (get-in db [:thing like]) :label))) @@#'defs/db moon))

(use-fixtures :each
  (fn [t]
    (let [dir (io/file (System/getProperty "java.io.tmpdir") (str "sim-gone-test-" (System/nanoTime)))]
      (try (binding [save/*save-dir* (str dir)] (reset! @#'defs/db with-the-mod) (t))
           (finally (defs/load!) (run! #(io/delete-file % true) (reverse (file-seq dir))))))))

(defn- meadow [& things]
  (reduce entity/add-entity
          (systems/with-state (world/initial-world {:width 30 :height 30 :rng-seed 3}))
          (cons (assoc (entity/make-pawn "Ana" [5 5]) :needs {:food 1.0 :rest 1.0}) things)))

(defn- opened-without
  "`world` saved with the mod, and opened without it."
  [world]
  (save/save! world "a")
  (defs/load!)
  (save/open "a"))

(defn- ticks [w n] (nth (iterate simulation/tick w) n))
(defn- goods [w] (reduce (fn [m i] (update m (:def i) (fnil + 0) (:count i))) {} (entity/items w)))
(defn- told [w] (->> (letters/letters w) (filter #(= :things-gone (:def %))) (map letters/body)))
(defn- ana [w] (first (filter #(= "Ana" (:name %)) (entity/pawns w))))

(deftest a-plant-that-nobody-knows-is-taken-out-and-the-clock-runs-on
  (let [w (opened-without (meadow (entity/make-flora :moon/rice [10 10] 0.3) (entity/make-flora :moon/rice [11 10] 0.3)
                                  (entity/make-flora :tree [12 10] 0.3)))]
    (is (= [:tree] (map :def (entity/trees w))))
    (is (= 1 (count (told w))))
    (is (str/includes? (first (told w)) "rice x2"))
    (is (= 600 (:clock (ticks w 600))))))

(deftest a-colony-with-nothing-gone-is-as-it-was
  (let [w (meadow (entity/make-flora :tree [12 10] 0.3))]
    (is (= w (opened-without w)))))

(deftest what-it-held-is-not-lost
  (let [chest (assoc (entity/make-built :moon/chest [10 10]) :holds {:goods [[:wood 39] [:moon/ore 5]]})
        site  (assoc (entity/make-blueprint :moon/bench [15 15]) :delivered {:wood 20 :stone 0})
        w     (opened-without (meadow chest site))]
    (is (empty? (entity/buildings w)))
    (is (= {:wood 59} (goods w)))
    (testing "and whoever slept in it wakes"
      (reset! @#'defs/db with-the-mod)
      (let [w (opened-without (meadow (assoc (entity/make-built :moon/casket [10 10]) :holds {:sleeper :well :seed 4})))]
        (is (= 1 (count (letters/waiting w))))
        (is (empty? (entity/buildings w)))))))

(deftest nobody-holds-what-is-gone-or-goes-for-it
  (let [w   (meadow (entity/make-item :moon/ore [7 5] 10))
        ore (:id (first (entity/items w)))
        me  (:id (ana w))
        in-hand (entity/pick-up w me ore 10)
        on-the-way (job/assign w me (job/haul ore [20 20]))]
    (is (some? (:job (ana on-the-way))))
    (doseq [before [in-hand on-the-way]]
      (reset! @#'defs/db with-the-mod)
      (let [w (opened-without before)]
        (is (= [nil nil] ((juxt :carrying :job) (ana w))))
        (is (= {} (goods w)))
        (is (= 300 (:clock (ticks w 300))))))))

(deftest a-house-of-the-mod-does-not-fall-on-its-people
  (let [ring  (for [x (range 3 8) y (range 3 8) :when (or (#{3 7} x) (#{3 7} y))] [x y])
        house (reduce (fn [w [x y]] (roof/set-roof-in w x y :thin))
                      (apply meadow (map #(entity/make-built (if (= [5 3] %) :moon/door :moon/wall) %) ring))
                      (for [x (range 3 8) y (range 3 8)] [x y]))
        w     (opened-without house)]
    (is (= {:door 1 :wall 15} (frequencies (map :def (entity/buildings w)))))
    (is (empty? (roof-support/unsupported-roof-cells w)))
    (is (nil? (:health (ana (ticks w 100)))))))

(deftest one-of-ours-stays-and-a-creature-goes
  (let [w (opened-without (meadow (assoc (entity/make-pawn "Bo" [8 8]) :def :moon/wolf)
                                  (assoc (entity/make-pawn "Fang" [9 9]) :def :moon/wolf :mind :wolf :faction :wild)))]
    (is (= {"Ana" :colonist "Bo" :colonist} (into {} (map (juxt :name :def)) (entity/pawns w))))))

(deftest what-nobody-has-found-yet-goes-too
  (let [bring [(entity/make-flora :moon/rice [20 20]) (entity/make-built :old-crate [21 20])]
        w     (opened-without (assoc (meadow) :triggers [{:script :vault :area [1 1 2 2] :bring bring}]))]
    (is (= [[:old-crate]] (map (comp #(map :def %) :bring) (:triggers w))))
    (is (str/includes? (first (told w)) "nobody has found"))))

(deftest a-field-of-it-gets-another-crop
  (let [field  (fn [w id crop cells] (update w :zones (fnil conj []) {:id id :kind :growing :crop crop :cells (set cells)}))
        ground (fn [w cells terrain] (reduce (fn [w [x y]] (update w :grid tile/set-tile x y terrain)) w cells))
        soil   [[10 10] [11 10]], cellar [[20 20] [21 20]]
        zones  (fn [w] (into {} (map (juxt :id :crop)) (:zones w)))
        before (-> (meadow) (ground soil :grass) (ground cellar :fungal-floor)
                   (field 1 :moon/rice soil) (field 2 :moon/rice cellar) (field 3 :rice-plant [[12 10]]))
        known  (assoc-in before [:research :done] #{:planting})
        w      (opened-without known)]
    (is (= {1 :potato-plant 2 :cellar-cap 3 :rice-plant} (zones w)))
    (is (str/includes? (first (told w)) "growing zone 1 (now potato"))
    (is (every? some? (map #(farming/days w % (:crop %)) (:zones w))) "what the list at the right asks")
    (is (= 300 (:clock (ticks w 300))))
    (testing "and one for which there is none is a field no more"
      (reset! @#'defs/db with-the-mod)
      (let [w (opened-without before)]
        (is (= {2 :cellar-cap 3 :rice-plant} (zones w)))
        (is (str/includes? (first (told w)) "and the zone with it"))))))

(deftest every-map-is-looked-over
  (let [w     (meadow)
        there (entity/add-entity (world/another-map w {:width 30 :height 30}) (entity/make-flora :moon/rice [10 10] 0.3))
        w     (opened-without (maps/add w there))]
    (is (= [[] []] (map #(vec (filter (comp #{:tree} :kind) (vals (:entities %)))) (maps/all w))))
    (is (= [2] (map :map (letters/letters w))))))
