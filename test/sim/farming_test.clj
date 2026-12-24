(ns sim.farming-test
  "A growing zone is sown, grows, is harvested without orders and sown again, by people who
   decide for themselves; and what keeps that from happening does."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.calendar    :as calendar]
   [sim.defs        :as defs]
   [sim.entity      :as entity]
   [sim.farming     :as farming]
   [sim.flora       :as flora]
   [sim.job         :as job]
   [sim.letters     :as letters]
   [sim.log         :as log]
   [sim.roof        :as roof]
   [sim.simulation  :as simulation]
   [sim.think       :as think]
   [sim.tile        :as tile]
   [sim.weather     :as weather]
   [sim.world       :as world]
   [sim.zone        :as zone]))

(def ^:private day (long calendar/ticks-per-day))

(defn- farm
  "A quiet world that knows how to farm, with a growing zone from `a` to `b` for `crop`."
  [a b crop]
  (-> (world/initial-world {:width 12 :height 12 :seed 7})
      (assoc :storyteller {:def :nobody})
      (assoc-in [:research :done] #{:planting})
      (zone/paint :growing a b :props {:crop crop})
      first))

(defn- farmer
  ([] (farmer 8))
  ([level] (assoc (entity/make-pawn "Ann" [5 5])
                  :needs {:food 1.0 :rest 1.0}
                  :skills {:plants {:level level :xp 0}})))

(defn- run [w n] (nth (iterate simulation/tick w) n))

(defn- until [w pred cap]
  (loop [w w n 0]
    (if (or (pred w) (>= n cap)) w (recur (simulation/tick w) (inc n)))))

(defn- job-for
  "What the colonist in `w` finds to do."
  [w]
  (think/deliberate w (first (entity/pawns w))))

(defn- growing [w crop] (filter #(= crop (:def %)) (entity/trees w)))

(defn- at-depth
  "`w` in a cold snap that has taken `degrees` off."
  [w degrees]
  (let [since (- (long (:clock w)) (long (* 6000 (/ degrees 20.0))))]
    (assoc w :active-incidents [{:def :cold-snap :since since :until (+ (long (:clock w)) (* 3 day))}])))

(deftest a-field-is-sown-harvested-and-sown-again
  (let [w0     (entity/add-entity (farm [7 7] [8 8] :rice-plant) (farmer))
        sown   (until w0 #(= 4 (count (growing % :rice-plant))) 3000)
        ;; let it ripen without playing out the week
        ripe   (reduce #(entity/update-entity %1 (:id %2) assoc :growth 1.0) sown (growing sown :rice-plant))
        reaped (until ripe #(= 4 (count (log/of-type % :job/chopped))) 3000)
        again  (until reaped #(= 4 (count (growing % :rice-plant))) 3000)]
    (is (= #{[7 7] [8 7] [7 8] [8 8]} (set (map :pos (growing sown :rice-plant)))))
    (is (every? #(< (:growth %) 0.1) (growing sown :rice-plant)) "from nothing")
    (is (<= 18 (reduce + (map :count (filter #(= :rice (:def %)) (entity/items reaped)))) 24)
        "six each, and at skill 8 nearly every plant comes out whole")
    (is (= 4 (count (growing again :rice-plant))))
    (is (every? #(< (:growth %) 0.1) (growing again :rice-plant)))))

(deftest sowing-is-plant-work
  (testing "85 ticks for a colonist of level 8, and it teaches"
    (let [w0 (-> (farm [5 5] [5 5] :rice-plant) (entity/add-entity (farmer)))
          w  (until w0 #(seq (growing % :rice-plant)) 500)]
      (is (<= 85 (:clock w) 90))
      (is (< 10 (get-in (first (entity/pawns w)) [:skills :plants :xp]) 20))))
  (testing "one cell each"
    (let [w0   (reduce entity/add-entity (farm [5 6] [6 6] :rice-plant) [(farmer) (assoc (farmer) :pos [6 5])])
          jobs (map :job (entity/pawns (run w0 2)))]
      (is (= [:sow :sow] (map :type jobs)))
      (is (= 2 (count (set (map :cell jobs))))))))

(deftest what-is-in-the-way-goes-first
  (let [w0    (farm [5 6] [5 6] :rice-plant)
        with  (fn [plant] (-> w0 (entity/add-entity plant) (entity/add-entity (farmer))))]
    (testing "another plant on the cell"
      (is (= [:chop true] ((juxt :type :clears?) (job-for (with (entity/make-flora :sunflower [5 6])))))))
    (testing "a tree beside it, which would take the light"
      (is (= :chop (:type (job-for (with (entity/make-tree [6 7]))))))
      (is (= :sow (:type (job-for (with (entity/make-tree [7 7])))))) "but not two cells away"
      (is (= :sow (:type (job-for (with (entity/make-flora :sunflower [6 7])))))) "nor a flower")
    (testing "a new crop is sown in place of the old"
      (let [w (until (with (entity/make-flora :corn-plant [5 6] 0.5)) #(seq (growing % :rice-plant)) 3000)]
        (is (empty? (growing w :corn-plant)))
        (is (empty? (entity/items w)) "which was too young to give anything")))
    (testing "the crop itself stays, however young"
      (is (= :go-to (:type (job-for (with (entity/make-flora :rice-plant [5 6] 0.0)))))))))

(deftest nothing-is-sown-where-it-would-not-grow
  (let [w0 (entity/add-entity (farm [5 6] [5 6] :rice-plant) (farmer))
        sows? #(= :sow (:type (job-for %)))]
    (is (sows? w0))
    (is (not (sows? (roof/set-roof-in w0 5 6 :thin))) "under a roof")
    (is (not (sows? (at-depth w0 10.0))) "in the cold")
    (is (sows? (at-depth w0 5.0)) "a chill does no harm")
    (is (not (sows? (entity/add-entity w0 (entity/make-blueprint :campfire [5 6])))) "on a building site")
    (is (not (sows? (zone/change w0 1 {:sow? false}))) "when told not to")))

(deftest strawberries-take-skill
  (let [sower (fn [level] (:type (job-for (entity/add-entity (farm [5 6] [5 6] :strawberry-plant) (farmer level)))))]
    (is (= :go-to (sower 4)))
    (is (= :sow (sower 5)))))

(deftest a-ripe-crop-is-harvested-even-where-nothing-is-sown
  (let [w0 (-> (farm [5 6] [5 6] :rice-plant) (zone/change 1 {:sow? false}))
        at (fn [growth] (job-for (-> w0
                                     (entity/add-entity (entity/make-flora :rice-plant [5 6] growth))
                                     (entity/add-entity (farmer)))))]
    (is (= :chop (:type (at 1.0))))
    (is (= :go-to (:type (at 0.9))) "only once it is full grown")))

(deftest a-sower-gives-up-when-the-field-is-gone
  (let [w (run (entity/add-entity (farm [5 6] [5 6] :rice-plant) (farmer)) 10)]
    (is (= :sow (:type (:job (first (entity/pawns w))))))
    (is (not= :sow (:type (:job (first (entity/pawns (run (zone/remove-zone w 1) 2)))))))
    (is (empty? (entity/trees (run (zone/remove-zone w 1) 200))))))

(deftest crops-ripen-by-the-soil
  (testing "days from sowing to harvest, nights included"
    (is (< 5.4 (flora/days-to-grow :rice-plant :grass) 5.5))
    (is (< 10.5 (flora/days-to-grow :potato-plant :grass) 10.6))
    (is (< 20.5 (flora/days-to-grow :corn-plant :grass) 20.6)))
  (testing "potatoes mind poor soil least"
    (let [slower #(/ (flora/days-to-grow % :gravel) (flora/days-to-grow % :grass))]
      (is (< 1.13 (slower :potato-plant) 1.14))
      (is (< 1.42 (slower :rice-plant) 1.43)))))

(deftest the-cold-stops-growth-and-then-kills
  (let [field (farm [2 2] [9 9] :rice-plant)
        w0    (reduce (fn [w cell] (entity/add-entity w (entity/make-flora :rice-plant cell 0.5)))
                      (assoc field :clock (quot day 4))
                      (:cells (first (zone/zones field))))
        grown (fn [degrees] (- (:growth (first (entity/trees (flora/grow-system (at-depth w0 degrees) (entity/trees w0)))))
                               0.5))
        left  (fn [degrees] (count (entity/trees (flora/frost-system (at-depth w0 degrees) (entity/trees w0)))))]
    (is (= (grown 0.0) (grown 1.6)) "down to six degrees they do not mind")
    (is (< 0.0 (grown 4.6) (grown 1.6)))
    (is (= 0.0 (grown 7.7)) "at freezing they stop")
    (is (= 64 (left 0.0) (left 17.0)) "down to ten below they live")
    (is (< 35 (left 20.0) 55) "at the worst of a snap some have died, not all")
    (testing "and one letter says so, however many die and however often"
      (let [once  (flora/frost-system (at-depth w0 20.0) (entity/trees w0))
            more  (reduce entity/add-entity once (for [x (range 40)] (entity/make-flora :rice-plant [(mod x 12) 0] 0.5)))
            twice (flora/frost-system more (entity/trees more))]
        (is (< (count (entity/trees twice)) (count (entity/trees more))))
        (is (= [:crops-frozen] (map :def (letters/letters twice))))))
    (testing "wild plants are hardier"
      (let [oaks (reduce entity/add-entity field (for [x (range 12)] (entity/make-tree [x 0])))]
        (is (= 12 (count (entity/trees (flora/frost-system (at-depth oaks 20.0) (entity/trees oaks))))))))))

(deftest raw-crops-are-eaten-in-need-and-without-pleasure
  (let [eats (fn [food & items]
               (let [w0 (reduce entity/add-entity (farm [0 0] [0 0] :rice-plant)
                                (cons (assoc (entity/make-pawn "Ann" [5 5]) :needs {:food food :rest 1.0}) items))
                     w  (until w0 #(seq (log/of-type % :job/eat)) 1500)]
                 [(:material (first (log/of-type w :job/eat)))
                  (set (map :def (:thoughts (first (entity/pawns w)))))]))]
    (is (= [:potatoes #{:ate-raw-food :ate-without-table}] (eats 0.1 (entity/make-item :potatoes [6 6] 30))))
    (is (= [:berries #{:ate-without-table}]
           (eats 0.1 (entity/make-item :potatoes [6 6] 30) (entity/make-item :berries [11 11] 30)))
        "berries are nicer, even across the map")
    (is (= [nil #{}] (eats 0.2 (entity/make-item :potatoes [6 6] 30))) "nobody touches it for a mere appetite")))

(deftest crops-are-content
  (is (= [:rice-plant :potato-plant :corn-plant :strawberry-plant] (farming/crops)))
  (doseq [crop (farming/crops)
          [material _] (:yield (defs/thing crop))]
    (is (job/food? {:def material}) (str crop " is grown to be eaten")))
  (testing "all of them wait for one idea"
    (let [w (world/initial-world {:width 4 :height 4})]
      (is (= :planting (farming/locked-by w)))
      (is (nil? (farming/first-crop w)))
      (is (= :potato-plant (farming/first-crop (assoc-in w [:research :done] #{:planting})))))))

(deftest the-weather-in-degrees
  (let [w (world/initial-world {:width 4 :height 4})]
    (is (= 7.6 (weather/degrees w)) "nothing the matter")
    (is (< -12.5 (weather/degrees (at-depth w 20.0)) -12.3) "the worst of a snap")
    (is (= 1.0 (weather/growth-factor w)))
    (is (= 0.0 (weather/growth-factor (at-depth w 12.0))))))

(deftest the-player-is-told-how-a-field-does
  (let [w0 (farm [2 2] [3 3] :rice-plant)
        w  (-> w0
               (entity/add-entity (entity/make-flora :rice-plant [2 2] 0.2))
               (entity/add-entity (entity/make-flora :rice-plant [3 2] 0.6))
               (entity/add-entity (entity/make-flora :sunflower [3 3] 1.0)))
        z  #(first (zone/zones %))]
    (is (= {:cells 4 :sown 2 :growth 0.4 :held-up nil} (farming/summary w (z w))))
    (is (= {:cells 4 :sown 0 :growth 0.0 :held-up nil} (farming/summary w0 (z w0))))
    (is (= :cold (:held-up (farming/summary (at-depth w 15.0) (z w)))))
    (is (= :off (:held-up (farming/summary w (assoc (z w) :sow? false)))))))

(deftest a-field-needs-soil
  (let [w (-> (world/initial-world {:width 6 :height 3})
              (update :grid tile/set-tile 1 1 :rough-stone)
              (update :grid tile/set-tile 2 1 :gravel))
        [w id] (zone/paint w :growing [0 1] [3 1])]
    (is (= #{[0 1] [2 1] [3 1]} (:cells (zone/zone w id))))))
