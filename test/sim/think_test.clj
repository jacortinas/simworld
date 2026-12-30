(ns sim.think-test
  "The think-tree is walked purely: (deliberate world pawn) -> job-or-nil. These
   tests drive the real default tree over controlled worlds, so they exercise the
   walker mechanics (priority order, conditional gating) AND the leaf givers
   (eat picks nearest reservable food; wander yields a go-to) through behavior."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sim.defs   :as defs]
   [sim.world    :as world]
   [sim.eating   :as eating]
   [sim.entity   :as entity]
   [sim.job      :as job]
   [sim.think    :as think]
   [sim.tile     :as tile]
   [sim.zone     :as zone]))

(defn- world+pawn
  "12x12 world with a pawn having `needs` at `pos`. Returns [world pawn-id]."
  [needs pos]
  (let [w (world/initial-world {:width 12 :height 12})
        [w p] (entity/spawn w (assoc (entity/make-pawn "p" pos) :needs needs))]
    [w (:id p)]))

(defn- by-scanning
  "The views of `w` that have to do with trees, made by going through all of them."
  [w]
  (let [trees (entity/trees w)
        def-of #(defs/thing (:def %))
        site  (into {} (for [b (entity/blueprints w) c (entity/footprint b)] [c b]))
        door? #(:portal? (def-of (site (:pos %))))]
    {:storage   (reduce disj (zone/stockpile-cells w)
                        (concat (:sites (entity/ground w)) (map :pos (remove (comp :standable? def-of) trees))))
     :no-roof   (into {} (comp (filter (comp :blocks-roof? def-of)) (map (juxt :pos identity))) trees)
     :obstacles (group-by (comp :id site :pos)
                          (concat (filter (comp site :pos) trees)
                                  (filter #(and (site (:pos %)) (not (door? %))) (entity/items w))))}))

(deftest what-is-kept-about-the-trees-is-always-that-of-the-world-asked-about
  (let [plants  [:tree :berry-bush :sunflower :rice-plant]
        w0      (-> (world/initial-world {:width 20 :height 20})
                    (zone/add-stockpile [0 0] [9 9]))
        w0      (reduce entity/add-entity w0
                        (concat (for [i (range 60)] (entity/make-flora (nth plants (mod i 4)) [(mod (* 7 i) 20) (quot (* 7 i) 20)] 0.3))
                                (for [i (range 6)] (entity/make-item :wood [i 5] 5))
                                [(entity/make-blueprint :wall [3 5]) (entity/make-blueprint :door [4 5])
                                 (entity/make-blueprint :wall [7 0]) (entity/make-blueprint :bed [14 0])]))
        tree    (first (entity/trees w0))
        grown   (reduce #(entity/update-entity %1 (:id %2) assoc :growth 0.9 :chop? true) w0 (entity/trees w0))
        felled  (entity/remove-entity grown (:id tree))
        again   (entity/add-entity felled (entity/make-flora :berry-bush (:pos tree) 0.15))
        cleared (reduce #(entity/remove-entity %1 (:id %2)) again (entity/trees again))
        check   (fn [w] (let [ctx (think/context w)]
                          (is (= (by-scanning w) (update-vals (select-keys ctx [:storage :no-roof :obstacles]) deref)))))]
    (is (every? seq (vals (by-scanning w0))) "there is something of each")
    (run! check [w0 grown felled again cleared w0 again grown])
    (testing "and when the content is loaded anew"
      (try
        (defs/load-sources! (update-vals (assoc-in (defs/content) [:thing :tree :standable?] true) vector))
        (is (contains? (:storage (by-scanning w0)) (:pos tree)))
        (check w0)
        (finally (defs/load!)))
      (check w0))))

(deftest hungry-pawn-eats-nearby-food
  (testing "priority + conditional + eat giver: a hungry pawn near food gets an
            :eat job for it"
    (let [[w0 pid] (world+pawn {:food 0.1} [0 0])
          [w food] (entity/spawn w0 (entity/make-item :food [3 0]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :eat (:type j)))
      (is (= (:id food) (:item-id j))))))

(deftest fed-pawn-falls-through-to-wander
  (testing "not hungry -> conditional fails -> priority falls to the wander leaf"
    (let [[w0 pid] (world+pawn {:food 1.0} [5 5])
          w        (entity/add-entity w0 (entity/make-item :food [3 0]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :go-to (:type j)) "fed pawn wanders even with food present"))))

(deftest hungry-but-no-food-wanders
  (testing "hungry with no reachable food -> eat giver nil -> wander"
    (let [[w pid] (world+pawn {:food 0.1} [5 5])
          j       (think/deliberate w (entity/entity w pid))]
      (is (= :go-to (:type j))))))

(deftest eat-giver-picks-nearest-food
  (let [[w0 pid] (world+pawn {:food 0.1} [0 0])
        [w1 far]  (entity/spawn w0 (entity/make-item :food [9 0]))
        [w  near] (entity/spawn w1 (entity/make-item :food [2 0]))
        j        (think/deliberate w (entity/entity w pid))]
    (is (= (:id near) (:item-id j)) "targets the nearer food by Manhattan distance")))

(deftest berries-are-for-the-very-hungry
  (let [eats (fn [food & items]
               (let [[w0 pid] (world+pawn {:food food} [0 0])
                     w        (reduce entity/add-entity w0 items)
                     j        (think/deliberate w (entity/entity w pid))]
                 (when (= :eat (:type j)) (:def (entity/entity w (:item-id j))))))
        meal    #(entity/make-item :food [% 0])
        berries #(entity/make-item :berries [% 0] 20)]
    (is (= :food (eats 0.2 (berries 1) (meal 9))) "the merely hungry walk past them to a meal")
    (is (nil? (eats 0.2 (berries 1))) "or wait")
    (is (= :berries (eats 0.1 (berries 1))))
    (is (= :berries (eats 0.1 (berries 6) (meal 2))) "then berries are the nicer of the two")
    (is (= :food (eats 0.1 (berries 9) (meal 2))) "but not by much")
    (is (= :berries (eats 0.1 (assoc (berries 11) :spoils-at 10000) (meal 0)))
        "what will not keep is eaten first")))

(deftest eat-giver-skips-reserved-food
  (testing "food already claimed by another pawn is not offered -> wander"
    (let [[w0 a]  (world+pawn {:food 0.1} [0 0])
          [w1 food]  (entity/spawn w0 (entity/make-item :food [2 0]))
          [w2 other] (entity/spawn w1 (entity/make-pawn "other" [2 0]))
          w       (entity/update-entity w2 (:id other) assoc :job (eating/eat (:id food)))
          j       (think/deliberate w (entity/entity w a))]
      (is (= :go-to (:type j)) "the only food is reserved, so a wanders"))))

(deftest wander-yields-passable-goto
  (let [[w pid] (world+pawn {:food 1.0} [5 5])
        j       (think/deliberate w (entity/entity w pid))]
    (is (= :go-to (:type j)))
    (is (some? (:target j)) "wander targets a cell")))

(deftest wander-is-deterministic
  (testing "deliberate is a pure function of (world, pawn): same inputs -> same
            wander target, seeded from the world's :rng-seed (not global rand)"
    (let [[w pid] (world+pawn {:food 1.0} [5 5])
          p       (entity/entity w pid)
          targets (repeatedly 20 #(:target (think/deliberate w p)))]
      (is (apply = targets) "20 deliberations yield one stable target"))))

(deftest wander-target-depends-on-seed-and-tick
  (testing "the chosen cell is a function of (:rng-seed, :clock, pawn id), so it
            varies across seeds and across ticks (a re-wandering pawn moves on)"
    (let [[w0 pid] (world+pawn {:food 1.0} [5 5])
          tgt      (fn [w] (:target (think/deliberate w (entity/entity w pid))))
          by-seed  (map #(tgt (assoc w0 :rng-seed %)) (range 10))
          by-tick  (map #(tgt (assoc w0 :clock %))    (range 10))]
      (is (> (count (distinct by-seed)) 1) "target depends on the seed")
      (is (> (count (distinct by-tick)) 1) "target depends on the tick"))))

(deftest haul-giver-yields-haul-job
  (testing "fed pawn + loose item + stockpile -> :haul job to a stockpile cell"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          [w1 item] (entity/spawn w0 (entity/make-item :wood [5 5]))
          w        (zone/add-stockpile w1 [8 8] [9 9])
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :haul (:type j)))
      (is (= (:id item) (:item-id j)))
      (is (contains? (zone/stockpile-cells w) (:destination j))
          "destination is a stockpile cell"))))

(deftest haul-giver-picks-nearest-item
  (testing "nearest loose item to the pawn is chosen (Manhattan)"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          [w1 far]  (entity/spawn w0 (entity/make-item :wood [9 9]))
          [w2 near] (entity/spawn w1 (entity/make-item :wood [2 2]))
          w        (zone/add-stockpile w2 [5 5] [6 6])
          j        (think/deliberate w (entity/entity w pid))]
      (is (= (:id near) (:item-id j)) "hauls the nearer item first"))))

(deftest haul-giver-picks-nearest-dest-cell
  (testing "destination is the stockpile cell nearest the item"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          item     (entity/make-item :wood [5 5])
          w        (-> w0
                       (entity/add-entity item)
                       (zone/add-stockpile [0 0] [2 2]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= [2 2] (:destination j)) "the [2 2] corner is nearest [5 5] in the rect"))))

(deftest haul-giver-looks-for-room
  (let [wood   (fn [pos n] (entity/make-item :wood pos n))
        choice (fn [zone & items]
                 (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
                       w (reduce entity/add-entity (apply zone/add-stockpile w0 zone) items)
                       j (think/deliberate w (entity/entity w pid))]
                   (when (= :haul (:type j))
                     [(:pos (entity/entity w (:item-id j))) (:destination j)])))]
    (is (= [[2 2] [6 5]] (choice [[5 5] [6 5]] (wood [5 5] 70) (wood [2 2] 20)))
        "a cell for the whole load before a nearer one for part of it")
    (is (= [[2 2] [5 5]] (choice [[5 5] [5 5]] (wood [5 5] 70) (wood [2 2] 20)))
        "but part of it, when there is no other")
    (is (= [[2 2] [6 5]] (choice [[5 5] [6 5]] (entity/make-item :stone [5 5] 1) (wood [2 2] 1)))
        "never two kinds on one cell")
    (is (nil? (choice [[5 5] [5 5]] (wood [5 5] 75) (wood [2 2] 1))) "no room: it stays")
    (is (nil? (choice [[5 5] [5 5]] (entity/make-blueprint :bed [5 5]) (wood [2 2] 1)))
        "a planned bed is no place for it")
    (is (nil? (choice [[5 5] [5 5]] (entity/make-item :corpse [2 2] 1)))
        "the dead do not lie among the stores")))

(deftest part-stacks-in-a-stockpile-are-merged
  (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
        w (reduce entity/add-entity (zone/add-stockpile w0 [5 5] [7 5])
                  [(entity/make-item :wood [5 5] 10) (entity/make-item :wood [6 5] 60)
                   (entity/make-item :stone [7 5] 10)])
        j (think/deliberate w (entity/entity w pid))]
    (is (= [:haul [5 5] [6 5]]
           [(:type j) (:pos (entity/entity w (:item-id j))) (:destination j)])
        "the smaller to the larger")
    (is (= :go-to (:type (think/deliberate (entity/update-entity w (:id (first (entity/items-at w [5 5]))) assoc :mark {:bad? true})
                                           (entity/entity w pid))))
        "but not one with another mark")))

(deftest haul-giver-needs-a-stockpile
  (testing "loose item but no stockpile -> nil giver -> wander"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          w        (entity/add-entity w0 (entity/make-item :wood [5 5]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :go-to (:type j)) "no stockpile means nothing to haul to"))))

(deftest haul-giver-skips-already-stored
  (testing "an item already on a stockpile cell is not re-hauled -> wander"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          item     (entity/make-item :wood [5 5])
          w        (-> w0
                       (entity/add-entity item)
                       (zone/add-stockpile [5 5] [6 6]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :go-to (:type j)) "item sits in the stockpile, so it is not loose"))))

(deftest haul-giver-skips-reserved-item
  (testing "an item another pawn is already hauling is not offered -> wander"
    (let [[w0 a]  (world+pawn {:food 1.0} [0 0])
          [w1 item]  (entity/spawn w0 (entity/make-item :wood [5 5]))
          [w2 other] (entity/spawn w1 (entity/make-pawn "other" [5 5]))
          w       (-> w2
                      (zone/add-stockpile [8 8] [9 9])
                      (entity/update-entity (:id other) assoc
                                            :job (job/haul (:id item) [8 8])))
          j       (think/deliberate w (entity/entity w a))]
      (is (= :go-to (:type j)) "the only loose item is reserved, so a wanders"))))

(deftest hunger-out-prioritizes-haul
  (testing "a hungry pawn eats even when haulable work exists (eat > haul)"
    (let [[w0 pid] (world+pawn {:food 0.1} [0 0])
          [w1 food] (entity/spawn w0 (entity/make-item :food [2 2]))
          [w2 _wood] (entity/spawn w1 (entity/make-item :wood [3 3]))
          w        (zone/add-stockpile w2 [8 8] [9 9])
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :eat (:type j)) "survival beats work")
      (is (= (:id food) (:item-id j))))))

(deftest haul-out-prioritizes-wander
  (testing "a fed pawn with haulable work hauls instead of wandering (haul > wander)"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          item     (entity/make-item :wood [5 5])
          w        (-> w0
                       (entity/add-entity item)
                       (zone/add-stockpile [8 8] [9 9]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :haul (:type j)) "work beats idling"))))

;; ---------------------------------------------------------------------------
;; give-deliver: haul material to a blueprint (construction increment 3).
;; ---------------------------------------------------------------------------

(deftest deliver-giver-yields-deliver-job
  (testing "a stone item + a wall blueprint that wants stone -> a :deliver job"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          [w1 bp]    (entity/spawn w0 (entity/make-blueprint :wall [5 0]))   ; :cost {:stone 5}
          [w  stone] (entity/spawn w1 (entity/make-item :stone [2 0]))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :deliver (:type j)))
      (is (= (:id stone) (:item-id j))      "carries the matching material")
      (is (= [(:id bp)]  (map :id (:sites j))) "targets the blueprint"))))

(deftest one-delivery-serves-the-sites-around-the-first
  (let [round (fn [units & bps]
                (let [[w0 pid] (world+pawn {:food 1.0} [0 5])
                      w (reduce entity/add-entity w0 (cons (entity/make-item :wood [1 5] units) bps))
                      j (think/deliberate w (entity/entity w pid))]
                  (for [{:keys [id count stand]} (:sites j)]
                    [(:pos (entity/entity w id)) count stand])))
        wall  #(entity/make-blueprint :wood-wall %)]
    (is (= [[[4 5] 5 [3 5]] [[5 5] 5 [4 4]] [[6 5] 2 [5 4]]]
           (round 12 (wall [6 5]) (wall [5 5]) (wall [4 5]) (wall [7 5])))
        "as far as the load goes, nearest first, from beside each and off the others")
    (is (= [[[4 5] 5 [3 5]]] (round 75 (wall [4 5]) (wall [11 7])))
        "but not to a site far from the first")
    (is (= [[[4 5] 3 [3 5]] [[5 5] 5 [4 4]]]
           (round 75 (assoc (wall [4 5]) :delivered {:wood 2}) (wall [5 5])))
        "each gets what it still wants")))

(deftest deliver-giver-needs-a-matching-material
  (testing "a wall wants stone; a lone wood item never becomes a delivery"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          w        (-> w0
                       (entity/add-entity (entity/make-blueprint :wall [5 0]))
                       (entity/add-entity (entity/make-item :wood [2 0])))   ; wrong material
          j        (think/deliberate w (entity/entity w pid))]
      (is (not= :deliver (:type j)) "wood does not satisfy a stone bill"))))

(deftest deliver-giver-skips-fully-delivered
  (testing "a blueprint whose bill is met yields no further delivery"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          bp       (assoc (entity/make-blueprint :wall [5 0]) :delivered {:stone 5})
          w        (-> w0 (entity/add-entity bp) (entity/add-entity (entity/make-item :stone [2 0])))
          j        (think/deliberate w (entity/entity w pid))]
      (is (not= :deliver (:type j)) "fully-stocked site needs no more material"))))

(deftest deliver-giver-respects-the-over-delivery-cap
  (testing "in-flight deliveries count against a site's remaining need"
    (let [build-world
          (fn [delivered]
            ;; blueprint at `delivered`/5 stone, a free stone for A, and pawn B
            ;; already carrying a stone mid-deliver to the same blueprint.
            (let [[w0 a] (world+pawn {:food 1.0} [0 0])
                  [w1 bp]     (entity/spawn w0 (assoc (entity/make-blueprint :wall [6 0]) :delivered {:stone delivered}))
                  [w2 _free]  (entity/spawn w1 (entity/make-item :stone [2 0]))
                  [w3 bstone] (entity/spawn w2 (entity/make-item :stone [3 0]))
                  [w4 b]      (entity/spawn w3 (entity/make-pawn "B" [3 0]))
                  w      (-> w4
                            (entity/update-entity (:id b) assoc :carrying (:id bstone)
                                                  :job (assoc (job/deliver bstone [{:id (:id bp) :count 1 :stand [5 0]}])
                                                              :state :in-progress :phase :go-to-dest))
                            (entity/update-entity (:id bstone) assoc :carried-by (:id b) :pos nil))]
              [w a]))]
      (let [[w a] (build-world 4)]                ; needs 1 more, 1 in flight -> 0 uncommitted
        (is (not= :deliver (:type (think/deliberate w (entity/entity w a))))
            "no new delivery when in-flight already covers the remaining need"))
      (let [[w a] (build-world 3)]                ; needs 2 more, 1 in flight -> 1 uncommitted
        (is (= :deliver (:type (think/deliberate w (entity/entity w a))))
            "a delivery is minted when the site is still short after in-flight")))))

(deftest deliver-out-prioritizes-haul
  (testing "with both a build site needing material and a stockpile, BUILDING wins"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          w        (-> w0
                       (zone/add-stockpile [10 10] [11 11])
                       (entity/add-entity (entity/make-blueprint :wall [5 0]))
                       (entity/add-entity (entity/make-item :stone [2 0])))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :deliver (:type j))
          "deliver (build) outranks haul (stockpile): material feeds the site, not the pile"))))

;; ---------------------------------------------------------------------------
;; give-construct: build a READY blueprint (construction increment 4).
;; ---------------------------------------------------------------------------

(deftest construct-giver-yields-for-a-ready-blueprint
  (testing "a fully-delivered blueprint yields a construct job at an adjacent cell"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          [w bp]   (entity/spawn w0 (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5}))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :construct (:type j)))
      (is (= (:id bp) (:blueprint-id j)))
      (is (some? (:stand j))                      "picks an adjacent standing cell")
      (is (= 1 (apply max (map #(Math/abs (- (long %1) (long %2)))
                               (:stand j) [5 5])))  "the stand cell is 8-adjacent to the site"))))

(deftest construct-giver-skips-an-unready-blueprint
  (testing "a blueprint still missing material is left for the deliver leaf"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          bp       (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 2})  ; 2/5
          w        (entity/add-entity w0 bp)
          j        (think/deliberate w (entity/entity w pid))]
      (is (not= :construct (:type j)) "not ready -> no construct job"))))

(deftest construct-giver-passes-over-a-site-somebody-lies-on
  (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
        ready    (fn [w cell] (entity/spawn w (assoc (entity/make-blueprint :wall cell) :delivered {:stone 5})))
        [w _]    (ready w0 [3 3])
        [w far]  (ready w [8 8])
        there    (entity/make-pawn "B" [3 3])
        choice   (fn [b] (let [w (entity/add-entity w b)]
                           (:blueprint-id (think/deliberate w (entity/entity w pid)))))]
    (is (not= (:id far) (choice there)) "somebody just standing there will move on")
    (is (= (:id far) (choice (assoc there :job {:type :sleep :phase :asleep}))))))

(deftest construct-giver-skips-a-reserved-blueprint
  (testing "a site another pawn is already building is not re-claimed"
    (let [[w0 a] (world+pawn {:food 1.0} [0 0])
          [w1 bp] (entity/spawn w0 (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5}))
          [w2 b]  (entity/spawn w1 (entity/make-pawn "B" [6 5]))
          w      (entity/update-entity w2 (:id b) assoc
                                       :job (assoc (job/construct (:id bp) [6 5])
                                                   :state :in-progress :phase :build))
          j      (think/deliberate w (entity/entity w a))]
      (is (not= :construct (:type j)) "the site is reserved by B's construct job"))))

(deftest construct-out-prioritizes-deliver-and-haul
  (testing "a ready site is finished before more material is fetched or items hauled"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          ready    (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5})
          needy    (entity/make-blueprint :wall [8 8])         ; still wants material
          w        (-> w0
                       (entity/add-entity ready)
                       (entity/add-entity needy)
                       (zone/add-stockpile [10 10] [11 11])
                       (entity/add-entity (entity/make-item :stone [2 0])))
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :construct (:type j)) "finish-ready beats fetch-more-material beats stockpile"))))

;; ---------------------------------------------------------------------------
;; Review-fix coverage: the over-delivery cap under concurrency, and the
;; reachability guards that stop doomed deliver/construct jobs busy-looping.
;; ---------------------------------------------------------------------------

(deftest over-delivery-cap-holds-across-two-idle-pawns
  (testing "two idle pawns + a site needing one more unit -> exactly one delivery is minted"
    (let [w0 (world/initial-world {:width 12 :height 12})
          [wa a]  (entity/spawn w0 (entity/make-pawn "A" [0 0]))
          [wb b]  (entity/spawn wa (entity/make-pawn "B" [1 0]))
          [wc _bp] (entity/spawn wb (assoc (entity/make-blueprint :wall [6 0]) :delivered {:stone 4}))  ; needs 1 more
          w  (-> wc
                 (entity/add-entity (entity/make-item :stone [2 0]))
                 (entity/add-entity (entity/make-item :stone [3 0])))
          ;; deliberate+assign both in sequence, as the redeliberate system would
          w1 (reduce (fn [w pid]
                       (if-let [j (think/deliberate w (entity/entity w pid))]
                         (job/assign w pid j)
                         w))
                     w [(:id a) (:id b)])
          delivers (->> [(:id a) (:id b)]
                        (keep #(:job (entity/entity w1 %)))
                        (filter #(= :deliver (:type %))))]
      (is (= 1 (count delivers))
          "the cap (in-flight count) stops the second pawn over-fetching for a 1-short site"))))

(deftest construct-giver-skips-a-boxed-in-ready-blueprint
  (testing "a ready site with no REACHABLE adjacent cell does not become a doomed construct"
    (let [w0     (world/initial-world {:width 7 :height 7})
          boxed  (assoc (entity/make-blueprint :wall [3 3]) :delivered {:stone 5})
          ring   (for [dx [-1 0 1] dy [-1 0 1] :when (not (and (zero? dx) (zero? dy)))]
                   [(+ 3 dx) (+ 3 dy)])
          w1     (reduce (fn [w c] (entity/add-entity w (entity/make-building c)))
                         (entity/add-entity w0 boxed) ring)
          [w p]  (entity/spawn w1 (entity/make-pawn "P" [0 0]))
          j      (think/deliberate w (entity/entity w (:id p)))]
      (is (not= :construct (:type j)) "no reachable stand cell -> no construct (no busy-loop)"))))

(deftest deliver-giver-skips-unreachable-material
  (testing "material walled off from the pawn is not chosen (no pickup-then-fail loop)"
    (let [w0 (world/initial-world {:width 7 :height 7})
          bp (entity/make-blueprint :wall [6 6])
          ;; a full vertical wall at x=3 splits the map; stone + site on the far side
          w1 (reduce (fn [w y] (entity/add-entity w (entity/make-building [3 y])))
                     (-> w0 (entity/add-entity bp)
                            (entity/add-entity (entity/make-item :stone [5 5])))
                     (range 7))
          [w p] (entity/spawn w1 (entity/make-pawn "P" [0 0]))   ; near side
          j  (think/deliberate w (entity/entity w (:id p)))]
      (is (not= :deliver (:type j)) "the only stone is unreachable, so no delivery is attempted"))))

(defn- split-world
  "12x12 world cut in two by a full wall at x=5, with a pawn having `needs` at
   [4 0]. Returns [world pawn-id]."
  [needs]
  (let [[w pid] (world+pawn needs [4 0])]
    [(reduce (fn [w y] (entity/add-entity w (entity/make-building [5 y]))) w (range 12)) pid]))

(deftest eat-giver-prefers-reachable-food-over-nearer-walled-off-food
  (let [[w0 pid] (split-world {:food 0.1})
        [w1 _]    (entity/spawn w0 (entity/make-item :food [6 0]))
        [w  food] (entity/spawn w1 (entity/make-item :food [0 11]))
        j         (think/deliberate w (entity/entity w pid))]
    (is (= (:id food) (:item-id j)))
    (is (= :go-to (:type (think/deliberate w1 (entity/entity w1 pid))))
        "only walled-off food: no doomed eat job")))

(deftest haul-giver-skips-what-it-cannot-reach
  (let [[w0 pid] (split-world {:food 1.0})]
    (testing "a nearer walled-off item does not hide a reachable one"
      (let [w1       (zone/add-stockpile w0 [0 0] [0 0])
            [w2 _]    (entity/spawn w1 (entity/make-item :wood [6 0]))
            [w  item] (entity/spawn w2 (entity/make-item :wood [0 11]))
            j         (think/deliberate w (entity/entity w pid))]
        (is (= :haul (:type j)))
        (is (= (:id item) (:item-id j)))))
    (testing "a nearer walled-off stockpile cell does not hide a reachable one"
      (let [w (-> w0
                  (zone/add-stockpile [6 0] [6 0])
                  (zone/add-stockpile [0 11] [0 11])
                  (entity/add-entity (entity/make-item :wood [4 2])))]
        (is (= [0 11] (:destination (think/deliberate w (entity/entity w pid)))))))
    (testing "no reachable stockpile: no haul"
      (let [w (-> w0
                  (zone/add-stockpile [6 0] [6 0])
                  (entity/add-entity (entity/make-item :wood [4 2])))]
        (is (= :go-to (:type (think/deliberate w (entity/entity w pid)))))))))

;; ---------------------------------------------------------------------------
;; Work-priority matrix: per-pawn :work-priorities drive the WORK middle of
;; deliberation (the Work pane). Reflexes (eat) still precede work; wander
;; still follows it.
;; ---------------------------------------------------------------------------

(defn- build-and-haul-world
  "A 12x12 world with a READY wall site, a stockpile, and a loose haulable item,
   so BOTH build work and haul work are available. Returns [world spawn-pawn-fn],
   where the fn is (fn [w pawn] -> [w' stamped-pawn]) for mint-at-add ids."
  []
  (let [w (-> (world/initial-world {:width 12 :height 12})
              (entity/add-entity (assoc (entity/make-blueprint :wall [5 5]) :delivered {:stone 5}))
              (zone/add-stockpile [9 9] [10 10])
              (entity/add-entity (entity/make-item :wood [2 2])))]
    [w (fn [w pawn] (entity/spawn w pawn))]))

(deftest pawn-priorities-merges-over-defaults
  (is (= (think/default-priorities) (think/pawn-priorities {})) "no overrides -> the defaults")
  (is (= (assoc (think/default-priorities) :build 0)
         (think/pawn-priorities {:work-priorities {:build 0}}))
      "an override wins; unspecified work types keep the default"))

(deftest default-pawn-builds-before-hauling
  (testing "an un-customized pawn reproduces the old fixed Build-then-Haul order"
    (let [[w0 add] (build-and-haul-world)
          [w p] (add w0 (entity/make-pawn "P" [0 0]))     ; no :work-priorities
          j  (think/deliberate w (entity/entity w (:id p)))]
      (is (= :construct (:type j)) "default order finishes the ready build first"))))

(deftest disabling-a-work-type-skips-its-jobs
  (testing "a pawn with Build OFF ignores the ready site and hauls instead"
    (let [[w0 add] (build-and-haul-world)
          [w p] (add w0 (assoc (entity/make-pawn "P" [0 0]) :work-priorities {:build 0 :haul 3}))
          j  (think/deliberate w (entity/entity w (:id p)))]
      (is (= :haul (:type j)) "Build disabled -> the build site is not this pawn's job"))))

(deftest raising-a-priority-reorders-work
  (testing "Haul at priority 1 beats Build at 3, so the pawn hauls before it builds"
    (let [[w0 add] (build-and-haul-world)
          [w p] (add w0 (assoc (entity/make-pawn "P" [0 0]) :work-priorities {:build 3 :haul 1}))
          j  (think/deliberate w (entity/entity w (:id p)))]
      (is (= :haul (:type j)) "a lower priority NUMBER is more urgent"))))

(deftest all-work-disabled-falls-to-wander
  (testing "a pawn with every work type off still wanders (idle), never stalls"
    (let [[w0 add] (build-and-haul-world)
          [w p] (add w0 (assoc (entity/make-pawn "P" [0 0]) :work-priorities {:build 0 :haul 0}))
          j  (think/deliberate w (entity/entity w (:id p)))]
      (is (= :go-to (:type j)) "no enabled work -> wander"))))

(deftest haulers-supply-sites-and-research-comes-last
  (let [[w0 add] (build-and-haul-world)
        [w1 p]   (add w0 (assoc (entity/make-pawn "P" [0 0]) :work-priorities {:build 0}))
        needy    (entity/add-entity w1 (entity/make-blueprint :wood-wall [8 2]))
        job-type #(:type (think/deliberate % (entity/entity % (:id p))))]
    (is (= :haul (job-type needy)) "first what lies about")
    (is (= :deliver (job-type (assoc needy :zones []))) "then building sites")
    (let [core [:patient :doctor :bed-rest :basic :build :grow :mine :chop :haul :research]]
      (is (= core (filter (set core) (map :id (think/work-types))))))))

(deftest without-hands-there-is-no-work
  (let [[w0 add] (build-and-haul-world)
        lost     (fn [& parts] (mapv #(hash-map :def :missing :part % :severity 30.0 :age 90000 :tended? true) parts))
        job-type (fn [health]
                   (let [[w p] (add w0 (assoc (entity/make-pawn "P" [0 0]) :health health))]
                     (:type (think/deliberate w (entity/entity w (:id p))))))]
    (is (= :construct (job-type (lost :left-arm))) "one arm is slow, but it works")
    (is (= :go-to (job-type (lost :left-arm :right-arm))))))

(deftest next-priority-cycles-through-1-4-then-off
  (is (= 4 (think/next-priority 3)) "default 3 -> 4")
  (is (= 0 (think/next-priority 4)) "4 (lowest) -> off")
  (is (= 1 (think/next-priority 0)) "off -> 1 (highest)")
  (is (= 2 (think/next-priority 1)))
  (is (= 4 (think/next-priority nil)) "absent is treated as the default (3) -> 4"))

;; ---------------------------------------------------------------------------
;; Chop WorkGiver (give-chop): the supply side of the wood loop
;; ---------------------------------------------------------------------------

(deftest chop-giver-targets-designated-tree
  (testing "a fed pawn with a chop-DESIGNATED tree in reach gets a :chop job for it"
    (let [[w0 pid]  (world+pawn {:food 1.0} [0 0])
          [w  tree] (entity/spawn w0 (assoc (entity/make-tree [3 0]) :chop? true))
          j         (think/deliberate w (entity/entity w pid))]
      (is (= :chop (:type j)))
      (is (= (:id tree) (:tree-id j))))))

(deftest what-stands-on-a-building-site-goes-first
  (let [site (fn [def-id thing]
               (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
                     bp (assoc (entity/make-blueprint def-id [5 5]) :delivered (:cost (defs/thing def-id)))
                     w  (reduce entity/add-entity w0 [bp thing])
                     j  (think/deliberate w (entity/entity w pid))]
                 [(:type j) (:pos (entity/entity w (or (:tree-id j) (:item-id j)))) (:destination j)]))]
    (is (= [:chop [5 5] nil] (site :bed (entity/make-tree [5 5] 0.2))) "a tree, marked or not")
    (is (= [:haul [5 5] [5 4]] (site :wood-wall (entity/make-item :stone [5 5] 9))) "an item is set aside")
    (is (= [:construct nil nil] (site :door (entity/make-item :stone [5 5] 9))) "but may lie in a doorway")
    (is (= [:construct nil nil] (site :wood-wall (entity/make-tree [6 6]))))))

(deftest a-marked-building-is-taken-down
  (let [[w0 pid]  (world+pawn {:food 1.0} [0 0])
        [w1 wall] (entity/spawn w0 (entity/make-building [5 5]))
        job       (fn [w] (think/deliberate w (entity/entity w pid)))
        marked    (entity/update-entity w1 (:id wall) assoc :deconstruct? true)]
    (is (= :go-to (:type (job w1))))
    (is (= [:deconstruct (:id wall) [4 4]] ((juxt :type :building-id :stand) (job marked))))
    (is (= :construct (:type (job (entity/add-entity marked (assoc (entity/make-blueprint :wall [9 9]) :delivered {:stone 5})))))
        "after what there is to build")))

(deftest chop-giver-ignores-undesignated-tree
  (testing "an unmarked tree is NOT work, so the fed pawn wanders past it"
    (let [[w0 pid] (world+pawn {:food 1.0} [0 0])
          w        (entity/add-entity w0 (entity/make-tree [3 0]))   ; no :chop?
          j        (think/deliberate w (entity/entity w pid))]
      (is (= :go-to (:type j)) "no chop designation -> nothing to chop -> wander"))))

(deftest chop-giver-picks-nearest-designated
  (let [[w0 pid]  (world+pawn {:food 1.0} [0 0])
        [w1 far]  (entity/spawn w0 (assoc (entity/make-tree [9 0]) :chop? true))
        [w  near] (entity/spawn w1 (assoc (entity/make-tree [2 0]) :chop? true))
        j         (think/deliberate w (entity/entity w pid))]
    (is (= (:id near) (:tree-id j)) "targets the nearer designated tree by Manhattan distance")))

(deftest chop-giver-skips-reserved-tree
  (testing "a tree already claimed by another pawn's chop job is not double-felled"
    (let [[w0 pid]   (world+pawn {:food 1.0} [0 0])
          [w1 tree]  (entity/spawn w0 (assoc (entity/make-tree [3 0]) :chop? true))
          [w2 other] (entity/spawn w1 (entity/make-pawn "other" [3 0]))
          w          (entity/update-entity w2 (:id other) assoc :job (job/chop (:id tree) [4 0]))
          j          (think/deliberate w (entity/entity w pid))]
      (is (not= :chop (:type j)) "the reserved tree is skipped (this pawn wanders)"))))

;; ---------------------------------------------------------------------------
;; Mine WorkGiver (give-mine): the dig-into-the-mountain supply
;; ---------------------------------------------------------------------------

(defn- world-with-rock
  "A 12x12 grass world with a designated ROCK (:stone) cell at `rock`."
  [rock]
  (-> (world/initial-world {:width 12 :height 12})
      (update :grid tile/set-tile (first rock) (second rock) :stone)
      (update :mine-cells (fnil conj #{}) rock)))

(deftest mine-giver-targets-designated-rock
  (testing "a fed pawn with a designated reachable rock cell gets a :mine job that
            stands at an adjacent passable cell"
    (let [w0      (world-with-rock [3 0])
          [w p]   (entity/spawn w0 (assoc (entity/make-pawn "p" [0 0]) :needs {:food 1.0}))
          j       (think/deliberate w (entity/entity w (:id p)))]
      (is (= :mine (:type j)))
      (is (= [3 0] (:cell j)))
      (is (some? (:stand j)) "stands adjacent (rock is impassable)")
      (is (not= [3 0] (:stand j)) "does not stand on the rock itself"))))

(deftest mine-giver-ignores-undesignated-rock
  (testing "rock not in :mine-cells is not work, so the fed pawn wanders"
    (let [w0    (-> (world/initial-world {:width 12 :height 12})
                    (update :grid tile/set-tile 3 0 :stone))   ; rock, but NOT designated
          [w p] (entity/spawn w0 (assoc (entity/make-pawn "p" [0 0]) :needs {:food 1.0}))
          j     (think/deliberate w (entity/entity w (:id p)))]
      (is (= :go-to (:type j)) "no mine designation -> nothing to mine -> wander"))))

(deftest mine-giver-skips-reserved-cell
  (testing "a rock cell already claimed by another pawn's mine job is not double-mined"
    (let [w0      (world-with-rock [3 0])
          [w1 p]  (entity/spawn w0 (assoc (entity/make-pawn "p" [0 0]) :needs {:food 1.0}))
          [w2 o]  (entity/spawn w1 (entity/make-pawn "other" [4 0]))
          w       (entity/update-entity w2 (:id o) assoc :job (job/mine [3 0] [4 0]))
          j       (think/deliberate w (entity/entity w (:id p)))]
      (is (not= :mine (:type j)) "the reserved cell is skipped (this pawn wanders)"))))
